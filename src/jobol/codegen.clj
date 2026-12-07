(ns jobol.codegen
  (:require [clojure.string :as str]
            [jobol.data :as data])
  (:import [org.objectweb.asm ClassWriter MethodVisitor Label Opcodes]
           [java.nio.charset StandardCharsets]))

(set! *warn-on-reflection* true)

(def ^:private RT "jobol/rt/Rt")
(def ^:private BD "Ljava/math/BigDecimal;")
(def ^:private STR "Ljava/lang/String;")
(def ^:private SB "java/lang/StringBuilder")
(def ^:private FILE "jobol/rt/CobFile")

;; Locals in run(): 0 = int[] perform stack of (end-proc-id, return-id) pairs, 1 = its pointer.
(def ^:private first-free-local 2)

(defn- fail [ctx msg]
  (throw (ex-info msg {:type :semantic-error :origin (:origin ctx)})))

(defn- mv ^MethodVisitor [ctx] (:mv ctx))
(defn- insn [ctx op] (.visitInsn (mv ctx) (int op)))
(defn- var-insn [ctx op idx] (.visitVarInsn (mv ctx) (int op) (int idx)))
(defn- jump [ctx op ^Label l] (.visitJumpInsn (mv ctx) (int op) l))
(defn- mark [ctx ^Label l] (.visitLabel (mv ctx) l))
(defn- ldc [ctx v] (.visitLdcInsn (mv ctx) v))

(defn- rt [ctx name desc]
  (.visitMethodInsn (mv ctx) Opcodes/INVOKESTATIC RT name desc false))

(defn- bd-call [ctx name desc]
  (.visitMethodInsn (mv ctx) Opcodes/INVOKEVIRTUAL "java/math/BigDecimal" name desc false))

(defn- push-int [ctx n]
  (let [n (int n)]
    (cond (<= -1 n 5) (insn ctx (+ Opcodes/ICONST_0 n))
          (<= -128 n 127) (.visitIntInsn (mv ctx) Opcodes/BIPUSH n)
          (<= -32768 n 32767) (.visitIntInsn (mv ctx) Opcodes/SIPUSH n)
          :else (ldc ctx (Integer/valueOf n)))))

(defn- push-bool [ctx b] (push-int ctx (if b 1 0)))

(defn- push-zero [ctx]
  (.visitFieldInsn (mv ctx) Opcodes/GETSTATIC "java/math/BigDecimal" "ZERO" BD))

(defn- push-mem [ctx]
  (.visitFieldInsn (mv ctx) Opcodes/GETSTATIC (:cls ctx) "WS" "[B"))

(defn- latin1 ^String [^bytes bs] (String. bs StandardCharsets/ISO_8859_1))

(defn- ldc-long-string
  "ldc is capped at 64K of modified UTF-8, so big constants are split and concatenated."
  [ctx ^String s]
  (let [[c & cs] (map #(apply str %) (partition-all 16000 s))]
    (ldc ctx (or c ""))
    (doseq [c cs]
      (ldc ctx c)
      (.visitMethodInsn (mv ctx) Opcodes/INVOKEVIRTUAL "java/lang/String" "concat" (str "(" STR ")" STR) false))))

(defn- new-local [ctx type]
  (+ first-free-local (dec (count (swap! (:locals ctx) conj type)))))

;; ---------------------------------------------------------------- operands

(declare emit-num emit-str)

(defn- field-kind [n ref] (if (:refmod ref) :alnum (:kind n)))

(defn- kind
  "Operand category for MOVE/compare decisions: :numeric, :alnum, :group or :fig."
  [ctx e]
  (case (:t e)
    :num :numeric
    :str :alnum
    :fig :fig
    (:bin :neg) :numeric
    :local (:kind e)
    :ref (let [k (field-kind (data/resolve-data (:data ctx) e) e)]
           (if (= k :edited) :alnum k))))

(defn- emit-loc
  "Pushes (byte[] mem, int offset, int length) for a data reference; returns the resolved node."
  [ctx ref]
  (let [n (data/resolve-data (:data ctx) ref)
        dims (:dims n)
        subs (:subs ref)]
    (when (not= (count dims) (count subs))
      (fail ctx (str (:name ref) " needs " (count dims) " subscript(s), got " (count subs))))
    (push-mem ctx)
    (push-int ctx (:offset n))
    (doseq [[d s] (map vector dims subs)]
      (emit-num ctx s)
      (push-int ctx (:count d))
      (ldc ctx (str (:name d)))
      (rt ctx "sub" (str "(" BD "I" STR ")I"))
      (push-int ctx (:stride d))
      (insn ctx Opcodes/IMUL)
      (insn ctx Opcodes/IADD))
    (if-let [[st ln] (:refmod ref)]
      (do (emit-num ctx st)
          (push-int ctx (:size n))
          (rt ctx "rmStart" (str "(" BD "I)I"))
          (insn ctx Opcodes/IADD)
          (emit-num ctx st)
          (if ln
            (do (emit-num ctx ln) (push-int ctx (:size n)) (rt ctx "rmLen" (str "(" BD BD "I)I")))
            (do (push-int ctx (:size n)) (rt ctx "rmRest" (str "(" BD "I)I")))))
      (push-int ctx (:size n)))
    n))

(defn- emit-num
  "Pushes a BigDecimal."
  [ctx e]
  (case (:t e)
    :num (do (ldc ctx (:v e)) (rt ctx "num" (str "(" STR ")" BD)))
    :fig (if (= :zero (:v e)) (push-zero ctx) (fail ctx "Only ZERO can be used as a number"))
    :str (do (ldc ctx (:v e)) (rt ctx "strToNum" (str "(" STR ")" BD)))
    :local (do (var-insn ctx Opcodes/ALOAD (:idx e))
               (when (= :alnum (:kind e)) (rt ctx "strToNum" (str "(" STR ")" BD))))
    :neg (do (emit-num ctx (:e e)) (bd-call ctx "negate" (str "()" BD)))
    :bin (do (emit-num ctx (:l e))
             (emit-num ctx (:r e))
             (case (:op e)
               :add (bd-call ctx "add" (str "(" BD ")" BD))
               :sub (bd-call ctx "subtract" (str "(" BD ")" BD))
               :mul (bd-call ctx "multiply" (str "(" BD ")" BD))
               :div (rt ctx "div" (str "(" BD BD ")" BD))
               :pow (rt ctx "pow" (str "(" BD BD ")" BD))))
    :ref (if (= :numeric (kind ctx e))
           (let [n (emit-loc ctx e)]
             (push-int ctx (:scale n))
             (push-bool ctx (:signed n))
             (rt ctx "getNum" (str "([BIIIZ)" BD)))
           (do (emit-str ctx e :raw)
               (rt ctx "strToNum" (str "(" STR ")" BD))))))

(defn- emit-str
  "Pushes a String. mode: :display (DISPLAY formatting), :move (COBOL numeric->alnum digits), :raw (storage bytes)."
  [ctx e mode]
  (case (:t e)
    :str (ldc ctx (:v e))
    :num (ldc ctx (if (= mode :display) (:v e) (str/replace (:v e) #"^[+-]" "")))
    :fig (ldc ctx (str (char (data/fig-byte (:v e)))))
    :local (do (var-insn ctx Opcodes/ALOAD (:idx e))
               (when (= :numeric (:kind e)) (bd-call ctx "toPlainString" (str "()" STR))))
    (:bin :neg) (do (emit-num ctx e) (bd-call ctx "toPlainString" (str "()" STR)))
    :ref (let [n (emit-loc ctx e)]
           (if (and (= :numeric (field-kind n e)) (not= mode :raw))
             (do (push-int ctx (:scale n))
                 (push-bool ctx (:signed n))
                 (if (= mode :display)
                   (rt ctx "displayNum" (str "([BIIIZ)" STR))
                   (do (rt ctx "getNum" (str "([BIIIZ)" BD))
                       (push-int ctx (:size n))
                       (rt ctx "numToStr" (str "(" BD "I)" STR)))))
             (rt ctx "getStr" (str "([BII)" STR))))))

(defn- store-num
  "Stack: mem off len BigDecimal."
  [ctx n k rounded]
  (case k
    :numeric (do (push-int ctx (:scale n))
                 (push-bool ctx (:signed n))
                 (push-bool ctx rounded)
                 (rt ctx "setNum" (str "([BII" BD "IZZ)V")))
    :edited (do (ldc ctx (:mask n))
                (rt ctx "setEdited" (str "([BII" BD STR ")V")))
    (do (push-int ctx 0)
        (rt ctx "numToStr" (str "(" BD "I)" STR))
        (rt ctx "setStr" (str "([BII" STR ")V")))))

(defn- store-str
  "Stack: mem off len String."
  [ctx n k]
  (if (= k :numeric)
    (do (rt ctx "strToNum" (str "(" STR ")" BD))
        (store-num ctx n k false))
    (rt ctx "setStr" (str "([BII" STR ")V"))))

(defn- gen-move [ctx src dst]
  (let [sk (kind ctx src)
        n (emit-loc ctx dst)
        dk (field-kind n dst)]
    (cond
      (= sk :fig)
      (if (and (= :zero (:v src)) (#{:numeric :edited} dk))
        (do (push-zero ctx) (store-num ctx n dk false))
        (do (push-int ctx (data/fig-byte (:v src))) (rt ctx "fill" "([BIII)V")))

      (and (= sk :numeric) (#{:numeric :edited} dk))
      (do (emit-num ctx src) (store-num ctx n dk false))

      :else
      (do (emit-str ctx src (if (= sk :group) :raw :move))
          (store-str ctx n dk)))))

(defn- gen-assign [ctx {:keys [dst expr rounded]}]
  (let [n (emit-loc ctx dst)]
    (emit-num ctx expr)
    (store-num ctx n (field-kind n dst) rounded)))

;; ---------------------------------------------------------------- conditions

(def ^:private jump-op
  {:eq Opcodes/IFEQ :ne Opcodes/IFNE :lt Opcodes/IFLT :gt Opcodes/IFGT :le Opcodes/IFLE :ge Opcodes/IFGE})

(def ^:private negated-op {:eq :ne :ne :eq :lt :ge :ge :lt :gt :le :le :gt})

(defn- emit-fig-cmp [ctx x xk fig]
  (if (and (= xk :numeric) (= :zero (:v fig)))
    (do (emit-num ctx x) (push-zero ctx) (bd-call ctx "compareTo" (str "(" BD ")I")))
    (do (emit-str ctx x :raw) (push-int ctx (data/fig-byte (:v fig))) (rt ctx "cmpFig" (str "(" STR "I)I")))))

(defn- emit-cmp
  "Pushes an int whose sign is the comparison of l and r."
  [ctx l r]
  (let [lk (kind ctx l)
        rk (kind ctx r)]
    (cond
      (= lk rk :fig) (fail ctx "Cannot compare two figurative constants")
      (= rk :fig) (emit-fig-cmp ctx l lk r)
      (= lk :fig) (do (emit-fig-cmp ctx r rk l) (insn ctx Opcodes/INEG))
      (= lk rk :numeric) (do (emit-num ctx l) (emit-num ctx r) (bd-call ctx "compareTo" (str "(" BD ")I")))
      :else (do (emit-str ctx l :move) (emit-str ctx r :move) (rt ctx "cmpStr" (str "(" STR STR ")I"))))))

(defn- expand-cond-name [ctx ref]
  (let [c (or (data/resolve-cond (:data ctx) ref)
              (fail ctx (str (:name ref) " is not a condition name")))
        subject (assoc ref :node (:parent c))]
    {:t :or
     :cs (vec (for [{:keys [lo hi]} (:values c)]
                (if hi
                  {:t :and :cs [{:t :rel :op :ge :l subject :r lo} {:t :rel :op :le :l subject :r hi}]}
                  {:t :rel :op :eq :l subject :r lo})))}))

(defn- gen-jump
  "Jumps to target when condition c evaluates to jump-if; falls through otherwise."
  [ctx c jump-if target]
  (case (:t c)
    :rel (do (emit-cmp ctx (:l c) (:r c))
             (jump ctx (jump-op (if jump-if (:op c) (negated-op (:op c)))) target))
    :not (gen-jump ctx (:c c) (not jump-if) target)
    :and (if jump-if
           (let [skip (Label.)]
             (doseq [x (butlast (:cs c))] (gen-jump ctx x false skip))
             (gen-jump ctx (last (:cs c)) true target)
             (mark ctx skip))
           (doseq [x (:cs c)] (gen-jump ctx x false target)))
    :or (if jump-if
          (doseq [x (:cs c)] (gen-jump ctx x true target))
          (let [skip (Label.)]
            (doseq [x (butlast (:cs c))] (gen-jump ctx x true skip))
            (gen-jump ctx (last (:cs c)) false target)
            (mark ctx skip)))
    :cond-name (gen-jump ctx (expand-cond-name ctx (:ref c)) jump-if target)
    :class (let [n (data/resolve-data (:data ctx) (:ref c))]
             (emit-str ctx (:ref c) :raw)
             (case (:class c)
               :numeric (do (push-bool ctx (and (:signed n) (not (:refmod (:ref c)))))
                            (rt ctx "isNumeric" (str "(" STR "Z)Z")))
               :alphabetic (rt ctx "isAlphabetic" (str "(" STR ")Z")))
             (jump ctx (if (= jump-if (not (:negated c))) Opcodes/IFNE Opcodes/IFEQ) target))))

;; ---------------------------------------------------------------- procedures

(defn- find-proc [ctx name]
  (or (get-in ctx [:sections name])
      (let [cands (filter #(= name (:name %)) (:procs ctx))]
        (or (first (filter #(= (:section ctx) (:section %)) cands))
            (first cands)))
      (fail ctx (str "Undefined paragraph or section " name))))

(defn- gen-call
  "Out-of-line PERFORM: push (end-id, return-id), jump to the procedure, resume at the return label."
  [ctx from thru]
  (let [start (:start (find-proc ctx from))
        end-id (:id (find-proc ctx (or thru from)))
        ret (Label.)
        k (dec (count (swap! (:rets ctx) conj ret)))]
    (var-insn ctx Opcodes/ALOAD 0) (var-insn ctx Opcodes/ILOAD 1) (push-int ctx end-id) (insn ctx Opcodes/IASTORE)
    (var-insn ctx Opcodes/ALOAD 0) (var-insn ctx Opcodes/ILOAD 1) (insn ctx Opcodes/ICONST_1) (insn ctx Opcodes/IADD)
    (push-int ctx k) (insn ctx Opcodes/IASTORE)
    (.visitIincInsn (mv ctx) 1 2)
    (jump ctx Opcodes/GOTO start)
    (mark ctx ret)))

(defn- gen-end-check
  "At the end of a paragraph/section: if the innermost PERFORM ends here, pop it and return."
  [ctx id]
  (let [skip (Label.)]
    (var-insn ctx Opcodes/ILOAD 1)
    (jump ctx Opcodes/IFEQ skip)
    (var-insn ctx Opcodes/ALOAD 0) (var-insn ctx Opcodes/ILOAD 1) (insn ctx Opcodes/ICONST_2) (insn ctx Opcodes/ISUB)
    (insn ctx Opcodes/IALOAD)
    (push-int ctx id)
    (jump ctx Opcodes/IF_ICMPNE skip)
    (.visitIincInsn (mv ctx) 1 -2)
    (jump ctx Opcodes/GOTO (:dispatch ctx))
    (mark ctx skip)))

;; ---------------------------------------------------------------- files

(defn- find-file [ctx name]
  (or (get-in ctx [:files name]) (fail ctx (str "Undefined file " name))))

(defn- push-file [ctx file]
  (.visitFieldInsn (mv ctx) Opcodes/GETSTATIC (:cls ctx) (:field file) (str "L" FILE ";")))

(defn- gen-status
  "Stack: int status. Stores it into the FILE STATUS item, or aborts on statuses >= threshold when
  the program declared no FILE STATUS. Returns the local holding the status."
  [ctx file threshold op]
  (let [st (new-local ctx :int)]
    (var-insn ctx Opcodes/ISTORE st)
    (if-let [sref (:status file)]
      (let [n (emit-loc ctx sref)]
        (var-insn ctx Opcodes/ILOAD st)
        (.visitMethodInsn (mv ctx) Opcodes/INVOKESTATIC FILE "statusStr" (str "(I)" STR) false)
        (store-str ctx n (field-kind n sref)))
      (do (var-insn ctx Opcodes/ILOAD st)
          (push-int ctx threshold)
          (ldc ctx (:name file))
          (ldc ctx op)
          (.visitMethodInsn (mv ctx) Opcodes/INVOKESTATIC FILE "check" (str "(II" STR STR ")V") false)))
    st))

(defn- emit-path [ctx file]
  (let [a (:assign (:sel file))]
    (cond
      (map? a) (ldc ctx (:v a))
      (seq (get-in ctx [:data :by-name a])) (emit-str ctx {:t :ref :name a :quals []} :raw)
      a (do (ldc ctx a)
            (.visitMethodInsn (mv ctx) Opcodes/INVOKESTATIC FILE "external" (str "(" STR ")" STR) false))
      :else (fail ctx (str "SELECT " (:name file) " has no ASSIGN")))))

(declare gen-stmts)

(defn- gen-open [ctx {:keys [groups]}]
  (doseq [{:keys [mode files]} groups, f files]
    (when (= mode :i-o) (fail ctx "OPEN I-O is not supported yet"))
    (let [file (find-file ctx f)]
      (push-file ctx file)
      (emit-path ctx file)
      (push-int ctx ({:input 1 :output 2 :extend 3} mode))
      (.visitMethodInsn (mv ctx) Opcodes/INVOKEVIRTUAL FILE "open" (str "(" STR "I)I") false)
      (gen-status ctx file 30 "OPEN"))))

(defn- gen-read [ctx {:keys [file into at-end not-at-end]}]
  (let [file (find-file ctx file)
        area (:area file)
        end (Label.)]
    (push-file ctx file)
    (push-mem ctx)
    (push-int ctx (:offset area))
    (.visitMethodInsn (mv ctx) Opcodes/INVOKEVIRTUAL FILE "read" "([BI)I" false)
    (let [st (gen-status ctx file (if at-end 30 10) "READ")]
      (when at-end
        (let [not-end (Label.)]
          (var-insn ctx Opcodes/ILOAD st)
          (push-int ctx 10)
          (jump ctx Opcodes/IF_ICMPNE not-end)
          (gen-stmts ctx at-end)
          (jump ctx Opcodes/GOTO end)
          (mark ctx not-end)))
      (var-insn ctx Opcodes/ILOAD st)
      (push-int ctx 10)
      (jump ctx Opcodes/IF_ICMPGE end)
      (when into
        (gen-move ctx {:t :ref :node (:first-record area) :name (:name file) :quals []} into))
      (gen-stmts ctx not-at-end)
      (mark ctx end))))

(defn- gen-write [ctx {:keys [record from advancing lines]}]
  (let [n (data/resolve-data (:data ctx) record)
        file (or (some-> (:fd n) (#(find-file ctx %)))
                 (fail ctx (str "WRITE needs a record name of an FD, got " (:name record))))]
    (when from (gen-move ctx from record))
    (push-file ctx file)
    (emit-loc ctx record)
    (push-int ctx ({nil 0 :before 1 :after 2} advancing))
    (cond (nil? advancing) (push-int ctx 0)
          (= :page lines) (push-int ctx -1)
          :else (do (emit-num ctx lines) (rt ctx "toInt" (str "(" BD ")I"))))
    (.visitMethodInsn (mv ctx) Opcodes/INVOKEVIRTUAL FILE "write" "([BIIII)I" false)
    (gen-status ctx file 30 "WRITE")))

(defn- gen-close [ctx {:keys [files]}]
  (doseq [f files]
    (let [file (find-file ctx f)]
      (push-file ctx file)
      (.visitMethodInsn (mv ctx) Opcodes/INVOKEVIRTUAL FILE "close" "()I" false)
      (gen-status ctx file 30 "CLOSE"))))

(defn- gen-return
  "STOP RUN closes any files still open."
  [ctx]
  (doseq [file (vals (:files ctx))]
    (push-file ctx file)
    (.visitMethodInsn (mv ctx) Opcodes/INVOKEVIRTUAL FILE "closeQuietly" "()V" false))
  (insn ctx Opcodes/RETURN))

;; ---------------------------------------------------------------- statements

(defn- gen-loop
  "Emits a PERFORM loop around body-fn, which receives a ctx whose :loop-end is the EXIT PERFORM target."
  [ctx lp body-fn]
  (let [end (Label.)
        top (Label.)
        inner (assoc ctx :loop-end end)]
    (case (:loop lp)
      nil (body-fn inner)
      :times (let [i (new-local ctx :int)]
               (emit-num ctx (:n lp))
               (rt ctx "toInt" (str "(" BD ")I"))
               (var-insn ctx Opcodes/ISTORE i)
               (mark ctx top)
               (var-insn ctx Opcodes/ILOAD i)
               (jump ctx Opcodes/IFLE end)
               (body-fn inner)
               (.visitIincInsn (mv ctx) i -1)
               (jump ctx Opcodes/GOTO top))
      :until (do (mark ctx top)
                 (if (:after lp)
                   (do (body-fn inner) (gen-jump ctx (:cond lp) false top))
                   (do (gen-jump ctx (:cond lp) true end) (body-fn inner) (jump ctx Opcodes/GOTO top))))
      :varying (let [v (:var lp)]
                 (gen-assign ctx {:dst v :expr (:from lp)})
                 (mark ctx top)
                 (if (:after lp)
                   (do (body-fn inner) (gen-jump ctx (:cond lp) true end))
                   (do (gen-jump ctx (:cond lp) true end) (body-fn inner)))
                 (gen-assign ctx {:dst v :expr {:t :bin :op :add :l v :r (:by lp)}})
                 (jump ctx Opcodes/GOTO top)))
    (mark ctx end)))

(defn- gen-evaluate [ctx {:keys [subject whens other]}]
  (let [end (Label.)
        subj (when (not= subject :true)
               (let [k (if (= :numeric (kind ctx subject)) :numeric :alnum)
                     idx (new-local ctx :ref)]
                 (if (= k :numeric) (emit-num ctx subject) (emit-str ctx subject :move))
                 (var-insn ctx Opcodes/ASTORE idx)
                 {:t :local :idx idx :kind k}))
        obj->cond (fn [o]
                    (cond
                      (nil? subj) o
                      (:thru o) {:t :and :cs [{:t :rel :op :ge :l subj :r (:value o)}
                                              {:t :rel :op :le :l subj :r (:thru o)}]}
                      :else {:t :rel :op :eq :l subj :r (:value o)}))]
    (doseq [{:keys [objs body]} whens]
      (let [next-when (Label.)]
        (gen-jump ctx {:t :or :cs (mapv obj->cond objs)} false next-when)
        (gen-stmts ctx body)
        (jump ctx Opcodes/GOTO end)
        (mark ctx next-when)))
    (when other (gen-stmts ctx other))
    (mark ctx end)))

(defn- gen-display [ctx {:keys [items newline]}]
  (let [m (mv ctx)]
    (.visitTypeInsn m Opcodes/NEW SB)
    (insn ctx Opcodes/DUP)
    (.visitMethodInsn m Opcodes/INVOKESPECIAL SB "<init>" "()V" false)
    (doseq [it items]
      (emit-str ctx it :display)
      (.visitMethodInsn m Opcodes/INVOKEVIRTUAL SB "append" (str "(" STR ")L" SB ";") false))
    (.visitMethodInsn m Opcodes/INVOKEVIRTUAL SB "toString" (str "()" STR) false)
    (push-bool ctx newline)
    (rt ctx "display" (str "(" STR "Z)V"))))

(defn- gen-stmt* [ctx s]
  (case (:op s)
    :display (gen-display ctx s)
    :accept (let [n (emit-loc ctx (:dst s))]
              (rt ctx "accept" (str "()" STR))
              (store-str ctx n (field-kind n (:dst s))))
    :move (doseq [d (:dsts s)] (gen-move ctx (:src s) d))
    :initialize (doseq [r (:refs s)]
                  (when (:refmod r) (fail ctx "INITIALIZE of a reference-modified item"))
                  (let [n (emit-loc ctx r)]
                    (ldc-long-string ctx (latin1 (data/initialize-template (:data ctx) (:id n))))
                    (rt ctx "copyIn" (str "([BII" STR ")V"))))
    :set-true (doseq [r (:refs s)]
                (let [c (or (data/resolve-cond (:data ctx) r)
                            (fail ctx (str (:name r) " is not a condition name")))]
                  (gen-move ctx (:lo (first (:values c))) (assoc r :node (:parent c)))))
    :compute (do (doseq [a (:assigns s)] (gen-assign ctx a))
                 (when-let [{:keys [ref dividend divisor]} (:remainder s)]
                   (let [q (:dst (first (:assigns s)))]
                     (gen-assign ctx {:dst ref
                                      :expr {:t :bin :op :sub :l dividend
                                             :r {:t :bin :op :mul :l q :r divisor}}}))))
    :if (let [else-l (Label.) end (Label.)]
          (gen-jump ctx (:cond s) false else-l)
          (gen-stmts ctx (:then s))
          (jump ctx Opcodes/GOTO end)
          (mark ctx else-l)
          (gen-stmts ctx (:else s))
          (mark ctx end))
    :evaluate (gen-evaluate ctx s)
    :perform (gen-loop ctx (:loop s) #(gen-call % (:proc s) (:thru s)))
    :perform-inline (gen-loop ctx (:loop s) #(gen-stmts % (:body s)))
    :goto (jump ctx Opcodes/GOTO (:start (find-proc ctx (:proc s))))
    :stop (gen-return ctx)
    :open (gen-open ctx s)
    :read (gen-read ctx s)
    :write (gen-write ctx s)
    :close (gen-close ctx s)
    :exit-perform (jump ctx Opcodes/GOTO (or (:loop-end ctx) (fail ctx "EXIT PERFORM outside an inline PERFORM")))
    :exit-paragraph (jump ctx Opcodes/GOTO (:para-end ctx))
    :noop nil))

(defn- gen-stmt [ctx s]
  (let [ctx (assoc ctx :origin (:origin s))]
    (when-let [line (:line s)]
      (let [l (Label.)]
        (mark ctx l)
        (.visitLineNumber (mv ctx) (int line) l)))
    (try
      (gen-stmt* ctx s)
      (catch clojure.lang.ExceptionInfo e
        (throw (if (:origin (ex-data e)) e (ex-info (ex-message e) (assoc (ex-data e) :origin (:origin s)) e)))))))

(defn- gen-stmts [ctx stmts]
  (doseq [s stmts] (gen-stmt ctx s)))

;; ---------------------------------------------------------------- class

(defn- flatten-procs
  "Paragraphs in source order; a section's leading sentences become an unnamed paragraph at its start."
  [{:keys [leading paras sections]}]
  (let [ps (concat (when (seq leading) [{:stmts leading}])
                   (for [p paras] {:name (:para p) :stmts (:stmts p)})
                   (mapcat (fn [s]
                             (cons {:section (:section s) :stmts (:leading s) :section-head true}
                                   (for [p (:paras s)] {:name (:para p) :section (:section s) :stmts (:stmts p)})))
                           sections))]
    (vec (map-indexed (fn [i p] (assoc p :id i :start (Label.) :end (Label.))) ps))))

(defn- section-table [procs]
  (into {}
        (map-indexed
         (fn [j ps]
           [(:section (first ps)) {:id (+ (count procs) j) :start (:start (first ps)) :last (:id (last ps))}]))
        (partition-by :section (filter :section procs))))

(defn- gen-run [^ClassWriter cw cls d files procedure]
  (let [m (.visitMethod cw (bit-or Opcodes/ACC_PUBLIC Opcodes/ACC_STATIC) "run" "()V" nil nil)
        procs (flatten-procs procedure)
        sections (section-table procs)
        section-ends (into {} (map (fn [[_ s]] [(:last s) (:id s)])) sections)
        ctx {:mv m :cls cls :data d :files files :procs procs :sections sections
             :locals (atom []) :rets (atom []) :dispatch (Label.)}
        init (Label.)
        body (Label.)
        bad-return (Label.)]
    (.visitCode m)
    ;; jump to local initialisation emitted at the end, once all locals are known
    (jump ctx Opcodes/GOTO init)
    (mark ctx body)
    (doseq [p procs]
      (let [pctx (assoc ctx :section (:section p) :para-end (:end p))]
        (mark ctx (:start p))
        (gen-stmts pctx (:stmts p))
        (mark ctx (:end p))
        (gen-end-check ctx (:id p))
        (when-let [sid (section-ends (:id p))]
          (gen-end-check ctx sid))))
    (gen-return ctx)

    (mark ctx (:dispatch ctx))
    (var-insn ctx Opcodes/ALOAD 0) (var-insn ctx Opcodes/ILOAD 1) (insn ctx Opcodes/ICONST_1) (insn ctx Opcodes/IADD)
    (insn ctx Opcodes/IALOAD)
    (let [rets @(:rets ctx)]
      (.visitLookupSwitchInsn m bad-return (int-array (range (count rets))) (into-array Label rets)))
    (mark ctx bad-return)
    (.visitTypeInsn m Opcodes/NEW "java/lang/IllegalStateException")
    (insn ctx Opcodes/DUP)
    (ldc ctx "jobol: corrupt PERFORM stack")
    (.visitMethodInsn m Opcodes/INVOKESPECIAL "java/lang/IllegalStateException" "<init>" (str "(" STR ")V") false)
    (insn ctx Opcodes/ATHROW)

    (mark ctx init)
    (push-int ctx 4096)
    (.visitIntInsn m Opcodes/NEWARRAY Opcodes/T_INT)
    (var-insn ctx Opcodes/ASTORE 0)
    (insn ctx Opcodes/ICONST_0)
    (var-insn ctx Opcodes/ISTORE 1)
    (doseq [[i t] (map-indexed vector @(:locals ctx))]
      (if (= t :int)
        (do (insn ctx Opcodes/ICONST_0) (var-insn ctx Opcodes/ISTORE (+ first-free-local i)))
        (do (insn ctx Opcodes/ACONST_NULL) (var-insn ctx Opcodes/ASTORE (+ first-free-local i)))))
    (jump ctx Opcodes/GOTO body)
    (.visitMaxs m 0 0)
    (.visitEnd m)))

(defn- file-table [ast d]
  (let [selects (:files ast)]
    (doseq [fd (:fds ast) :when (not-any? #(= fd (:name %)) selects)]
      (throw (ex-info (str "FD " fd " has no SELECT") {:type :semantic-error})))
    (into {}
          (map-indexed
           (fn [i sel]
             (let [area (or (get-in d [:fd-areas (:name sel)])
                            (throw (ex-info (str "SELECT " (:name sel) " has no FD with a record") {:type :semantic-error})))]
               [(:name sel) {:field (str "F$" i) :name (:name sel) :sel sel :area area :status (:status sel)}])))
          selects)))

(defn class-name [program-id]
  (let [s (str/replace program-id #"[^A-Za-z0-9_$]" "_")]
    (if (re-matches #"[0-9].*" s) (str "_" s) s)))

(defn generate
  "Compiles a jobol AST to JVM bytecode. Returns {:class-name .. :bytes ..}."
  [ast {:keys [source-file]}]
  (let [d (data/analyze (:data ast))
        cls (class-name (:program-id ast))
        files (file-table ast d)
        cw (proxy [ClassWriter] [(int ClassWriter/COMPUTE_FRAMES)]
             (getCommonSuperClass [_ _] "java/lang/Object"))]
    (.visit cw Opcodes/V17 (bit-or Opcodes/ACC_PUBLIC Opcodes/ACC_FINAL Opcodes/ACC_SUPER) cls nil "java/lang/Object" nil)
    (when source-file (.visitSource cw source-file nil))
    (.visitEnd (.visitField cw (bit-or Opcodes/ACC_PUBLIC Opcodes/ACC_STATIC) "WS" "[B" nil nil))
    (doseq [f (vals files)]
      (.visitEnd (.visitField cw (bit-or Opcodes/ACC_PRIVATE Opcodes/ACC_STATIC) (:field f) (str "L" FILE ";") nil nil)))

    (let [m (.visitMethod cw Opcodes/ACC_STATIC "<clinit>" "()V" nil nil)
          ctx {:mv m :cls cls}]
      (.visitCode m)
      (ldc-long-string ctx (latin1 (data/initial-image d)))
      (rt ctx "image" (str "(" STR ")[B"))
      (.visitFieldInsn m Opcodes/PUTSTATIC cls "WS" "[B")
      (doseq [f (vals files)]
        (.visitTypeInsn m Opcodes/NEW FILE)
        (insn ctx Opcodes/DUP)
        (ldc ctx (:name f))
        (push-bool ctx (= :line (:org (:sel f))))
        (push-bool ctx (:optional (:sel f)))
        (push-int ctx (:size (:area f)))
        (.visitMethodInsn m Opcodes/INVOKESPECIAL FILE "<init>" (str "(" STR "ZZI)V") false)
        (.visitFieldInsn m Opcodes/PUTSTATIC cls (:field f) (str "L" FILE ";")))
      (insn ctx Opcodes/RETURN)
      (.visitMaxs m 0 0)
      (.visitEnd m))

    (gen-run cw cls d files (:procedure ast))

    (let [m (.visitMethod cw (bit-or Opcodes/ACC_PUBLIC Opcodes/ACC_STATIC) "main" "([Ljava/lang/String;)V" nil nil)]
      (.visitCode m)
      (.visitMethodInsn m Opcodes/INVOKESTATIC cls "run" "()V" false)
      (.visitInsn m Opcodes/RETURN)
      (.visitMaxs m 0 0)
      (.visitEnd m))

    (.visitEnd cw)
    {:class-name cls :bytes (.toByteArray cw)}))
