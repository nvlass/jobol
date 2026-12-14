(ns jobol.codegen
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [jobol.data :as data]
            [jobol.options :as options]
            [jobol.sql :as sql])
  (:import [org.objectweb.asm ClassWriter MethodVisitor Label Opcodes Type]
           [java.nio.charset StandardCharsets]))

(set! *warn-on-reflection* true)

(def ^:private RT "jobol/rt/Rt")
(def ^:private BD "Ljava/math/BigDecimal;")
(def ^:private STR "Ljava/lang/String;")
(def ^:private SB "java/lang/StringBuilder")
(def ^:private FILE "jobol/rt/CobFile")
(def ^:private SORT "jobol/rt/CobSort")
(def ^:private CLASS "Ljava/lang/Class;")

;; Each paragraph is a static method P$id()I with no parameters, so its locals start at 0.
(def ^:private first-free-local 0)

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

(defn- push-int-array [ctx xs]
  (push-int ctx (count xs))
  (.visitIntInsn (mv ctx) Opcodes/NEWARRAY Opcodes/T_INT)
  (doseq [[i v] (map-indexed vector xs)]
    (insn ctx Opcodes/DUP)
    (push-int ctx i)
    (push-int ctx v)
    (insn ctx Opcodes/IASTORE)))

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

(declare emit-num emit-str emit-fn)

(def ^:private fn-kinds
  "Intrinsic functions by argument and result type."
  {"INTEGER" :num-num "INTEGER-PART" :num-num "ABS" :num-num "MOD" :num-num "REM" :num-num
   "SQRT" :num-num "MAX" :num-num "MIN" :num-num "SUM" :num-num
   "MEAN" :num-num "MEDIAN" :num-num "MIDRANGE" :num-num "RANGE" :num-num "VARIANCE" :num-num
   "STANDARD-DEVIATION" :num-num "ORD-MAX" :num-num "ORD-MIN" :num-num
   "ACOS" :num-num "ASIN" :num-num "ATAN" :num-num "COS" :num-num "SIN" :num-num "TAN" :num-num
   "LOG" :num-num "LOG10" :num-num "FACTORIAL" :num-num "ANNUITY" :num-num "PRESENT-VALUE" :num-num
   "RANDOM" :num-num "DATE-OF-INTEGER" :num-num "DAY-OF-INTEGER" :num-num
   "INTEGER-OF-DATE" :num-num "INTEGER-OF-DAY" :num-num "WHEN-COMPILED" :str-str
   "LENGTH" :str-num "NUMVAL" :str-num "NUMVAL-C" :str-num "ORD" :str-num
   "UPPER-CASE" :str-str "LOWER-CASE" :str-str "TRIM" :str-str "REVERSE" :str-str "CHAR" :str-str
   "CONCATENATE" :str-str "CURRENT-DATE" :str-str})

(declare kind)

(def ^:private alnum-kinds
  "Functions that compare alphanumeric arguments when the first argument is alphanumeric."
  {"MAX" :str-str "MIN" :str-str "ORD-MAX" :str-num "ORD-MIN" :str-num})

(defn- fn-kind [ctx e]
  (or (when-let [k (alnum-kinds (:name e))]
        (when (some-> (first (:args e)) (->> (kind ctx)) #{:alnum :group}) k))
      (fn-kinds (:name e)) (throw (ex-info (str "FUNCTION " (:name e) " is not supported")
                                           {:type :semantic-error :origin (:origin ctx)}))))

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
    :fn (if (= :str-str (fn-kind ctx e)) :alnum :numeric)
    :ref (let [k (field-kind (data/resolve-data (:data ctx) e) e)]
           (if (= k :edited) :alnum k))))

(defn- level-01 [ctx n]
  (let [nodes (:nodes (:data ctx))]
    (loop [n n] (if (= 0 (:parent n)) n (recur (nodes (:parent n)))))))

(defn- push-base
  "Pushes (byte[] mem, int offset) for node n. LINKAGE items live wherever the caller's argument is:
  each LINKAGE 01 has a static (L$id, LO$id) pointer pair, aimed at the program's own WS when not called.
  An EXTERNAL 01 has one too, aimed at the run's shared storage for that name."
  [ctx n]
  (let [nodes (:nodes (:data ctx))
        own (level-01 ctx n)
        ;; a 01 that REDEFINES another uses its storage, which for LINKAGE is the caller's argument
        root (loop [r own]
               (if-let [t (and (:redefines r) (first (filter #(and (= 0 (:parent %)) (= (:redefines r) (:name %))
                                                                   (= (boolean (:linkage r)) (boolean (:linkage %))))
                                                              nodes)))]
                 (recur t)
                 r))
        n (if (= root own) n (assoc n :offset (+ (:offset n) (- (:offset root) (:offset own)))))
        m (mv ctx)]
    (cond
      ;; a GLOBAL item of a containing program: that program's own storage
      (:global-link root)
      (let [{:keys [cls offset ptr]} (:global-link root)
            rel (- (:offset n) (:offset root))]
        (if ptr
          (do (.visitFieldInsn m Opcodes/GETSTATIC cls (str "L$" ptr) "[B")
              (.visitFieldInsn m Opcodes/GETSTATIC cls (str "LO$" ptr) "I")
              (push-int ctx rel)
              (insn ctx Opcodes/IADD))
          (do (.visitFieldInsn m Opcodes/GETSTATIC cls "WS" "[B")
              (push-int ctx (+ offset rel)))))

      (or (:linkage root) (:external root))
      (let [m (mv ctx)]
        (.visitFieldInsn m Opcodes/GETSTATIC (:cls ctx) (str "L$" (:id root)) "[B")
        (.visitFieldInsn m Opcodes/GETSTATIC (:cls ctx) (str "LO$" (:id root)) "I")
        (when (not= n root)
          (push-int ctx (- (:offset n) (:offset root)))
          (insn ctx Opcodes/IADD)))

      :else
      (do (push-mem ctx)
          (push-int ctx (:offset n))))))

(defn- push-count
  "Pushes the int number of occurrences of table node t: the DEPENDING ON value, or the OCCURS count."
  [ctx t]
  (if-let [dep (:depending t)]
    (do (emit-num ctx dep)
        (push-int ctx (:occurs t))
        (ldc ctx (str (:name t)))
        (rt ctx "odoCount" (str "(" BD "I" STR ")I")))
    (push-int ctx (:occurs t))))

(defn- emit-loc
  "Pushes (byte[] mem, int offset, int length) for a data reference; returns the resolved node."
  [ctx ref]
  (let [n (data/resolve-data (:data ctx) ref)
        dims (:dims n)
        subs (:subs ref)]
    (when (not= (count dims) (count subs))
      (fail ctx (str (:name ref) " needs " (count dims) " subscript(s), got " (count subs))))
    (when (some #(= :all (:t %)) subs)
      (fail ctx (str (:name ref) "(ALL): ALL subscripts are only allowed in function arguments")))
    (push-base ctx n)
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
      (if-let [t (when-let [t (some->> (:odo n) ((:nodes (:data ctx))))]
                   ;; A receiving group that holds its own DEPENDING ON item uses its maximum length.
                   (let [dep (data/resolve-data (:data ctx) (:depending t))]
                     (when-not (and (:receiving ref) (<= (:offset n) (:offset dep)) (< (:offset dep) (+ (:offset n) (:size n))))
                       t)))]
        (do (push-int ctx (- (:offset t) (:offset n)))
            (push-count ctx t)
            (push-int ctx (:size t))
            (insn ctx Opcodes/IMUL)
            (insn ctx Opcodes/IADD))
        (push-int ctx (data/num-len n))))
    (if (:refmod ref) (dissoc n :justified :alnum-mask :blank-when-zero) n)))

(declare emit-str)

(defn- de-edit
  "Stack: String. With DECIMAL-POINT IS COMMA, a numeric-edited item's text is read with . and , swapped."
  [ctx e]
  (when (and (get-in ctx [:data :special :comma]) (= :ref (:t e)) (not (:refmod e))
             (= :edited (:kind (data/resolve-data (:data ctx) e))))
    (rt ctx "swapPoint" (str "(" STR ")" STR))))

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
    :trunc (do (emit-num ctx (:e e))
               (push-int ctx (:scale e))
               (.visitFieldInsn (mv ctx) Opcodes/GETSTATIC "java/math/RoundingMode" "DOWN" "Ljava/math/RoundingMode;")
               (bd-call ctx "setScale" (str "(ILjava/math/RoundingMode;)" BD)))
    :bin (do (emit-num ctx (:l e))
             (emit-num ctx (:r e))
             (case (:op e)
               :add (bd-call ctx "add" (str "(" BD ")" BD))
               :sub (bd-call ctx "subtract" (str "(" BD ")" BD))
               :mul (bd-call ctx "multiply" (str "(" BD ")" BD))
               :div (rt ctx "div" (str "(" BD BD ")" BD))
               :pow (rt ctx "pow" (str "(" BD BD ")" BD))))
    :fn (if (= :str-str (fn-kind ctx e))
          (do (emit-fn ctx e) (rt ctx "strToNum" (str "(" STR ")" BD)))
          (emit-fn ctx e))
    :ref (if (= :numeric (kind ctx e))
           (let [n (emit-loc ctx e)]
             (push-int ctx (:scale n))
             (push-bool ctx (:signed n))
             (rt ctx "getNum" (str "([BIIIZ)" BD)))
           (do (emit-str ctx e :raw)
               (de-edit ctx e)
               (rt ctx "strToNum" (str "(" STR ")" BD))))))

(defn- emit-str
  "Pushes a String. mode: :display (DISPLAY formatting), :move (COBOL numeric->alnum digits), :raw (storage bytes)."
  [ctx e mode]
  (case (:t e)
    :str (ldc ctx (:v e))
    :num (ldc ctx (if (= mode :display) (:v e) (str/replace (:v e) #"^[+-]" "")))
    :fig (ldc ctx (data/fig-pattern e))
    :local (do (var-insn ctx Opcodes/ALOAD (:idx e))
               (when (= :numeric (:kind e)) (bd-call ctx "toPlainString" (str "()" STR))))
    (:bin :neg) (do (emit-num ctx e) (bd-call ctx "toPlainString" (str "()" STR)))
    :fn (do (emit-fn ctx e)
            (when-not (= :str-str (fn-kind ctx e)) (bd-call ctx "toPlainString" (str "()" STR)))
            (when-let [[st ln] (:refmod e)]
              (emit-num ctx st)
              (if ln (emit-num ctx ln) (insn ctx Opcodes/ACONST_NULL))
              (rt ctx "substr" (str "(" STR BD BD ")" STR))))
    :ref (let [n (emit-loc ctx e)]
           (if (and (= :numeric (field-kind n e)) (not= mode :raw))
             (do (push-int ctx (:scale n))
                 (push-bool ctx (:signed n))
                 (cond
                   (and (= mode :display) (:index n))
                   (do (rt ctx "getNum" (str "([BIIIZ)" BD)) (bd-call ctx "toPlainString" (str "()" STR)))
                   (= mode :display)
                   (rt ctx (if (:blank-when-zero n) "displayBlankWhenZero" "displayNum") (str "([BIIIZ)" STR))
                   :else
                   (do (rt ctx "getNum" (str "([BIIIZ)" BD))
                       (push-int ctx (+ (:digits n) (max 0 (- (:scale n)))))
                       (rt ctx "numToStr" (str "(" BD "I)" STR)))))
             (rt ctx "getStr" (str "([BII)" STR))))))

(defn- push-array
  "Pushes a new array of the given element type (internal name), filled by calling emit on each x."
  [ctx elem-type xs emit]
  (push-int ctx (count xs))
  (.visitTypeInsn (mv ctx) Opcodes/ANEWARRAY elem-type)
  (doseq [[i x] (map-indexed vector xs)]
    (insn ctx Opcodes/DUP)
    (push-int ctx i)
    (emit x)
    (insn ctx Opcodes/AASTORE)))

(def ^:dynamic *options*
  "The compiler switches in effect (see jobol.options)."
  nil)

(def ^:dynamic *compiled-at*
  "FUNCTION WHEN-COMPILED: the time generate started, in the format of FUNCTION CURRENT-DATE."
  nil)

(defn- current-date-string []
  (let [t (java.time.ZonedDateTime/now)
        off (quot (.getTotalSeconds (.getOffset t)) 60)]
    (format "%04d%02d%02d%02d%02d%02d%02d%c%02d%02d" (.getYear t) (.getMonthValue t) (.getDayOfMonth t)
            (.getHour t) (.getMinute t) (.getSecond t) (quot (.getNano t) 10000000)
            (if (neg? off) \- \+) (quot (abs off) 60) (rem (abs off) 60))))

(def ^:private max-all-elements 4096)

(defn- expand-all
  "A function argument with ALL subscripts stands for every element of its table, in storage order:
  X(ALL, 2) is X(1, 2) X(2, 2) …"
  [ctx arg]
  (if-not (and (= :ref (:t arg)) (some #(= :all (:t %)) (:subs arg)))
    [arg]
    (let [dims (:dims (data/resolve-data (:data ctx) arg))
          _ (when (not= (count dims) (count (:subs arg)))
              (fail ctx (str (:name arg) " needs " (count dims) " subscript(s), got " (count (:subs arg)))))
          choices (map (fn [d s]
                         (cond (not= :all (:t s)) [s]
                               (:depending d) (fail ctx (str (:name arg) "(ALL): ALL over an OCCURS DEPENDING ON table is not supported yet"))
                               :else (map #(hash-map :t :num :v (str %)) (range 1 (inc (:count d))))))
                       dims (:subs arg))
          combos (reduce (fn [acc c] (for [xs acc x c] (conj xs x))) [[]] choices)]
      (when (> (count combos) max-all-elements)
        (fail ctx (str (:name arg) "(ALL) has " (count combos) " elements; at most " max-all-elements " are supported")))
      (map #(assoc arg :subs %) combos))))

(defn- emit-fn
  "Pushes a function's result: a BigDecimal for numeric functions, a String otherwise."
  [ctx e]
  (let [{:keys [name args] :as e} (update e :args #(vec (mapcat (partial expand-all ctx) %)))
        k (fn-kind ctx e)
        single-ref (and (= 1 (count args)) (= :ref (:t (first args))) (not (:refmod (first args)))
                        (data/resolve-data (:data ctx) (first args)))]
    (cond
      (and (= name "LENGTH") single-ref (not (:odo single-ref)))
      (do (ldc ctx (str (:size single-ref))) (rt ctx "num" (str "(" STR ")" BD)))
      (= name "WHEN-COMPILED")
      (ldc ctx *compiled-at*)
      :else
      (do (ldc ctx name)
          (if (= k :num-num)
            (push-array ctx "java/math/BigDecimal" args #(emit-num ctx %))
            (push-array ctx "java/lang/String" args #(if (= :kw (:t %)) (ldc ctx (:v %)) (emit-str ctx % :move))))
          (case k
            :num-num (rt ctx "numFn" (str "(" STR "[" BD ")" BD))
            :str-num (rt ctx "strNumFn" (str "(" STR "[" STR ")" BD))
            :str-str (rt ctx "strFn" (str "(" STR "[" STR ")" STR)))))))

(defn- edited-digits
  "[digits scale] of a numeric-edited mask: digit positions, a floating $ + - string counting one less."
  [mask]
  (let [[int-part frac] (str/split (str/replace mask #"CR|DB" "") #"[.V]" 2)
        positions (fn [s] (+ (count (re-seq #"[9Z*P]" s))
                             (reduce + (for [c "$+-"] (max 0 (dec (count (filter #{c} s))))))))]
    [(+ (positions int-part) (positions (or frac ""))) (positions (or frac ""))]))

(defn- store-alnum
  "Stack: mem off len String. Applies JUSTIFIED RIGHT and alphanumeric editing."
  [ctx n]
  (cond
    (:alnum-mask n) (do (ldc ctx (:alnum-mask n)) (rt ctx "setAlnumEdited" (str "([BII" STR STR ")V")))
    (:justified n) (rt ctx "setStrRight" (str "([BII" STR ")V"))
    :else (rt ctx "setStr" (str "([BII" STR ")V"))))

(defn- store-num
  "Stack: mem off len BigDecimal."
  [ctx n k rounded]
  (case k
    :numeric (do (push-int ctx (:scale n))
                 (push-bool ctx (:signed n))
                 (push-bool ctx rounded)
                 (rt ctx (if (:blank-when-zero n) "setNumBlankWhenZero" "setNum") (str "([BII" BD "IZZ)V")))
    :edited (do (when rounded
                  (push-int ctx (second (edited-digits (:mask n))))
                  (rt ctx "round" (str "(" BD "I)" BD)))
                (ldc ctx (:rmask n (:mask n)))
                (rt ctx (if (:blank-when-zero n) "setEditedBlankWhenZero" "setEdited") (str "([BII" BD STR ")V")))
    (do (push-int ctx 0)
        (rt ctx "numToStr" (str "(" BD "I)" STR))
        (store-alnum ctx n))))

(defn- store-str
  "Stack: mem off len String."
  [ctx n k]
  (if (#{:numeric :edited} k)
    (do (rt ctx "strToNum" (str "(" STR ")" BD))
        (store-num ctx n k false))
    (store-alnum ctx n)))

(defn- gen-store-accepted
  "Stack: mem off len String. A numeric DISPLAY receiver follows the :accept switch (see jobol.options)."
  [ctx n k]
  (if (and (= :numeric k) (zero? (:format n 0)))
    (if (= :characters (:accept *options*))
      (rt ctx "setStr" (str "([BII" STR ")V"))
      (do (push-int ctx (:size n))
          (rt ctx "left" (str "(" STR "I)" STR))
          (store-str ctx n k)))
    (store-str ctx n k)))

(def ^:private zero-fig {:t :fig :v :zero})
(def ^:private space-fig {:t :fig :v :space})

(defn- gen-initialize-replacing
  "INITIALIZE ... REPLACING: only the elementary items of the categories named are changed, each by a MOVE."
  [ctx r replacing]
  (let [n (emit-loc ctx r)
        mem (new-local ctx :obj)
        off (new-local ctx :int)]
    (insn ctx Opcodes/POP)
    (var-insn ctx Opcodes/ISTORE off)
    (var-insn ctx Opcodes/ASTORE mem)
    (doseq [[rel t] (data/initialize-targets (:data ctx) (:id n))
            :let [v (replacing (data/category t))]
            :when v]
      (var-insn ctx Opcodes/ALOAD mem)
      (var-insn ctx Opcodes/ILOAD off)
      (push-int ctx rel)
      (insn ctx Opcodes/IADD)
      (push-int ctx (data/num-len t))
      (if (#{:numeric :edited} (:kind t))
        (do (emit-num ctx v) (store-num ctx t (:kind t) false))
        (do (emit-str ctx v :move) (store-alnum ctx t))))))

(defn- gen-move [ctx src dst]
  (let [sk (kind ctx src)
        n (emit-loc ctx (assoc dst :receiving true))
        dk (field-kind n dst)]
    (cond
      (= sk :fig)
      (if (and (= :zero (:v src)) (#{:numeric :edited} dk))
        (do (push-zero ctx) (store-num ctx n dk false))
        (if-let [mask (:alnum-mask n)]
          (let [p (data/fig-pattern src)]
            (ldc ctx (subs (apply str (repeat (count mask) p)) 0 (count mask)))
            (store-alnum ctx n))
          (do (ldc ctx (data/fig-pattern src)) (rt ctx "fill" (str "([BII" STR ")V")))))

      (and (= sk :numeric) (#{:numeric :edited} dk))
      (do (emit-num ctx src) (store-num ctx n dk false))

      ;; a group is moved as an alphanumeric item: its bytes, left-justified, with no conversion
      (and (= sk :group) (or (= :edited dk) (and (= :numeric dk) (zero? (:format n 0)))
                                (and (= :alnum dk) (:alnum-mask n))))
      (do (emit-str ctx src :raw)
          (rt ctx "setStr" (str "([BII" STR ")V")))

      :else
      (do (emit-str ctx src (if (or (= sk :group) (and (= dk :group) (= :ref (:t src)))) :raw :move))
          (when (#{:numeric :edited} dk) (de-edit ctx src))
          (store-str ctx n dk)))))

(defn- gen-assign [ctx {:keys [dst expr rounded]}]
  (let [n (emit-loc ctx dst)]
    (emit-num ctx expr)
    (store-num ctx n (field-kind n dst) rounded)))

(defn- gen-size-checked-assign
  "An assignment under ON SIZE ERROR: when the result does not fit the receiver, or dividing by zero,
  the receiver keeps its value and the int local flag is set."
  [ctx {:keys [dst expr rounded]} flag]
  (let [n (data/resolve-data (:data ctx) dst)
        [digits scale] (case (field-kind n dst)
                         :numeric [(:digits n) (:scale n)]
                         :edited (edited-digits (:mask n))
                         nil)
        v (new-local ctx :obj)
        start (Label.) end (Label.) handler (Label.) error (Label.) done (Label.)]
    (.visitTryCatchBlock (mv ctx) start end handler "java/lang/ArithmeticException")
    (mark ctx start)
    (emit-num ctx expr)
    (mark ctx end)
    (var-insn ctx Opcodes/ASTORE v)
    (when digits
      (var-insn ctx Opcodes/ALOAD v)
      (push-int ctx digits)
      (push-int ctx scale)
      (push-bool ctx rounded)
      (rt ctx "sizeError" (str "(" BD "IIZ)Z"))
      (jump ctx Opcodes/IFNE error))
    (let [n (emit-loc ctx dst)]
      (var-insn ctx Opcodes/ALOAD v)
      (store-num ctx n (field-kind n dst) rounded))
    (jump ctx Opcodes/GOTO done)
    (mark ctx handler)
    (insn ctx Opcodes/POP)
    (mark ctx error)
    (push-int ctx 1)
    (var-insn ctx Opcodes/ISTORE flag)
    (mark ctx done)))

;; ---------------------------------------------------------------- conditions

(def ^:private jump-op
  {:eq Opcodes/IFEQ :ne Opcodes/IFNE :lt Opcodes/IFLT :gt Opcodes/IFGT :le Opcodes/IFLE :ge Opcodes/IFGE})

(def ^:private negated-op {:eq :ne :ne :eq :lt :ge :ge :lt :gt :le :le :gt})

(defn- emit-fig-cmp [ctx x xk fig]
  (if (and (= xk :numeric) (= :zero (:v fig)))
    (do (emit-num ctx x) (push-zero ctx) (bd-call ctx "compareTo" (str "(" BD ")I")))
    (do (emit-str ctx x :raw)
        (ldc ctx (data/fig-pattern fig))
        (if-let [w (get-in ctx [:data :special :collate])]
          (do (ldc ctx w) (rt ctx "cmpFigColl" (str "(" STR STR STR ")I")))
          (rt ctx "cmpFig" (str "(" STR STR ")I"))))))

(defn- emit-cmp-str
  "In a nonnumeric comparison an unsigned DISPLAY item is its characters (BLANK WHEN ZERO: spaces), other numbers their digits."
  [ctx x k]
  (emit-str ctx x (if (and (= k :numeric) (= :ref (:t x))
                           (let [n (data/resolve-data (:data ctx) x)] (and (zero? (:format n 0)) (not (:signed n)))))
                    :raw
                    :move)))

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
      :else (do (emit-cmp-str ctx l lk)
                (emit-cmp-str ctx r rk)
                (if-let [w (get-in ctx [:data :special :collate])]
                  (do (ldc ctx w) (rt ctx "cmpStrColl" (str "(" STR STR STR ")I")))
                  (rt ctx "cmpStr" (str "(" STR STR ")I")))))))

(defn- expand-cond-name [ctx ref]
  (let [c (or (data/resolve-cond (:data ctx) ref)
              (fail ctx (str (:name ref) " is not a condition name")))
        subject (assoc ref :node (:parent c))]
    {:t :or
     :cs (vec (for [{:keys [lo hi]} (:values c)]
                (if hi
                  {:t :and :cs [{:t :rel :op :ge :l subject :r lo} {:t :rel :op :le :l subject :r hi}]}
                  {:t :rel :op :eq :l subject :r lo})))}))

(defn- switch-condition
  "{:switch name :on bool} when ref is an ON/OFF STATUS name of a SPECIAL-NAMES switch (and not a data condition)."
  [ctx ref]
  (when (and (empty? (:quals ref)) (empty? (:subs ref)) (not (data/resolve-cond (:data ctx) ref)))
    (get-in ctx [:data :special :switches (:name ref)])))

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
    :cond-name (let [sw (switch-condition ctx (:ref c))]
                 (cond
                   sw (do (ldc ctx (:switch sw))
                          (rt ctx "switchOn" (str "(" STR ")Z"))
                          (jump ctx (if (= jump-if (:on sw)) Opcodes/IFNE Opcodes/IFEQ) target))
                   (and (:abbrev c) (not (data/resolve-cond (:data ctx) (:ref c))))
                   (gen-jump ctx (:abbrev c) jump-if target)
                   :else (gen-jump ctx (expand-cond-name ctx (:ref c)) jump-if target)))
    :bare (if (= :ref (:t (:e c)))
            (gen-jump ctx {:t :cond-name :ref (:e c)} jump-if target)
            (fail ctx "A condition needs a relation operator, or a relation before it to abbreviate"))
    :sign (gen-jump ctx {:t :rel :op (:op c) :l (:e c) :r {:t :num :v "0"}} (not= jump-if (:negated c)) target)
    :abbrev (fail ctx "An abbreviated condition needs a relation before it to take its subject from")
    :class (let [n (data/resolve-data (:data ctx) (:ref c))]
             (emit-str ctx (:ref c) :raw)
             (if-let [user (:user (:class c))]
               (do (ldc ctx (or (get-in ctx [:data :special :classes user])
                                (fail ctx (str user " is not a CLASS of SPECIAL-NAMES"))))
                   (rt ctx "inClass" (str "(" STR STR ")Z")))
               (case (:class c)
                 :numeric (do (push-bool ctx (and (:signed n) (not (:refmod (:ref c)))))
                              (push-int ctx (data/num-len n))
                              (rt ctx "isNumeric" (str "(" STR "ZI)Z")))
                 :alphabetic (rt ctx "isAlphabetic" (str "(" STR ")Z"))
                 :alphabetic-upper (rt ctx "isAlphabeticUpper" (str "(" STR ")Z"))
                 :alphabetic-lower (rt ctx "isAlphabeticLower" (str "(" STR ")Z"))))
             (jump ctx (if (= jump-if (not (:negated c))) Opcodes/IFNE Opcodes/IFEQ) target))))

;; ---------------------------------------------------------------- procedures

;; Paragraphs become methods P$id()I, driven by run$(start, end) (see gen-procedures). What a paragraph
;; method returns says where control goes: a paragraph id after GO TO, GOBACK, or that it fell off
;; the end of paragraph id (which may be where the innermost PERFORM ends).
(def ^:private GOBACK -1)
(defn- fell-off [id] (- -2 id))

(defn- find-proc
  "{:first id :last id}: the methods a paragraph or section starts at and ends with."
  [ctx proc]
  (let [{:keys [name in]} (if (string? proc) {:name proc} proc)]
    (or (when-not in (get-in ctx [:sections name]))
        (let [cands (filter #(and (= name (:name %)) (or (nil? in) (= in (:section %)))) (:procs ctx))]
          (or (first (filter #(= (:section ctx) (:section %)) cands))
              (first cands)))
        (fail ctx (str "Undefined paragraph or section " name (when in (str " in " in)))))))

(defn- gen-call
  "Out-of-line PERFORM: run the procedures from `from` to the end of `thru`; when the program ended
  inside them (GOBACK, or running off the end of the procedure division), end this one too."
  [ctx from thru]
  (let [cont (Label.)]
    (push-int ctx (:first (find-proc ctx from)))
    (push-int ctx (:last (find-proc ctx (or thru from))))
    (.visitMethodInsn (mv ctx) Opcodes/INVOKESTATIC (:cls ctx) "run$" "(II)I" false)
    (jump ctx Opcodes/IFGE cont)
    (push-int ctx GOBACK)
    (insn ctx Opcodes/IRETURN)
    (mark ctx cont)))

(defn- gen-return-to-driver [ctx code]
  (push-int ctx code)
  (insn ctx Opcodes/IRETURN))

(defn- gen-goto
  "In a paragraph an ALTER names, field A$id holds the target ALTER set (plus one), or 0 for the written one."
  [ctx proc]
  (let [para (:para-first ctx)]
    (if-not (contains? (:alterable ctx) para)
      (gen-return-to-driver ctx (:first (find-proc ctx (or proc (fail ctx "GO TO without a procedure name needs an ALTER")))))
      (let [altered (Label.)]
        (.visitFieldInsn (mv ctx) Opcodes/GETSTATIC (:cls ctx) (str "A$" para) "I")
        (insn ctx Opcodes/DUP)
        (jump ctx Opcodes/IFNE altered)
        (insn ctx Opcodes/POP)
        (if proc
          (gen-return-to-driver ctx (:first (find-proc ctx proc)))
          (do (ldc ctx "COBOL: GO TO in an ALTERable paragraph that was not ALTERed")
              (rt ctx "fail" (str "(" STR ")V"))
              (gen-return-to-driver ctx GOBACK)))
        (mark ctx altered)
        (insn ctx Opcodes/ICONST_1)
        (insn ctx Opcodes/ISUB)
        (insn ctx Opcodes/IRETURN)))))

;; ---------------------------------------------------------------- GO TO DEPENDING, CORRESPONDING

(defn- gen-goto-depending
  "Goes to the n-th procedure when the item's value is n; any other value falls through."
  [ctx {:keys [procs on]}]
  (let [labels (vec (repeatedly (count procs) #(Label.)))
        none (Label.)]
    (emit-num ctx on)
    (rt ctx "toInt" (str "(" BD ")I"))
    (.visitTableSwitchInsn (mv ctx) 1 (count procs) none (into-array Label labels))
    (doseq [[l p] (map vector labels procs)]
      (mark ctx l)
      (gen-return-to-driver ctx (:first (find-proc ctx p))))
    (mark ctx none)))

(defn- corresponding-pairs
  "[from to] refs for the items of two groups that have the same name and the same qualifiers below
  the groups. FILLER and items with REDEFINES or OCCURS are left out, with everything under them.
  numeric? wants both elementary numeric (ADD, SUBTRACT); else one must be elementary (MOVE)."
  [ctx src dst numeric?]
  (let [{:keys [nodes] :as d} (:data ctx)
        group (fn [r] (let [n (data/resolve-data d r)]
                        (when (or (empty? (:children n)) (:refmod r))
                          (fail ctx (str "CORRESPONDING needs group items, " (:name r) " is not one")))
                        n))
        items (fn walk [id path]
                (for [c (:children (nodes id))
                      :let [n (nodes c)]
                      :when (and (:name n) (not (:redefines n)) (not (:occurs n)))
                      :let [p (conj path (:name n))]
                      item (cons [p n] (walk c p))]
                  item))
        a (group src)
        b (group dst)
        to (into {} (items (:id b) []))
        elementary? #(empty? (:children %))
        ref-to (fn [n r] {:t :ref :name (:name n) :node (:id n) :quals [] :subs (:subs r)})]
    (for [[p n1] (items (:id a) [])
          :let [n2 (to p)]
          :when (and n2 (if numeric?
                          (every? #(and (elementary? %) (= :numeric (:kind %))) [n1 n2])
                          (or (elementary? n1) (elementary? n2))))]
      [(ref-to n1 src) (ref-to n2 dst)])))

(defn- corresponding-assigns [ctx {:keys [src dst rounded] :as s} op]
  (assoc (select-keys s [:on-size-error :not-on-size-error])
         :assigns (vec (for [[a b] (corresponding-pairs ctx src dst true)]
                         {:dst b :rounded rounded :expr {:t :bin :op op :l b :r a}}))))

;; ---------------------------------------------------------------- files

(defn- find-file [ctx name]
  (or (get-in ctx [:files name]) (fail ctx (str "Undefined file " name))))

(defn- push-file [ctx file]
  (.visitFieldInsn (mv ctx) Opcodes/GETSTATIC (:cls ctx) (:field file) (str "L" FILE ";")))


(defn- gen-check [ctx file st threshold op]
  (var-insn ctx Opcodes/ILOAD st)
  (push-int ctx threshold)
  (ldc ctx (:name file))
  (ldc ctx op)
  (.visitMethodInsn (mv ctx) Opcodes/INVOKESTATIC FILE "check" (str "(II" STR STR ")V") false))

(defn- gen-status
  "Stack: int status. Stores it into the FILE STATUS item. A status >= threshold then performs the
  applicable USE declarative (one naming the file wins over one for the open mode); with none, the
  run aborts unless the program declared a FILE STATUS. Returns the local holding the status."
  [ctx file threshold op]
  (let [st (new-local ctx :int)
        {:keys [by-file by-mode global]} (:declaratives ctx)
        ;; USE GLOBAL sections of containing programs apply when this program has none of its own
        remote (fn [k] (fn [g] (some-> (get-in g [k]) (update-vals #(assoc % :cls (:cls g))))))
        own (or (by-file (:name file)) (some #(get ((remote :by-file) %) (:name file)) global))
        by-mode (merge (apply merge (map (remote :by-mode) (reverse global))) by-mode)
        gen-use (fn [target]
                  (if (string? target)
                    (gen-call ctx target nil)
                    (do (push-int ctx (:first target))
                        (push-int ctx (:last target))
                        (.visitMethodInsn (mv ctx) Opcodes/INVOKESTATIC (:cls target) "run$" "(II)I" false)
                        (insn ctx Opcodes/POP))))
        fallback #(when-not (:status file) (gen-check ctx file st threshold op))]
    (var-insn ctx Opcodes/ISTORE st)
    (when-let [sref (:status file)]
      (let [n (emit-loc ctx sref)]
        (var-insn ctx Opcodes/ILOAD st)
        (.visitMethodInsn (mv ctx) Opcodes/INVOKESTATIC FILE "statusStr" (str "(I)" STR) false)
        (store-str ctx n (field-kind n sref))))
    (if (or own (seq by-mode))
      (let [done (Label.)]
        (var-insn ctx Opcodes/ILOAD st)
        (push-int ctx threshold)
        (jump ctx Opcodes/IF_ICMPLT done)
        (if own
          (gen-use own)
          (let [mode (new-local ctx :int)]
            (push-file ctx file)
            (.visitMethodInsn (mv ctx) Opcodes/INVOKEVIRTUAL FILE "lastOpenMode" "()I" false)
            (var-insn ctx Opcodes/ISTORE mode)
            (doseq [[m section] by-mode]
              (let [next-mode (Label.)]
                (var-insn ctx Opcodes/ILOAD mode)
                (push-int ctx ({:input 1 :output 2 :extend 3 :i-o 4} m))
                (jump ctx Opcodes/IF_ICMPNE next-mode)
                (gen-use section)
                (jump ctx Opcodes/GOTO done)
                (mark ctx next-mode)))
            (fallback)))
        (mark ctx done))
      (fallback))
    st))

(defn- push-area
  "Pushes (byte[] mem, int offset) of a file's record area, which an EXTERNAL file shares with other programs."
  [ctx area]
  (push-base ctx ((:nodes (:data ctx)) (:first-record area))))

(defn- emit-path [ctx file]
  (let [a (:assign (:sel file))]
    (cond
      (map? a) (ldc ctx (:v a))
      (seq (get-in ctx [:data :by-name a])) (emit-str ctx {:t :ref :name a :quals []} :raw)
      a (do (ldc ctx a)
            (.visitMethodInsn (mv ctx) Opcodes/INVOKESTATIC FILE "external" (str "(" STR ")" STR) false))
      :else (fail ctx (str "SELECT " (:name file) " has no ASSIGN")))))

(declare gen-stmts gen-store-int class-name)

(defn- invoke-file [ctx method desc]
  (.visitMethodInsn (mv ctx) Opcodes/INVOKEVIRTUAL FILE method desc false))

(defn- push-relative-key [ctx file]
  (if-let [rk (:relative-key (:sel file))]
    (do (emit-num ctx rk) (rt ctx "toInt" (str "(" BD ")I")))
    (push-int ctx 0)))

(defn- store-relative-key
  "After a sequential READ/WRITE of a RELATIVE file, the RELATIVE KEY receives the record number."
  [ctx file]
  (when-let [rk (and (= :relative (:org (:sel file))) (:relative-key (:sel file)))]
    (let [n (emit-loc ctx rk)]
      (push-file ctx file)
      (invoke-file ctx "lastRecordNumber" "()I")
      (insn ctx Opcodes/I2L)
      (.visitMethodInsn (mv ctx) Opcodes/INVOKESTATIC "java/math/BigDecimal" "valueOf" (str "(J)" BD) false)
      (store-num ctx n (field-kind n rk) false))))

(defn- gen-io-result
  "Stack: int status. Dispatches on it: the exception phrase (AT END = class 1x, INVALID KEY = class 2x)
  runs on a matching status; on success (< 10) on-success runs, then the NOT phrase."
  [ctx file op {:keys [class handler not-handler on-success]}]
  (let [st (gen-status ctx file (if handler 30 10) op)
        end (Label.)]
    (when handler
      (let [skip (Label.)]
        (var-insn ctx Opcodes/ILOAD st)
        (push-int ctx 10)
        (insn ctx Opcodes/IDIV)
        (push-int ctx class)
        (jump ctx Opcodes/IF_ICMPNE skip)
        (gen-stmts ctx handler)
        (jump ctx Opcodes/GOTO end)
        (mark ctx skip)))
    (var-insn ctx Opcodes/ILOAD st)
    (push-int ctx 10)
    (jump ctx Opcodes/IF_ICMPGE end)
    (when on-success (on-success))
    (gen-stmts ctx not-handler)
    (mark ctx end)))

(defn- key-phrases [s]
  {:class 2 :handler (:invalid-key s) :not-handler (:not-invalid-key s)})

(defn- key-index
  "Position of a RECORD KEY / ALTERNATE RECORD KEY item in the file's key list."
  [ctx file ref]
  (let [id (:id (data/resolve-data (:data ctx) ref))]
    (or (first (keep-indexed #(when (= id %2) %1) (:key-ids file)))
        (fail ctx (str (:name ref) " is not a key of " (:name file))))))

(defn- start-key
  "[key index, length] for START KEY: the key itself, or an item that begins where a key begins
  and is no longer than it (a partial key). The first key, with RECORD KEY, wins."
  [ctx file ref]
  (let [{:keys [nodes]} (:data ctx)
        n (data/resolve-data (:data ctx) ref)
        hit (first (keep-indexed (fn [i id]
                                   (let [k (nodes id)]
                                     (when (and (= (:offset n) (:offset k)) (<= (:size n) (:size k))) i)))
                                 (:key-ids file)))]
    (if hit
      [hit (:size n)]
      (fail ctx (str (:name ref) " does not start where a key of " (:name file) " starts")))))

(defn- record-file
  "The file whose FD declares this record."
  [ctx record verb]
  (let [n (data/resolve-data (:data ctx) record)]
    (or (some->> (:fd n) (find-file ctx))
        (fail ctx (str verb " needs a record name of an FD, got " (:name record))))))

(defn- push-linage
  "Hands the LINAGE clause's current values to the file, which uses them at OPEN and for each new page."
  [ctx file]
  (when-let [lin (:linage file)]
    (push-file ctx file)
    (doseq [k [:lines :footing :top :bottom]]
      (if-let [v (k lin)]
        (do (emit-num ctx v) (rt ctx "toInt" (str "(" BD ")I")))
        (push-int ctx 0)))
    (invoke-file ctx "linage" "(IIII)V")))

(defn- store-linage-counter [ctx file]
  (when (:linage file)
    (gen-store-int ctx {:t :ref :name "LINAGE-COUNTER" :quals [(:name file)] :subs []}
                   #(do (push-file ctx file) (invoke-file ctx "linageCounter" "()I")))))

(defn- gen-open [ctx {:keys [groups]}]
  (doseq [{:keys [mode files]} groups, f files]
    (let [file (find-file ctx f)]
      (when (and (= mode :i-o) (= :line (:org (:sel file))))
        (fail ctx (str "OPEN I-O of LINE SEQUENTIAL file " f " is not supported")))
      (push-linage ctx file)
      (push-file ctx file)
      (emit-path ctx file)
      (push-int ctx ({:input 1 :output 2 :extend 3 :i-o 4} mode))
      (invoke-file ctx "open" (str "(" STR "I)I"))
      (gen-status ctx file 30 "OPEN")
      (store-linage-counter ctx file))))

(defn- gen-read [ctx {:keys [file into next key at-end not-at-end] :as s}]
  (let [file (find-file ctx file)
        {:keys [org access]} (:sel file)
        area (:area file)
        by-key (and (#{:relative :indexed} org)
                    (or (= access :random) (and (= access :dynamic) (not next))))]
    (push-file ctx file)
    (push-area ctx area)
    (push-int ctx (if by-key 1 0))
    (push-int ctx (if key (key-index ctx file key) 0))
    (push-relative-key ctx file)
    (invoke-file ctx "read" "([BIIII)I")
    (gen-io-result ctx file "READ"
                   (merge (if (or at-end not-at-end)
                            {:class 1 :handler at-end :not-handler not-at-end}
                            (key-phrases s))
                          {:on-success #(do (when-not by-key (store-relative-key ctx file))
                                            (when-let [dep (get-in file [:varying :depending])]
                                              (gen-store-int ctx dep (fn [] (push-file ctx file)
                                                                       (invoke-file ctx "lastLength" "()I"))))
                                            (when into
                                              (gen-move ctx {:t :ref :node (:first-record area) :name (:name file) :quals []}
                                                        into)))}))))

(defn- emit-record
  "Pushes (mem, offset, length) of a record to write: its length is the RECORD VARYING DEPENDING ON
  item's value when the file has one."
  [ctx file record]
  (emit-loc ctx record)
  (when-let [dep (get-in file [:varying :depending])]
    (insn ctx Opcodes/POP)
    (emit-num ctx dep)
    (rt ctx "toInt" (str "(" BD ")I"))))

(defn- gen-end-of-page [ctx file {:keys [at-eop not-at-eop]}]
  (when (or at-eop not-at-eop)
    (let [no (Label.) end (Label.)]
      (push-file ctx file)
      (invoke-file ctx "endOfPage" "()Z")
      (jump ctx Opcodes/IFEQ no)
      (gen-stmts ctx at-eop)
      (jump ctx Opcodes/GOTO end)
      (mark ctx no)
      (gen-stmts ctx not-at-eop)
      (mark ctx end))))

(defn- channel-mnemonic?
  "ADVANCING a mnemonic name of SPECIAL-NAMES (C01 IS TOP-OF-PAGE): a printer channel, taken as a new page."
  [ctx e]
  (and (= :ref (:t e)) (empty? (:quals e)) (empty? (:subs e))
       (some->> (get-in ctx [:data :special :mnemonics (:name e)]) (re-matches #"C\d\d|CSP"))))

(defn- gen-write [ctx {:keys [record from advancing lines] :as s}]
  (let [file (record-file ctx record "WRITE")]
    (when (and (or (:at-eop s) (:not-at-eop s)) (not (:linage file)))
      (fail ctx (str "END-OF-PAGE needs a LINAGE clause on " (:name file))))
    (when from (gen-move ctx from record))
    (push-linage ctx file)
    (push-file ctx file)
    (emit-record ctx file record)
    (push-int ctx ({nil 0 :before 1 :after 2} advancing))
    (cond (nil? advancing) (push-int ctx 0)
          (or (= :page lines) (channel-mnemonic? ctx lines)) (push-int ctx -1)
          :else (do (emit-num ctx lines) (rt ctx "toInt" (str "(" BD ")I"))))
    (push-relative-key ctx file)
    (invoke-file ctx "write" "([BIIIII)I")
    (gen-io-result ctx file "WRITE"
                   (assoc (key-phrases s)
                          :on-success #(do (when (= :sequential (:access (:sel file)))
                                             (store-relative-key ctx file))
                                           (store-linage-counter ctx file)
                                           (gen-end-of-page ctx file s))))))

(defn- gen-rewrite [ctx {:keys [record from] :as s}]
  (let [file (record-file ctx record "REWRITE")]
    (when (= :line (:org (:sel file)))
      (fail ctx (str "REWRITE of LINE SEQUENTIAL file " (:name file) " is not supported")))
    (when from (gen-move ctx from record))
    (push-file ctx file)
    (emit-record ctx file record)
    (push-relative-key ctx file)
    (invoke-file ctx "rewrite" "([BIII)I")
    (gen-io-result ctx file "REWRITE" (key-phrases s))))

(defn- gen-delete [ctx s]
  (let [file (find-file ctx (:file s))]
    (when-not (#{:relative :indexed} (:org (:sel file)))
      (fail ctx (str "DELETE needs a RELATIVE or INDEXED file, " (:name file) " is sequential")))
    (push-file ctx file)
    (push-area ctx (:area file))
    (push-relative-key ctx file)
    (invoke-file ctx "delete" "([BII)I")
    (gen-io-result ctx file "DELETE" (key-phrases s))))

(defn- gen-start [ctx {:keys [key key-op] :as s}]
  (let [file (find-file ctx (:file s))
        org (:org (:sel file))
        op ({nil 0 :eq 0 :gt 1 :ge 2} key-op)]
    (when-not (#{:relative :indexed} org)
      (fail ctx (str "START needs a RELATIVE or INDEXED file, " (:name file) " is sequential")))
    (when-not op (fail ctx "START supports KEY =, >, >= (NOT <)"))
    (push-file ctx file)
    (push-area ctx (:area file))
    (push-int ctx op)
    (let [[idx len] (if (and key (= org :indexed)) (start-key ctx file key) [0 Integer/MAX_VALUE])]
      (push-int ctx idx)
      (push-int ctx len))
    (push-relative-key ctx file)
    (invoke-file ctx "start" "([BIIIII)I")
    (gen-io-result ctx file "START" (key-phrases s))))

;; ---------------------------------------------------------------- SORT / MERGE

(defn- find-sort [ctx name]
  (or (get-in ctx [:sorts name]) (fail ctx (str name " is not an SD sort file"))))

(defn- push-sort [ctx sort-file]
  (.visitFieldInsn (mv ctx) Opcodes/GETSTATIC (:cls ctx) (:field sort-file) (str "L" SORT ";")))

(defn- invoke-sort [ctx method desc]
  (.visitMethodInsn (mv ctx) Opcodes/INVOKEVIRTUAL SORT method desc false))

(defn- gen-sort-files [ctx sort-file files method]
  (doseq [f files]
    (let [file (find-file ctx f)]
      (push-sort ctx sort-file)
      (push-file ctx file)
      (emit-path ctx file)
      (invoke-sort ctx method (str "(L" FILE ";" STR ")V")))))

(defn- sort-key-spec
  "[offset length descending numeric scale signed] per key, offsets relative to the SD record."
  [ctx sort-file keys]
  (vec (mapcat (fn [{:keys [descending ref]}]
                 (let [n (data/resolve-data (:data ctx) ref)
                       rel (- (:offset n) (:offset (:area sort-file)))]
                   (when (or (neg? rel) (> (+ rel (:size n)) (:size (:area sort-file))))
                     (fail ctx (str "Sort key " (:name ref) " is not part of " (:name sort-file))))
                   [rel (data/num-len n) (if descending 1 0)
                    (if (= :numeric (:kind n)) 1 0) (or (:scale n) 0) (if (:signed n) 1 0)]))
               keys)))

(defn- gen-sort [ctx {:keys [op file keys using giving input-procedure output-procedure collating]}]
  (let [sort-file (find-sort ctx file)]
    (push-sort ctx sort-file)
    (invoke-sort ctx "begin" "()V")
    (if using
      (gen-sort-files ctx sort-file using "addFile")
      (gen-call ctx (first input-procedure) (second input-procedure)))
    (push-sort ctx sort-file)
    (push-int-array ctx (sort-key-spec ctx sort-file keys))
    (if-let [w (if collating
                 ((get-in ctx [:data :special :weights-of]) collating)
                 (get-in ctx [:data :special :collate]))]
      (ldc ctx w)
      (insn ctx Opcodes/ACONST_NULL))
    (invoke-sort ctx (if (= :merge op) "merge" "sort") (str "([I" STR ")V"))
    (if giving
      (gen-sort-files ctx sort-file giving "writeFile")
      (gen-call ctx (first output-procedure) (second output-procedure)))))

(defn- gen-release [ctx {:keys [record from]}]
  (let [n (data/resolve-data (:data ctx) record)
        sort-file (or (some->> (:fd n) (get (:sorts ctx)))
                      (fail ctx (str "RELEASE needs a record of an SD, got " (:name record))))]
    (when from (gen-move ctx from record))
    (push-sort ctx sort-file)
    (push-mem ctx)
    (push-int ctx (:offset (:area sort-file)))
    (invoke-sort ctx "release" "([BI)V")))

(defn- gen-return-record [ctx {:keys [file into at-end not-at-end]}]
  (let [sort-file (find-sort ctx file)
        st (new-local ctx :int)
        not-end (Label.)
        end (Label.)]
    (push-sort ctx sort-file)
    (push-mem ctx)
    (push-int ctx (:offset (:area sort-file)))
    (invoke-sort ctx "returnRecord" "([BI)I")
    (var-insn ctx Opcodes/ISTORE st)
    (var-insn ctx Opcodes/ILOAD st)
    (jump ctx Opcodes/IFEQ not-end)
    (gen-stmts ctx at-end)
    (jump ctx Opcodes/GOTO end)
    (mark ctx not-end)
    (when into
      (gen-move ctx {:t :ref :node (:first-record (:area sort-file)) :name file :quals []} into))
    (gen-stmts ctx not-at-end)
    (mark ctx end)))

(defn- gen-close [ctx {:keys [files]}]
  (doseq [{f :file :keys [lock reel no-rewind]} files]
    (let [file (find-file ctx f)]
      (push-file ctx file)
      (invoke-file ctx (cond reel "closeReel" no-rewind "closeNoRewind" :else "close") "()I")
      (gen-status ctx file 30 "CLOSE")
      (when lock
        (push-file ctx file)
        (invoke-file ctx "lock" "()V")))))

(defn- gen-stop-run [ctx]
  (.visitTypeInsn (mv ctx) Opcodes/NEW "jobol/rt/StopRun")
  (insn ctx Opcodes/DUP)
  (.visitMethodInsn (mv ctx) Opcodes/INVOKESPECIAL "jobol/rt/StopRun" "<init>" "()V" false)
  (insn ctx Opcodes/ATHROW))

;; ---------------------------------------------------------------- CALL

(def ^:private return-code-ref {:t :ref :name "RETURN-CODE" :quals [] :subs []})

(defn- push-program-name [ctx target]
  (if (= :ref (:t target)) (emit-str ctx target :raw) (ldc ctx (:v target)))
  (.visitLdcInsn (mv ctx) (Type/getObjectType (:cls ctx))))

(defn- gen-call-program
  "CALL: arguments become parallel (byte[][], int[]) arrays. BY REFERENCE passes the caller's own
  storage; BY CONTENT/VALUE and literals pass a copy. The callee's RETURN-CODE comes back as an int."
  [ctx {:keys [target args on-exception not-on-exception]}]
  (let [bufs (new-local ctx :obj)
        offs (new-local ctx :obj)
        rc (new-local ctx :int)
        handled (or on-exception not-on-exception)
        missing (Label.)
        end (Label.)]
    (when handled
      (push-program-name ctx target)
      (rt ctx "callable" (str "(" STR CLASS ")Z"))
      (jump ctx Opcodes/IFEQ missing))
    (push-int ctx (count args))
    (.visitTypeInsn (mv ctx) Opcodes/ANEWARRAY "[B")
    (var-insn ctx Opcodes/ASTORE bufs)
    (push-int ctx (count args))
    (.visitIntInsn (mv ctx) Opcodes/NEWARRAY Opcodes/T_INT)
    (var-insn ctx Opcodes/ASTORE offs)
    (doseq [[i {:keys [mode e]}] (map-indexed vector args)]
      (if (and (= :reference mode) (= :ref (:t e)))
        (let [m (new-local ctx :obj)
              o (new-local ctx :int)]
          (emit-loc ctx e)
          (insn ctx Opcodes/POP)
          (var-insn ctx Opcodes/ISTORE o)
          (var-insn ctx Opcodes/ASTORE m)
          (var-insn ctx Opcodes/ALOAD bufs) (push-int ctx i) (var-insn ctx Opcodes/ALOAD m) (insn ctx Opcodes/AASTORE)
          (var-insn ctx Opcodes/ALOAD offs) (push-int ctx i) (var-insn ctx Opcodes/ILOAD o) (insn ctx Opcodes/IASTORE))
        (do (var-insn ctx Opcodes/ALOAD bufs)
            (push-int ctx i)
            (case (:t e)
              :ref (do (emit-loc ctx e) (rt ctx "copyBytes" "([BII)[B"))
              (:str :num) (do (ldc ctx (:v e)) (rt ctx "bytes" (str "(" STR ")[B")))
              (fail ctx "Figurative constants cannot be passed to CALL"))
            (insn ctx Opcodes/AASTORE))))
    (push-program-name ctx target)
    (var-insn ctx Opcodes/ALOAD bufs)
    (var-insn ctx Opcodes/ALOAD offs)
    (rt ctx "call" (str "(" STR CLASS "[[B[I)I"))
    (var-insn ctx Opcodes/ISTORE rc)
    (let [n (emit-loc ctx return-code-ref)]
      (insn ctx Opcodes/POP)
      (push-int ctx (data/num-len n))
      (var-insn ctx Opcodes/ILOAD rc)
      (insn ctx Opcodes/I2L)
      (.visitMethodInsn (mv ctx) Opcodes/INVOKESTATIC "java/math/BigDecimal" "valueOf" (str "(J)" BD) false)
      (push-int ctx (or (:scale n) 0))
      (push-bool ctx (:signed n))
      (push-bool ctx false)
      (rt ctx "setNum" (str "([BII" BD "IZZ)V")))
    (gen-stmts ctx not-on-exception)
    (when handled
      (jump ctx Opcodes/GOTO end)
      (mark ctx missing)
      (gen-stmts ctx on-exception)
      (mark ctx end))))

(defn- gen-cancel [ctx {:keys [targets]}]
  (doseq [t targets]
    (push-program-name ctx t)
    (rt ctx "cancel" (str "(" STR CLASS ")V"))))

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
      :varying (let [lvs (vec (cons lp (:afters lp)))
                     n (count lvs)
                     init #(gen-assign ctx {:dst (:var %) :expr (:from %)})
                     step #(gen-assign ctx {:dst (:var %) :expr {:t :bin :op :add :l (:var %) :r (:by %)}})]
                 (run! init lvs)
                 (if (:after lp)
                   (do (mark ctx top)
                       (body-fn inner)
                       (doseq [i (range (dec n) -1 -1)]
                         (let [next (if (zero? i) end (Label.))]
                           (gen-jump ctx (:cond (lvs i)) true next)
                           (step (lvs i))
                           (run! init (subvec lvs (inc i)))
                           (jump ctx Opcodes/GOTO top)
                           (when (pos? i) (mark ctx next)))))
                   (let [tests (vec (repeatedly n #(Label.)))
                         resets (vec (repeatedly n #(Label.)))]
                     (doseq [i (range n)]
                       (mark ctx (tests i))
                       (gen-jump ctx (:cond (lvs i)) true (if (zero? i) end (resets i))))
                     (body-fn inner)
                     (step (peek lvs))
                     (jump ctx Opcodes/GOTO (peek tests))
                     (doseq [i (range (dec n) 0 -1)]
                       (mark ctx (resets i))
                       (step (lvs (dec i)))
                       (init (lvs i))
                       (jump ctx Opcodes/GOTO (tests (dec i))))))))
    (mark ctx end)))

;; ---------------------------------------------------------------- SEARCH

(declare gen-add-int gen-store-int)

(defn- simple-ref [nm] {:t :ref :name nm :quals [] :subs []})

(defn- search-table [ctx ref]
  (let [t (data/resolve-data (:data ctx) (assoc ref :subs []))]
    (when-not (:occurs t) (fail ctx (str "SEARCH: " (:name ref) " has no OCCURS")))
    t))

(defn- gen-search [ctx {:keys [table varying at-end whens]}]
  (let [t (search-table ctx table)
        own (some #{(:name varying)} (:indexed-by t))
        idx (simple-ref (or own (first (:indexed-by t))
                            (fail ctx (str "SEARCH: " (:name t) " needs INDEXED BY"))))
        n (new-local ctx :int)
        top (Label.) end-l (Label.) at-end-l (Label.)]
    (push-count ctx t)
    (var-insn ctx Opcodes/ISTORE n)
    (mark ctx top)
    (emit-num ctx idx)
    (rt ctx "toInt" (str "(" BD ")I"))
    (var-insn ctx Opcodes/ILOAD n)
    (jump ctx Opcodes/IF_ICMPGT at-end-l)
    (doseq [{c :when body :body} whens]
      (let [next-l (Label.)]
        (gen-jump ctx c false next-l)
        (gen-stmts ctx body)
        (jump ctx Opcodes/GOTO end-l)
        (mark ctx next-l)))
    (gen-add-int ctx idx #(push-int ctx 1))
    (when (and varying (not own)) (gen-add-int ctx varying #(push-int ctx 1)))
    (jump ctx Opcodes/GOTO top)
    (mark ctx at-end-l)
    (gen-stmts ctx at-end)
    (mark ctx end-l)))

(defn- search-all-keys
  "The WHEN of a SEARCH ALL as [key-ref value descending?] in the table's KEY order."
  [ctx t c]
  (let [dirs (into {} (for [{:keys [dir names]} (:keys t), nm names] [nm dir]))
        order (vec (mapcat :names (:keys t)))
        rels (if (= :and (:t c)) (:cs c) [c])
        ;; A condition name with one value, on a key: WHEN LASTA (IDX) is DEC-KEY (IDX) = "AA".
        cond-key (fn [r]
                   (let [ref (case (:t r) :bare (:e r) :cond-name (:ref r) nil)
                         cn (when (= :ref (:t ref)) (data/resolve-cond (:data ctx) ref))
                         [{:keys [lo hi]} more] (:values cn)]
                     (when (and cn lo (not hi) (not more) (dirs (first (:path cn))))
                       [(assoc ref :name (first (:path cn)) :node (:parent cn)) lo])))
        pairs (for [r rels]
                (let [[k v] (cond (and (= :rel (:t r)) (= :eq (:op r)) (dirs (:name (:l r)))) [(:l r) (:r r)]
                                  (and (= :rel (:t r)) (= :eq (:op r)) (dirs (:name (:r r)))) [(:r r) (:l r)]
                                  (cond-key r) (cond-key r)
                                  :else (fail ctx (str "SEARCH ALL: WHEN must be KEY = value conditions joined by AND, keys of "
                                                       (:name t) ": " (str/join ", " order))))]
                  [k v (= :desc (dirs (:name k)))]))]
    (when (empty? order) (fail ctx (str "SEARCH ALL: " (:name t) " needs ASCENDING or DESCENDING KEY")))
    (sort-by #(.indexOf ^java.util.List order (:name (first %))) pairs)))

(defn- gen-search-all [ctx {:keys [table at-end whens]}]
  (let [t (search-table ctx table)
        idx (simple-ref (or (first (:indexed-by t)) (fail ctx (str "SEARCH ALL: " (:name t) " needs INDEXED BY"))))
        {c :when body :body} (first whens)
        keys (search-all-keys ctx t c)
        [lo hi mid cmp] (repeatedly 4 #(new-local ctx :int))
        top (Label.) decide (Label.) found (Label.) higher (Label.) end-l (Label.) at-end-l (Label.)]
    (push-int ctx 1)
    (var-insn ctx Opcodes/ISTORE lo)
    (push-count ctx t)
    (var-insn ctx Opcodes/ISTORE hi)
    (mark ctx top)
    (var-insn ctx Opcodes/ILOAD lo)
    (var-insn ctx Opcodes/ILOAD hi)
    (jump ctx Opcodes/IF_ICMPGT at-end-l)
    (var-insn ctx Opcodes/ILOAD lo)
    (var-insn ctx Opcodes/ILOAD hi)
    (insn ctx Opcodes/IADD)
    (push-int ctx 1)
    (insn ctx Opcodes/IUSHR)
    (var-insn ctx Opcodes/ISTORE mid)
    (gen-store-int ctx idx #(var-insn ctx Opcodes/ILOAD mid))
    (doseq [[k v desc] keys]
      (emit-cmp ctx k v)
      (when desc (insn ctx Opcodes/INEG))
      (var-insn ctx Opcodes/ISTORE cmp)
      (var-insn ctx Opcodes/ILOAD cmp)
      (jump ctx Opcodes/IFNE decide))
    (jump ctx Opcodes/GOTO found)
    (mark ctx decide)
    (var-insn ctx Opcodes/ILOAD cmp)
    (jump ctx Opcodes/IFGT higher)
    (var-insn ctx Opcodes/ILOAD mid)
    (push-int ctx 1)
    (insn ctx Opcodes/IADD)
    (var-insn ctx Opcodes/ISTORE lo)
    (jump ctx Opcodes/GOTO top)
    (mark ctx higher)
    (var-insn ctx Opcodes/ILOAD mid)
    (push-int ctx 1)
    (insn ctx Opcodes/ISUB)
    (var-insn ctx Opcodes/ISTORE hi)
    (jump ctx Opcodes/GOTO top)
    (mark ctx found)
    (gen-stmts ctx body)
    (jump ctx Opcodes/GOTO end-l)
    (mark ctx at-end-l)
    (gen-stmts ctx at-end)
    (mark ctx end-l)))

(defn- cond-name? [ctx e]
  (and (= :ref (:t e)) (not (:refmod e)) (or (data/resolve-cond (:data ctx) e) (switch-condition ctx e))))

(defn- eval-subject
  "An EVALUATE subject: :true, :false, {:cond c} or {:value e} (a bare name that is not a condition name)."
  [ctx s]
  (cond (keyword? s) s
        (and (= :bare (:t s)) (not (cond-name? ctx (:e s)))) {:value (:e s)}
        :else {:cond s}))

(defn- as-range
  "A WHEN object read as [NOT] value [THRU value]: it may have been parsed as a bare condition."
  [ctx o]
  (cond (:value o) o
        (= :bare (:t o)) {:value (:e o)}
        (and (= :not (:t o)) (= :bare (:t (:c o)))) {:value (:e (:c o)) :not true}
        :else (fail ctx "EVALUATE: a WHEN object for a value subject needs a value, ANY, or a range")))

(defn- as-condition
  "A WHEN object read as a condition: a bare name in a range-shaped object is a condition name."
  [ctx o]
  (cond (:t o) o
        (and (:value o) (not (:thru o)) (= :ref (:t (:value o))))
        (cond->> {:t :cond-name :ref (:value o)} (:not o) (hash-map :t :not :c))
        :else (fail ctx "EVALUATE: a WHEN object for TRUE or FALSE needs a condition")))

(defn- when-pair
  "The condition for one subject/object pair; :always or :never when it does not depend on data."
  [ctx subj o]
  (let [truth #(if (= % :true) :always :never)]
    (cond
      (= o :any) :always
      (:local subj)
      (let [{:keys [value thru not]} (as-range ctx o)
            c (if thru
                {:t :and :cs [{:t :rel :op :ge :l (:local subj) :r value}
                              {:t :rel :op :le :l (:local subj) :r thru}]}
                {:t :rel :op :eq :l (:local subj) :r value})]
        (if not {:t :not :c c} c))
      (:cond subj)
      (case o
        :true (:cond subj)
        :false {:t :not :c (:cond subj)}
        (fail ctx "EVALUATE: a WHEN object for a condition subject must be TRUE, FALSE or ANY"))
      (keyword? o) (truth (if (= o subj) :true :false))
      (= subj :true) (as-condition ctx o)
      :else {:t :not :c (as-condition ctx o)})))

(defn- gen-evaluate [ctx {:keys [subjects whens other]}]
  (let [end (Label.)
        subjs (vec (for [s subjects
                         :let [s (eval-subject ctx s)]]
                     (if-let [e (:value s)]
                       (let [k (if (= :numeric (kind ctx e)) :numeric :alnum)
                             idx (new-local ctx :ref)]
                         (if (= k :numeric) (emit-num ctx e) (emit-str ctx e :move))
                         (var-insn ctx Opcodes/ASTORE idx)
                         {:local {:t :local :idx idx :kind k}})
                       s)))
        phrase (fn [objs]
                 (when (not= (count objs) (count subjs))
                   (fail ctx (str "EVALUATE has " (count subjs) " subject(s), a WHEN has " (count objs) " object(s)")))
                 (let [cs (map #(when-pair ctx %1 %2) subjs objs)]
                   (cond (some #{:never} cs) :never
                         (every? #{:always} cs) :always
                         :else {:t :and :cs (vec (remove #{:always} cs))})))]
    (doseq [{:keys [objs body]} whens]
      (let [next-when (Label.)
            cs (remove #{:never} (map phrase objs))]
        (when (seq cs)
          (when-not (some #{:always} cs)
            (gen-jump ctx {:t :or :cs (vec cs)} false next-when))
          (gen-stmts ctx body)
          (jump ctx Opcodes/GOTO end))
        (mark ctx next-when)))
    (when other (gen-stmts ctx other))
    (mark ctx end)))

(defn- gen-display [ctx {:keys [items newline string-only]}]
  (let [m (mv ctx)]
    (.visitTypeInsn m Opcodes/NEW SB)
    (insn ctx Opcodes/DUP)
    (.visitMethodInsn m Opcodes/INVOKESPECIAL SB "<init>" "()V" false)
    (doseq [it items]
      (emit-str ctx it :display)
      (when (and (get-in ctx [:data :special :comma]) (= :numeric (kind ctx it)))
        (rt ctx "swapPoint" (str "(" STR ")" STR)))
      (.visitMethodInsn m Opcodes/INVOKEVIRTUAL SB "append" (str "(" STR ")L" SB ";") false))
    (.visitMethodInsn m Opcodes/INVOKEVIRTUAL SB "toString" (str "()" STR) false)
    (when-not string-only
      (push-bool ctx newline)
      (rt ctx "display" (str "(" STR "Z)V")))))

;; ---------------------------------------------------------------- screen I/O

(def ^:private screen-attr-bits
  {"HIGHLIGHT" 1 "REVERSE-VIDEO" 2 "BLINK" 4 "UNDERLINE" 8 "BLANK SCREEN" 16 "ERASE EOL" 32
   "ERASE EOS" 64 "BELL" 128 "BEEP" 128 "SECURE" 256 "NO-ECHO" 256 "PROMPT" 512 "UPDATE" 1024
   "AUTO" 2048 "AUTO-SKIP" 2048 "BLANK LINE" 4096 "LOWLIGHT" 0})

(defn- push-screen-int [ctx e default]
  (if e
    (do (emit-num ctx e) (rt ctx "toInt" (str "(" BD ")I")))
    (push-int ctx default)))

(defn- push-position
  "Pushes (int line, int col); 0 means unchanged."
  [ctx {:keys [at line col]}]
  (if at
    (let [digits (if (= :num (:t at))
                   (count (re-seq #"[0-9]" (:v at)))
                   (let [n (data/resolve-data (:data ctx) at)] (:digits n (:size n))))]
      (push-screen-int ctx at 0) (push-bool ctx (> digits 4)) (rt ctx "atLine" "(IZ)I")
      (push-screen-int ctx at 0) (push-bool ctx (> digits 4)) (rt ctx "atCol" "(IZ)I"))
    (do (push-screen-int ctx line 0)
        (push-screen-int ctx col 0))))

(defn- push-attrs
  "Pushes (int attrs, int fg, int bg)."
  [ctx {:keys [attrs fg bg]}]
  (push-int ctx (reduce + 0 (map screen-attr-bits (set attrs))))
  (push-screen-int ctx fg -1)
  (push-screen-int ctx bg -1))

(defn- gen-display-at [ctx {:keys [items]}]
  (doseq [{:keys [spec] :as item} items]
    (gen-display ctx {:items (:items item) :newline nil :string-only true})
    (push-position ctx spec)
    (push-attrs ctx spec)
    (rt ctx "displayAt" (str "(" STR "IIIII)V"))))

(defn- accept-width
  "Characters an ACCEPT AT field takes: the item's size, plus room for a sign and a decimal point."
  [n k]
  (if (= k :numeric)
    (+ (:digits n) (if (:signed n) 1 0) (if (pos? (or (:scale n) 0)) 1 0))
    (:size n)))

(defn- gen-accept-at [ctx {:keys [dst spec]}]
  (let [n (emit-loc ctx dst)
        k (field-kind n dst)]
    (push-position ctx spec)
    (push-int ctx (accept-width n k))
    (push-attrs ctx spec)
    (push-int ctx (int (first (or (:prompt spec) "_"))))
    (if (= k :numeric)
      (do (emit-num ctx dst)
          (.visitMethodInsn (mv ctx) Opcodes/INVOKEVIRTUAL "java/math/BigDecimal" "toPlainString" (str "()" STR) false))
      (emit-str ctx dst :move))
    (rt ctx "acceptAt" (str "(IIIIIII" STR ")" STR))
    (store-str ctx n k)))

;; ---------------------------------------------------------------- STRING / UNSTRING / INSPECT

(defn- push-int->bd [ctx push]
  (push)
  (insn ctx Opcodes/I2L)
  (.visitMethodInsn (mv ctx) Opcodes/INVOKESTATIC "java/math/BigDecimal" "valueOf" (str "(J)" BD) false))

(defn- gen-store-int [ctx ref push]
  (let [n (emit-loc ctx ref)]
    (push-int->bd ctx push)
    (store-num ctx n (field-kind n ref) false)))

(defn- gen-add-int [ctx ref push]
  (let [n (emit-loc ctx ref)]
    (emit-num ctx ref)
    (push-int->bd ctx push)
    (bd-call ctx "add" (str "(" BD ")" BD))
    (store-num ctx n (field-kind n ref) false)))

(defn- gen-overflow [ctx push-flag on-overflow not-on-overflow]
  (when (or on-overflow not-on-overflow)
    (let [no (Label.) end (Label.)]
      (push-flag)
      (jump ctx Opcodes/IFEQ no)
      (gen-stmts ctx on-overflow)
      (jump ctx Opcodes/GOTO end)
      (mark ctx no)
      (gen-stmts ctx not-on-overflow)
      (mark ctx end))))

(defn- push-pointer [ctx pointer]
  (if pointer
    (do (emit-num ctx pointer) (rt ctx "toInt" (str "(" BD ")I")))
    (push-int ctx 1)))

(defn- gen-string [ctx {:keys [groups target pointer on-overflow not-on-overflow]}]
  (let [items (for [g groups, src (:sources g)] [src (:delim g)])
        r (new-local ctx :int)]
    (emit-loc ctx target)
    (push-array ctx "java/lang/String" (map first items) #(emit-str ctx % (if (= :ref (:t %)) :raw :move)))
    (push-array ctx "java/lang/String" (map second items)
                #(if (= :size %) (insn ctx Opcodes/ACONST_NULL) (emit-str ctx % :move)))
    (push-pointer ctx pointer)
    (rt ctx "stringInto" (str "([BII[" STR "[" STR "I)I"))
    (var-insn ctx Opcodes/ISTORE r)
    (when pointer
      (gen-store-int ctx pointer #(do (var-insn ctx Opcodes/ILOAD r) (insn ctx Opcodes/ICONST_1) (insn ctx Opcodes/IUSHR))))
    (gen-overflow ctx #(do (var-insn ctx Opcodes/ILOAD r) (insn ctx Opcodes/ICONST_1) (insn ctx Opcodes/IAND))
                  on-overflow not-on-overflow)))

(defn- gen-unstring [ctx {:keys [src delims targets pointer tallying on-overflow not-on-overflow]}]
  (let [n (count targets)
        [parts found counts res] (repeatedly 4 #(new-local ctx :obj))
        load (fn [arr i op] (var-insn ctx Opcodes/ALOAD arr) (push-int ctx i) (insn ctx op))
        res-at (fn [i] #(load res i Opcodes/IALOAD))]
    (emit-str ctx src :move)
    (push-array ctx "java/lang/String" (map :e delims) #(emit-str ctx % :move))
    (push-int ctx (count delims))
    (.visitIntInsn (mv ctx) Opcodes/NEWARRAY Opcodes/T_BOOLEAN)
    (doseq [[i d] (map-indexed vector delims) :when (:all d)]
      (insn ctx Opcodes/DUP) (push-int ctx i) (insn ctx Opcodes/ICONST_1) (insn ctx Opcodes/BASTORE))
    (push-int-array ctx (for [t targets :let [tn (data/resolve-data (:data ctx) (:target t))]]
                          (:digits tn (:size tn))))
    (push-pointer ctx pointer)
    (push-int ctx n) (.visitTypeInsn (mv ctx) Opcodes/ANEWARRAY "java/lang/String")
    (insn ctx Opcodes/DUP) (var-insn ctx Opcodes/ASTORE parts)
    (push-int ctx n) (.visitTypeInsn (mv ctx) Opcodes/ANEWARRAY "java/lang/String")
    (insn ctx Opcodes/DUP) (var-insn ctx Opcodes/ASTORE found)
    (push-int ctx n) (.visitIntInsn (mv ctx) Opcodes/NEWARRAY Opcodes/T_INT)
    (insn ctx Opcodes/DUP) (var-insn ctx Opcodes/ASTORE counts)
    (rt ctx "unstring" (str "(" STR "[" STR "[Z[II[" STR "[" STR "[I)[I"))
    (var-insn ctx Opcodes/ASTORE res)
    (doseq [[i t] (map-indexed vector targets)]
      (let [skip (Label.)]
        ((res-at 0)) (push-int ctx i) (jump ctx Opcodes/IF_ICMPLE skip)
        (let [tn (emit-loc ctx (:target t))]
          (load parts i Opcodes/AALOAD)
          (store-str ctx tn (field-kind tn (:target t))))
        (when-let [d (:delimiter-in t)]
          (let [dn (emit-loc ctx d)]
            (load found i Opcodes/AALOAD)
            (store-str ctx dn (field-kind dn d))))
        (when-let [c (:count-in t)]
          (gen-store-int ctx c #(load counts i Opcodes/IALOAD)))
        (mark ctx skip)))
    (when pointer (gen-store-int ctx pointer (res-at 1)))
    (when tallying (gen-add-int ctx tallying (res-at 0)))
    (gen-overflow ctx (res-at 2) on-overflow not-on-overflow)))

(def ^:private inspect-modes {:characters 0 :all 1 :leading 2 :first 3})

(defn- push-region [ctx regions which]
  (if-let [e (some #(when (= which (:ba %)) (:e %)) regions)]
    (emit-str ctx e :move)
    (insn ctx Opcodes/ACONST_NULL)))

(defn- gen-inspect [ctx {:keys [subject tallying replacing converting]}]
  (let [m (mv ctx)
        push-opt #(if % (emit-str ctx % :move) (insn ctx Opcodes/ACONST_NULL))
        sn (data/resolve-data (:data ctx) subject)
        ;; a signed DISPLAY item with the sign over a digit is inspected as its digits
        punched (and (= :numeric (field-kind sn subject)) (:signed sn) (#{0 4} (:format sn 0)))
        push-subject #(do (emit-str ctx subject :raw) (when punched (rt ctx "unpunch" (str "(" STR ")" STR))))
        store-subject #(do (when punched
                             (emit-str ctx subject :raw)
                             (rt ctx "repunch" (str "(" STR STR ")" STR)))
                           (rt ctx "setStr" (str "([BII" STR ")V")))]
    (if converting
      (let [{:keys [from to regions]} converting]
        (emit-loc ctx subject)
        (push-subject)
        (emit-str ctx from :move)
        (emit-str ctx to :move)
        (push-region ctx regions :before)
        (push-region ctx regions :after)
        (.visitMethodInsn m Opcodes/INVOKESTATIC "jobol/rt/Inspect" "convert" (str "(" STR STR STR STR STR ")" STR) false)
        (store-subject))
      (let [insp (new-local ctx :obj)
            add-op (fn [counter {:keys [mode pattern by regions]}]
                     (var-insn ctx Opcodes/ALOAD insp)
                     (push-int ctx (inspect-modes mode))
                     (push-opt pattern)
                     (push-opt by)
                     (push-int ctx counter)
                     (push-region ctx regions :before)
                     (push-region ctx regions :after)
                     (.visitMethodInsn m Opcodes/INVOKEVIRTUAL "jobol/rt/Inspect" "op"
                                       (str "(I" STR STR "I" STR STR ")Ljobol/rt/Inspect;") false)
                     (insn ctx Opcodes/POP))]
        (.visitTypeInsn m Opcodes/NEW "jobol/rt/Inspect")
        (insn ctx Opcodes/DUP)
        (push-subject)
        (.visitMethodInsn m Opcodes/INVOKESPECIAL "jobol/rt/Inspect" "<init>" (str "(" STR ")V") false)
        (var-insn ctx Opcodes/ASTORE insp)
        (doseq [[ci clause] (map-indexed vector tallying), op (:ops clause)]
          (add-op ci op))
        (doseq [op replacing]
          (add-op -1 op))
        (when (seq tallying)
          (let [arr (new-local ctx :obj)]
            (var-insn ctx Opcodes/ALOAD insp)
            (push-int ctx (count tallying))
            (.visitMethodInsn m Opcodes/INVOKEVIRTUAL "jobol/rt/Inspect" "tally" "(I)[I" false)
            (var-insn ctx Opcodes/ASTORE arr)
            (doseq [[ci clause] (map-indexed vector tallying)]
              (gen-add-int ctx (:counter clause)
                           #(do (var-insn ctx Opcodes/ALOAD arr) (push-int ctx ci) (insn ctx Opcodes/IALOAD))))))
        (when (seq replacing)
          (emit-loc ctx subject)
          (var-insn ctx Opcodes/ALOAD insp)
          (.visitMethodInsn m Opcodes/INVOKEVIRTUAL "jobol/rt/Inspect" "replace" (str "()" STR) false)
          (store-subject))))))

(defn- shared-operand
  "The part of an arithmetic statement's result that is the same for every receiver: all of it after
  GIVING, or the operand combined with each receiver (ADD x TO a b). COBOL computes it once, before
  any receiver changes."
  [assigns]
  (let [part (fn [{:keys [dst expr]}]
               (cond (not= :bin (:t expr)) expr
                     (= dst (:r expr)) (:l expr)
                     (= dst (:l expr)) (:r expr)
                     :else expr))
        parts (if (apply = (map :expr assigns)) (map :expr assigns) (map part assigns))]
    (when (and (next assigns) (apply = parts) (#{:ref :bin :neg :fn} (:t (first parts))))
      (first parts))))

(defn- substitute [x from to]
  (cond (= x from) to
        (= :bin (:t x)) (-> x (update :l substitute from to) (update :r substitute from to))
        :else x))

(defn- gen-compute [ctx {:keys [assigns remainder on-size-error not-on-size-error]}]
  (let [shared (shared-operand assigns)
        local (when shared {:t :local :idx (new-local ctx :obj) :kind :numeric})
        assigns (if shared (mapv #(update % :expr substitute shared local) assigns) assigns)
        rem-assign (when-let [{:keys [ref dividend divisor]} remainder]
                     (let [{:keys [dst expr rounded]} (first assigns)
                           ;; the quotient the remainder uses is not rounded, even when the stored one is
                           q (if rounded
                               {:t :trunc :e expr :scale (or (:scale (data/resolve-data (:data ctx) dst)) 0)}
                               dst)]
                       {:dst ref
                        :expr {:t :bin :op :sub :l dividend
                               :r {:t :bin :op :mul :l q :r divisor}}}))
        eval-shared #(when shared (emit-num ctx shared) (var-insn ctx Opcodes/ASTORE (:idx local)))]
    (if (or on-size-error not-on-size-error)
      (let [flag (new-local ctx :int)
            start (Label.) end (Label.) handler (Label.) stores (Label.) done (Label.)]
        (push-int ctx 0)
        (var-insn ctx Opcodes/ISTORE flag)
        (when shared
          (.visitTryCatchBlock (mv ctx) start end handler "java/lang/ArithmeticException")
          (mark ctx start)
          (eval-shared)
          (mark ctx end)
          (jump ctx Opcodes/GOTO stores)
          (mark ctx handler)
          (insn ctx Opcodes/POP)
          (push-int ctx 1)
          (var-insn ctx Opcodes/ISTORE flag)
          (jump ctx Opcodes/GOTO done)
          (mark ctx stores))
        (doseq [a assigns] (gen-size-checked-assign ctx a flag))
        (when rem-assign
          (let [skip (Label.)]
            (var-insn ctx Opcodes/ILOAD flag)
            (jump ctx Opcodes/IFNE skip)
            (gen-size-checked-assign ctx rem-assign flag)
            (mark ctx skip)))
        (mark ctx done)
        (gen-overflow ctx #(var-insn ctx Opcodes/ILOAD flag) on-size-error not-on-size-error))
      (do (eval-shared)
          (doseq [a assigns] (gen-assign ctx a))
          (when rem-assign (gen-assign ctx rem-assign))))))

;; ---------------------------------------------------------------- EXEC SQL

(def ^:private SQL "jobol/rt/Sql")

(defn- sql-call [ctx name desc]
  (.visitMethodInsn (mv ctx) Opcodes/INVOKESTATIC SQL name desc false))

(defn- node-ref [n] {:t :ref :name (:name n) :quals [] :node (:id n)})

(defn- varchar?
  "A group of two level-49 items, a binary length and the text: SQL's VARCHAR as a host variable."
  [ctx n]
  (let [[l t :as kids] (map (:nodes (:data ctx)) (:children n))]
    (and (= 2 (count kids)) (every? #(= 49 (:level %)) kids)
         (= :numeric (:kind l)) (not= :numeric (:kind t)))))

(defn- host-items
  "The host variables a reference stands for: a group is a host structure, one per elementary item,
  except a VARCHAR group; each as {:ref .. :kind :numeric|:alnum|:varchar (:len :text) (:ind ..)}."
  [ctx {:keys [ref ind]}]
  (let [n (data/resolve-data (:data ctx) ref)
        nodes (:nodes (:data ctx))]
    (letfn [(items [n ref]
              (cond
                (seq (:dims n)) (fail ctx (str "Host variable " (:name ref) " is in a table (OCCURS); that is not supported yet"))
                (and (seq (:children n)) (varchar? ctx n))
                (let [[l t] (map nodes (:children n))]
                  [{:ref ref :kind :varchar :len (node-ref l) :text (node-ref t)}])
                (seq (:children n)) (mapcat #(items (nodes %) (node-ref (nodes %))) (:children n))
                :else [{:ref ref :kind (if (= :numeric (:kind n)) :numeric :alnum)}]))]
      (let [xs (items n ref)]
        (when (and ind (< 1 (count xs)))
          (fail ctx (str "An indicator for the host structure " (:name ref) " is not supported yet")))
        (cond-> (vec xs) ind (assoc-in [0 :ind] ind))))))

(defn- emit-host-value
  "Pushes a host variable's value for JDBC: BigDecimal, String, or null when its indicator is negative."
  [ctx {:keys [ref kind len text ind]}]
  (let [value #(case kind
                 :numeric (emit-num ctx ref)
                 :alnum (emit-str ctx ref :raw)
                 :varchar (do (emit-str ctx text :raw) (emit-num ctx len)
                              (sql-call ctx "varchar" (str "(" STR BD ")" STR))))]
    (if ind
      (let [null (Label.) done (Label.)]
        (emit-num ctx ind)
        (bd-call ctx "signum" "()I")
        (jump ctx Opcodes/IFLT null)
        (value)
        (jump ctx Opcodes/GOTO done)
        (mark ctx null)
        (insn ctx Opcodes/ACONST_NULL)
        (mark ctx done))
      (value))))

(defn- move-from-stack
  "Stack: a BigDecimal (numeric) or String; MOVEs it to ref."
  [ctx ref kind]
  (let [tmp (new-local ctx :obj)]
    (var-insn ctx Opcodes/ASTORE tmp)
    (gen-move ctx {:t :local :idx tmp :kind kind} ref)))

(defn- store-host
  "Stack: Object[] row. Stores column i in a host variable (and its indicator); a NULL leaves the
  variable as it was and sets the indicator to -1."
  [ctx row i {:keys [ref kind len text ind]}]
  (let [null (Label.) done (Label.)]
    (var-insn ctx Opcodes/ALOAD row) (push-int ctx i) (insn ctx Opcodes/AALOAD)
    (jump ctx Opcodes/IFNULL null)
    (when ind (gen-move ctx {:t :num :v "0"} ind))
    (var-insn ctx Opcodes/ALOAD row) (push-int ctx i) (insn ctx Opcodes/AALOAD)
    (case kind
      :numeric (do (.visitTypeInsn (mv ctx) Opcodes/CHECKCAST "java/math/BigDecimal") (move-from-stack ctx ref :numeric))
      :alnum (do (.visitTypeInsn (mv ctx) Opcodes/CHECKCAST "java/lang/String") (move-from-stack ctx ref :alnum))
      :varchar (let [n (data/resolve-data (:data ctx) text)]
                 (.visitTypeInsn (mv ctx) Opcodes/CHECKCAST "java/lang/String")
                 (insn ctx Opcodes/DUP)
                 (move-from-stack ctx text :alnum)
                 (push-int ctx (:size n))
                 (sql-call ctx "varLength" (str "(" STR "I)" BD))
                 (move-from-stack ctx len :numeric)))
    (jump ctx Opcodes/GOTO done)
    (mark ctx null)
    (when ind (gen-move ctx {:t :num :v "-1"} ind))
    (mark ctx done)))

(defn- data-node
  "The node named name in this program's data, when there is exactly one."
  [ctx name]
  (let [hits ((:by-name (:data ctx)) name)]
    (when (= 1 (count hits)) ((:nodes (:data ctx)) (:id (first hits))))))

(defn- gen-sqlca
  "Copies the last statement's outcome into whichever SQLCA fields the program has."
  [ctx]
  (doseq [[field getter desc kind] [["SQLCODE" "code" "()I" :numeric]
                                    ["SQLSTATE" "state" (str "()" STR) :alnum]
                                    ["SQLERRML" "messageLength" "()I" :numeric]
                                    ["SQLERRMC" "message" (str "()" STR) :alnum]
                                    ["SQLERRD" "rows" "()I" :numeric]
                                    ["SQLWARN0" "warning" (str "()" STR) :alnum]]
          :let [n (data-node ctx field)]
          :when n
          :let [ref (cond-> (node-ref n)
                      (= "SQLERRD" field) (assoc :subs [{:t :num :v "3"}]))]
          :when (= (count (:dims n)) (count (:subs ref)))]
    (sql-call ctx getter desc)
    (when (= "()I" desc)
      (insn ctx Opcodes/I2L)
      (.visitMethodInsn (mv ctx) Opcodes/INVOKESTATIC "java/math/BigDecimal" "valueOf" (str "(J)" BD) false))
    (move-from-stack ctx ref kind)))

(defn- gen-whenever [ctx whenever]
  (doseq [[c test] [[:not-found "isNotFound"] [:error "isError"] [:warning "isWarning"]]
          :let [target (get whenever c)]
          :when target]
    (let [skip (Label.)]
      (sql-call ctx test "()Z")
      (jump ctx Opcodes/IFEQ skip)
      (gen-goto ctx target)
      (mark ctx skip))))

(defn- push-sql
  "Pushes the statement's text, with one ? per item each input host variable stands for, and the
  Object[] of their values."
  [ctx {:keys [sql in]}]
  (let [ins (map #(host-items ctx %) in)
        parts (str/split sql (re-pattern sql/marker) -1)]
    (ldc-long-string ctx (apply str (first parts)
                                (mapcat (fn [items part] [(str/join ", " (repeat (count items) "?")) part])
                                        ins (rest parts))))
    (push-array ctx "java/lang/Object" (apply concat ins) #(emit-host-value ctx %))))

(defn- out-items [ctx out] (vec (mapcat #(host-items ctx %) out)))

(defn- push-out-spec [ctx items]
  (ldc ctx (apply str (for [{:keys [kind ind]} items]
                        (cond-> (if (= :numeric kind) "n" "x") ind str/upper-case)))))

(defn- store-row
  "Stack: Object[] row or null (no row, or an error). Stores the row in the host variables."
  [ctx items]
  (let [row (new-local ctx :obj)
        done (Label.)]
    (var-insn ctx Opcodes/ASTORE row)
    (when (seq items)
      (var-insn ctx Opcodes/ALOAD row)
      (jump ctx Opcodes/IFNULL done)
      (doseq [[i h] (map-indexed vector items)] (store-host ctx row i h))
      (mark ctx done))))

(defn- cursor
  "The cursor a statement names, from the program's DECLARE CURSORs; its run-time key is unique to the program."
  [ctx nm]
  (if-let [c (get (:cursors ctx) nm)]
    (assoc c :key (str (:cls ctx) "/" nm))
    (fail ctx (str "Cursor " nm " is not declared"))))

(def ^:private fetch-orientations {:next 0 :prior 1 :first 2 :last 3 :current 4 :absolute 5 :relative 6})

(defn- gen-sql [ctx s]
  (case (:kind s)
    (:whenever :declare-section :declare-cursor) nil
    :unsupported (fail ctx (str (:what s) " is not supported yet"))
    (:commit :rollback) (sql-call ctx (name (:kind s)) "()V")
    :exec (let [out (out-items ctx (:out s))]
            (push-sql ctx s)
            (push-out-spec ctx out)
            (sql-call ctx "exec" (str "(" STR "[Ljava/lang/Object;" STR ")[Ljava/lang/Object;"))
            (store-row ctx out))
    :open (let [c (cursor ctx (:name s))]
            (ldc ctx (:key c))
            (push-sql ctx c)
            (push-bool ctx (:hold c))
            (push-bool ctx (:scroll c))
            (if-let [t (:table c)] (ldc ctx t) (insn ctx Opcodes/ACONST_NULL))
            (sql-call ctx "open" (str "(" STR STR "[Ljava/lang/Object;ZZ" STR ")V")))
    :positioned (do (ldc ctx (:key (cursor ctx (:cursor s))))
                    (push-sql ctx s)
                    (push-bool ctx (:delete s))
                    (sql-call ctx "positioned" (str "(" STR STR "[Ljava/lang/Object;Z)V")))
    :fetch (let [c (cursor ctx (:name s))
                 out (out-items ctx (:out s))]
             (ldc ctx (:key c))
             (push-int ctx (fetch-orientations (:orientation s)))
             (if-let [step (:step s)]
               (do (emit-num ctx step) (bd-call ctx "intValue" "()I"))
               (push-int ctx 0))
             (push-out-spec ctx out)
             (sql-call ctx "fetch" (str "(" STR "II" STR ")[Ljava/lang/Object;"))
             (store-row ctx out))
    :close (do (ldc ctx (:key (cursor ctx (:name s))))
               (sql-call ctx "close" (str "(" STR ")V"))))
  (when (#{:commit :rollback :exec :open :fetch :close :positioned} (:kind s))
    (gen-sqlca ctx)
    (gen-whenever ctx (:whenever s))))

(defn- sql-cursors
  "Every DECLARE CURSOR of the program, by name: in the DATA DIVISION or among the statements. A cursor
  that UPDATE or DELETE ... WHERE CURRENT OF names has the :table they change."
  [ctx sql-decls procedure]
  (let [stmts (filter #(and (map? %) (= :sql (:op %))) (tree-seq coll? seq procedure))
        tables (reduce (fn [m {:keys [cursor table]}]
                         (when (and (m cursor) (not= (m cursor) table))
                           (fail ctx (str "WHERE CURRENT OF " cursor " changes both " (m cursor) " and " table)))
                         (assoc m cursor table))
                       {}
                       (filter #(= :positioned (:kind %)) stmts))]
    (reduce (fn [m d]
              (when (contains? m (:name d)) (fail ctx (str "Cursor " (:name d) " is declared twice")))
              (assoc m (:name d) (assoc d :table (tables (:name d)))))
            {}
            (filter #(= :declare-cursor (:kind %)) (concat sql-decls stmts)))))

(defn- gen-stmt* [ctx s]
  (case (:op s)
    :display (gen-display ctx s)
    :display-at (gen-display-at ctx s)
    :accept-at (gen-accept-at ctx s)
    :accept (let [dev (:device s)
                  _ (when (and dev (not (get-in ctx [:data :special :mnemonics dev])) (not (#{"SYSIN" "CONSOLE"} dev)))
                      (fail ctx (str "ACCEPT FROM " dev ": not a mnemonic name of SPECIAL-NAMES")))
                  n (emit-loc ctx (:dst s))]
              (push-int ctx (:size n))
              (rt ctx "accept" (str "(I)" STR))
              (gen-store-accepted ctx n (field-kind n (:dst s))))
    :accept-date (let [n (emit-loc ctx (:dst s))]
                   (when (#{"DATE YYYYDDD" "DAY YYYYMMDD" "DAY-OF-WEEK YYYYMMDD" "DAY-OF-WEEK YYYYDDD" "TIME YYYYMMDD" "TIME YYYYDDD"} (:what s))
                     (fail ctx (str "ACCEPT FROM " (:what s) " is not a valid form")))
                   (ldc ctx (:what s))
                   (rt ctx "acceptFrom" (str "(" STR ")" STR))
                   (store-str ctx n (field-kind n (:dst s))))
    :move (doseq [d (:dsts s)] (gen-move ctx (:src s) d))
    :initialize (doseq [r (:refs s)]
                  (when (:refmod r) (fail ctx "INITIALIZE of a reference-modified item"))
                  (if-let [replacing (or (:replacing s)
                                         (when (data/initialize-skips? (:data ctx) (data/resolve-data (:data ctx) r))
                                           {:numeric zero-fig :numeric-edited zero-fig :alphanumeric space-fig
                                            :alphanumeric-edited space-fig :alphabetic space-fig}))]
                    (gen-initialize-replacing ctx r replacing)
                    (let [n (emit-loc ctx r)]
                      (ldc-long-string ctx (latin1 (data/initialize-template (:data ctx) (:id n))))
                      (rt ctx "copyIn" (str "([BII" STR ")V")))))
    :set-switch (doseq [{:keys [names on]} (:settings s), nm names]
                  (ldc ctx (or (get-in ctx [:data :special :mnemonics nm])
                               (fail ctx (str nm " is not a switch of SPECIAL-NAMES"))))
                  (push-bool ctx on)
                  (rt ctx "setSwitch" (str "(" STR "Z)V")))
    :set-true (doseq [r (:refs s)]
                (let [c (or (data/resolve-cond (:data ctx) r)
                            (fail ctx (str (:name r) " is not a condition name")))]
                  (gen-move ctx (:lo (first (:values c))) (assoc r :node (:parent c)))))
    :compute (gen-compute ctx s)
    :if (let [else-l (Label.) end (Label.)]
          (gen-jump ctx (:cond s) false else-l)
          (gen-stmts ctx (:then s))
          (jump ctx Opcodes/GOTO end)
          (mark ctx else-l)
          (gen-stmts ctx (:else s))
          (mark ctx end))
    :evaluate (gen-evaluate ctx s)
    :search (gen-search ctx s)
    :search-all (gen-search-all ctx s)
    :perform (gen-loop ctx (:loop s) #(gen-call % (:proc s) (:thru s)))
    :perform-inline (gen-loop ctx (:loop s) #(gen-stmts % (:body s)))
    :goto (gen-goto ctx (:proc s))
    :alter (doseq [{:keys [from to]} (:pairs s)]
             (push-int ctx (inc (:first (find-proc ctx to))))
             (.visitFieldInsn (mv ctx) Opcodes/PUTSTATIC (:cls ctx) (str "A$" (:first (find-proc ctx from))) "I"))
    :goto-depending (gen-goto-depending ctx s)
    :move-corr (doseq [d (:dsts s), [a b] (corresponding-pairs ctx (:src s) d false)] (gen-move ctx a b))
    :add-corr (gen-compute ctx (corresponding-assigns ctx s :add))
    :sub-corr (gen-compute ctx (corresponding-assigns ctx s :sub))
    :stop (gen-stop-run ctx)
    :goback (gen-return-to-driver ctx GOBACK)
    :call (gen-call-program ctx s)
    :string (gen-string ctx s)
    :unstring (gen-unstring ctx s)
    :inspect (gen-inspect ctx s)
    :cancel (gen-cancel ctx s)
    :open (gen-open ctx s)
    :read (gen-read ctx s)
    :write (gen-write ctx s)
    :close (gen-close ctx s)
    :rewrite (gen-rewrite ctx s)
    :delete (gen-delete ctx s)
    :start (gen-start ctx s)
    (:sort :merge) (gen-sort ctx s)
    :release (gen-release ctx s)
    :return (gen-return-record ctx s)
    :exit-perform (jump ctx Opcodes/GOTO (or (:loop-end ctx) (fail ctx "EXIT PERFORM outside an inline PERFORM")))
    :exit-paragraph (gen-return-to-driver ctx (fell-off (:para-last ctx)))
    :sentence (let [end (Label.)]
                (gen-stmts (assoc ctx :sentence-end end) (:body s))
                (mark ctx end))
    :next-sentence (jump ctx Opcodes/GOTO (or (:sentence-end ctx) (fail ctx "NEXT SENTENCE outside a sentence")))
    :sql (gen-sql ctx s)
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

;; An AST node is about 5 bytes of bytecode (up to ~7 for dense arithmetic); a method may have 64 KB.
;; Smaller methods also keep the stack map frames small: they list every local at every branch target.
(def ^:private chunk-weight 2000)

(defn- weight [x] (count (filter map? (tree-seq coll? seq x))))

(defn- chunk-sentences
  "Splits a paragraph's sentences into runs small enough for one method each; a sentence is never split."
  [sentences]
  (reduce (fn [chunks s]
            (let [w (weight s)
                  [cur cw] (peek chunks)]
              (if (and (seq cur) (> (+ cw w) chunk-weight))
                (conj chunks [[s] w])
                (conj (pop chunks) [(conj cur s) (+ cw w)]))))
          [[[] 0]]
          sentences))

(defn- section-procs [declarative s]
  (cons {:section (:section s) :stmts (:leading s) :declarative declarative}
        (for [p (:paras s)] {:name (:para p) :section (:section s) :stmts (:stmts p) :declarative declarative})))

(defn- flatten-procs
  "One entry per paragraph method, in source order: a section's leading sentences become an unnamed
  paragraph at its start, and a long paragraph is split into several methods that follow each other.
  :first and :last are the methods the paragraph starts and ends with. Declarative sections come
  last, so execution never falls into them."
  [{:keys [declaratives leading paras sections]}]
  (let [ps (concat (when (seq leading) [{:stmts leading}])
                   (for [p paras] {:name (:para p) :stmts (:stmts p)})
                   (mapcat #(section-procs false %) sections)
                   (mapcat #(section-procs true %) declaratives))]
    (first (reduce (fn [[out id] p]
                     (let [chunks (map first (chunk-sentences (:stmts p)))
                           last-id (+ id (dec (count chunks)))]
                       [(into out (map-indexed (fn [i stmts]
                                                 (cond-> (assoc p :id (+ id i) :stmts stmts :first id :last last-id)
                                                   (pos? i) (dissoc :name)))
                                               chunks))
                        (inc last-id)]))
                   [[] 0]
                   ps))))

(defn- section-table [procs]
  (into {} (for [ps (partition-by :section (filter :section procs))]
             [(:section (first ps)) {:first (:id (first ps)) :last (:id (last ps))}])))

(defn- init-locals
  "Methods are emitted body first and jump to this local initialisation, emitted once all locals are known."
  [ctx body first-local]
  (doseq [[i t] (map-indexed vector @(:locals ctx))]
    (if (= t :int)
      (do (insn ctx Opcodes/ICONST_0) (var-insn ctx Opcodes/ISTORE (+ first-local i)))
      (do (insn ctx Opcodes/ACONST_NULL) (var-insn ctx Opcodes/ASTORE (+ first-local i)))))
  (jump ctx Opcodes/GOTO body))

(defn- gen-paragraph [^ClassWriter cw ctx p]
  (let [m (.visitMethod cw (bit-or Opcodes/ACC_PRIVATE Opcodes/ACC_STATIC) (str "P$" (:id p)) "()I" nil nil)
        ctx (assoc ctx :mv m :locals (atom []) :section (:section p) :para-first (:first p) :para-last (:last p))
        init (Label.) body (Label.)]
    (.visitCode m)
    (jump ctx Opcodes/GOTO init)
    (mark ctx body)
    (gen-stmts ctx (:stmts p))
    (gen-return-to-driver ctx (fell-off (:id p)))
    (mark ctx init)
    (init-locals ctx body first-free-local)
    (.visitMaxs m 0 0)
    (.visitEnd m)))

(defn- gen-driver
  "run$(start, end): runs paragraph methods from start; returns 0 when the one numbered end falls off its
  end (a PERFORM's range is done), GOBACK when the program ends."
  [^ClassWriter cw cls procs]
  (let [m (.visitMethod cw (bit-or Opcodes/ACC_PUBLIC Opcodes/ACC_STATIC) "run$" "(II)I" nil nil)
        ctx {:mv m :cls cls}
        [P R] [2 3]
        main-last (or (:id (last (remove :declarative procs))) -1)
        top (Label.) got (Label.) fell (Label.) bad (Label.) done (Label.) program-end (Label.)
        cases (vec (repeatedly (count procs) #(Label.)))]
    (.visitCode m)
    (var-insn ctx Opcodes/ILOAD 0)
    (var-insn ctx Opcodes/ISTORE P)
    (mark ctx top)
    (var-insn ctx Opcodes/ILOAD P)
    (.visitTableSwitchInsn m 0 (dec (count procs)) bad (into-array Label cases))
    (doseq [[i l] (map-indexed vector cases)]
      (mark ctx l)
      (.visitMethodInsn m Opcodes/INVOKESTATIC cls (str "P$" i) "()I" false)
      (jump ctx Opcodes/GOTO got))
    (mark ctx got)
    (var-insn ctx Opcodes/ISTORE R)
    (var-insn ctx Opcodes/ILOAD R)
    (jump ctx Opcodes/IFLT fell)
    (var-insn ctx Opcodes/ILOAD R)
    (var-insn ctx Opcodes/ISTORE P)
    (jump ctx Opcodes/GOTO top)
    (mark ctx fell)
    (var-insn ctx Opcodes/ILOAD R)
    (push-int ctx GOBACK)
    (jump ctx Opcodes/IF_ICMPEQ program-end)
    ;; fell off paragraph P = -2 - R
    (push-int ctx -2)
    (var-insn ctx Opcodes/ILOAD R)
    (insn ctx Opcodes/ISUB)
    (var-insn ctx Opcodes/ISTORE P)
    (var-insn ctx Opcodes/ILOAD P)
    (var-insn ctx Opcodes/ILOAD 1)
    (jump ctx Opcodes/IF_ICMPEQ done)
    (doseq [last-id (distinct [main-last (dec (count procs))])]
      (var-insn ctx Opcodes/ILOAD P)
      (push-int ctx last-id)
      (jump ctx Opcodes/IF_ICMPEQ program-end))
    (.visitIincInsn m P 1)
    (jump ctx Opcodes/GOTO top)
    (mark ctx done)
    (push-int ctx 0)
    (insn ctx Opcodes/IRETURN)
    (mark ctx program-end)
    (push-int ctx GOBACK)
    (insn ctx Opcodes/IRETURN)
    (mark ctx bad)
    (.visitTypeInsn m Opcodes/NEW "java/lang/IllegalStateException")
    (insn ctx Opcodes/DUP)
    (ldc ctx "jobol: no such paragraph")
    (.visitMethodInsn m Opcodes/INVOKESPECIAL "java/lang/IllegalStateException" "<init>" (str "(" STR ")V") false)
    (insn ctx Opcodes/ATHROW)
    (.visitMaxs m 0 0)
    (.visitEnd m)))

(defn- global-declaratives
  "A containing program's USE GLOBAL sections: {:cls .. :by-file {file {:first :last}} :by-mode {mode ..}}."
  [anc]
  (let [secs (section-table (flatten-procs (:procedure anc)))
        decls (filter (comp :global :use) (:declaratives (:procedure anc)))]
    {:cls (class-name (:program-id anc))
     :by-file (into {} (for [s decls, f (:files (:use s))] [f (secs (:section s))]))
     :by-mode (into {} (for [s decls :let [mode (:mode (:use s))] :when mode] [mode (secs (:section s))]))}))

(defn- length-of-registers
  "IBM's LENGTH OF x, which parses as an item LENGTH qualified by x, is FUNCTION LENGTH(x) when the
  program has no item named LENGTH."
  [d procedure]
  (if (seq ((:by-name d) "LENGTH"))
    procedure
    (walk/postwalk (fn [x]
                     (if (and (map? x) (= :ref (:t x)) (= "LENGTH" (:name x)) (seq (:quals x)))
                       {:t :fn :name "LENGTH" :args [(assoc x :name (first (:quals x)) :quals (vec (rest (:quals x))))]}
                       x))
                   procedure)))

(defn- gen-procedures
  "body() runs the procedure division: run$(0, none) when it has paragraphs to run."
  [^ClassWriter cw cls d files sorts procedure ancestors sql-decls]
  (let [procs (flatten-procs procedure)
        decls (:declaratives procedure)
        ctx {:cls cls :data d :files files :sorts sorts :procs procs :sections (section-table procs)
             :declaratives {:by-file (into {} (for [s decls, f (:files (:use s))] [f (:section s)]))
                            :by-mode (into {} (for [s decls :let [mode (:mode (:use s))] :when mode]
                                                [mode (:section s)]))
                            :global (mapv global-declaratives ancestors)}}
        alterable (into (sorted-set)
                        (for [s (tree-seq coll? seq procedure) :when (and (map? s) (= :alter (:op s))), {:keys [from]} (:pairs s)]
                          (:first (find-proc ctx from))))
        ctx (assoc ctx :alterable alterable :cursors (sql-cursors ctx sql-decls procedure))
        m (.visitMethod cw (bit-or Opcodes/ACC_PRIVATE Opcodes/ACC_STATIC) "body" "()V" nil nil)
        r (.visitMethod cw (bit-or Opcodes/ACC_PRIVATE Opcodes/ACC_STATIC) "resetAlter" "()V" nil nil)]
    (.visitCode r)
    (doseq [id alterable]
      (.visitEnd (.visitField cw (bit-or Opcodes/ACC_PRIVATE Opcodes/ACC_STATIC) (str "A$" id) "I" nil nil))
      (.visitInsn r Opcodes/ICONST_0)
      (.visitFieldInsn r Opcodes/PUTSTATIC cls (str "A$" id) "I"))
    (.visitInsn r Opcodes/RETURN)
    (.visitMaxs r 0 0)
    (.visitEnd r)
    (doseq [p procs] (gen-paragraph cw ctx p))
    (when (seq procs) (gen-driver cw cls procs))
    (.visitCode m)
    (when (and (seq procs) (not (:declarative (first procs))))
      (push-int {:mv m} 0)
      (push-int {:mv m} -1)
      (.visitMethodInsn m Opcodes/INVOKESTATIC cls "run$" "(II)I" false)
      (.visitInsn m Opcodes/POP))
    (.visitInsn m Opcodes/RETURN)
    (.visitMaxs m 0 0)
    (.visitEnd m)))

(defn- semantic-error [msg] (throw (ex-info msg {:type :semantic-error})))

(defn- key-spec
  "[offset-in-record length duplicates?] for a key item, which must lie inside the record area."
  [d area {:keys [ref duplicates]} file]
  (let [n (data/resolve-data d ref)
        rel (- (:offset n) (:offset area))]
    (when (or (neg? rel) (> (+ rel (:size n)) (:size area)))
      (semantic-error (str "Key " (:name ref) " of " file " is not part of its record")))
    {:id (:id n) :spec [rel (:size n) (if duplicates 1 0)]}))

(defn- sort-table [ast d]
  (into {}
        (map-indexed
         (fn [i nm]
           (let [area (or (get-in d [:fd-areas nm]) (semantic-error (str "SD " nm " has no record")))]
             [nm {:field (str "S$" i) :name nm :area area}])))
        (sort (:sds ast))))

(defn- file-table [ast d]
  (let [selects (remove #((:sds ast #{}) (:name %)) (:files ast))]
    (doseq [fd (:fds ast) :when (not-any? #(= fd (:name %)) (:files ast))]
      (semantic-error (str (if ((:sds ast #{}) fd) "SD " "FD ") fd " has no SELECT")))
    (into {}
          (map-indexed
           (fn [i sel]
             (let [nm (:name sel)
                   area (or (get-in d [:fd-areas nm])
                            (semantic-error (str "SELECT " nm " has no FD with a record")))
                   _ (when (and (= :indexed (:org sel)) (nil? (:record-key sel)))
                       (semantic-error (str "INDEXED file " nm " needs a RECORD KEY")))
                   _ (when (and (= :relative (:org sel)) (not= :sequential (:access sel)) (nil? (:relative-key sel)))
                       (semantic-error (str "RELATIVE file " nm " with " (name (:access sel)) " access needs a RELATIVE KEY")))
                   keys (when (= :indexed (:org sel))
                          (map #(key-spec d area % nm)
                               (cons {:ref (:record-key sel)} (:alternate-keys sel))))]
               [nm {:field (str "F$" i) :name nm :sel sel :area area :status (:status sel)
                    :varying (get-in ast [:varying nm])
                    :shared-key (cond ((:external-fds ast #{}) nm) (str "FD " nm)
                                      ((:global-fds ast #{}) nm) (str "GLOBAL " (:program-id ast) " " nm)
                                      :else (get-in ast [:imported-files nm]))
                    :linage (get-in ast [:linage nm])
                    :key-ids (mapv :id keys) :key-specs (vec (mapcat :spec keys))}])))
          selects)))

(defn- fields-descriptor
  "The FIELDS constant read by jobol.rt.Program: one tab-separated line per data item in tree order:
  depth, name, offset, size, kind (g/n/x/e), scale, signed, occurs, edit mask, numeric length spec,
  and the line number (0-based) of the OCCURS DEPENDING ON item, or -1."
  [{:keys [nodes] :as d}]
  (let [order (vec (mapcat (fn walk [[id depth]] (cons [id depth] (mapcat #(walk [% (inc depth)]) (:children (nodes id)))))
                           (map vector (:children (nodes 0)) (repeat 0))))
        line-of (zipmap (map first order) (range))]
    (str/join "\n"
              (for [[id depth] order
                    :let [n (nodes id)
                          dep (some->> (:depending n) (data/resolve-data d) :id line-of)]]
                (str/join "\t" [depth (or (:name n) "") (:offset n) (:size n)
                                ({:group "g" :numeric "n" :alnum "x" :edited "e"} (:kind n))
                                (or (:scale n) 0) (if (:signed n) 1 0) (or (:occurs n) 0) (or (:rmask n) (:mask n) "")
                                (data/num-len n) (or dep -1)])))))

(defn class-name [program-id]
  (let [s (str/replace program-id #"[^A-Za-z0-9_$]" "_")]
    (if (re-matches #"[0-9].*" s) (str "_" s) s)))

(defn- special-setup
  "Applies SPECIAL-NAMES to a program's AST: PICTUREs in the canonical form (. as decimal point, $ as
  currency), SYMBOLIC CHARACTERS as figurative constants, and what codegen needs under :special."
  [ast]
  (let [{:keys [decimal-comma currency currency-symbol classes alphabets symbolics mnemonics switches]}
        (:special-names ast)
        sym (some-> (or currency-symbol currency) str/upper-case)
        pic-fix (fn [pic] (cond-> pic
                            (and sym (not= sym "$")) (str/replace sym "$")
                            decimal-comma (str/escape {\. \, \, \.})))
        weights-of (fn [nm]
                     (if-let [a (get alphabets nm)]
                       (data/alphabet-weights a)
                       (semantic-error (str "Undefined ALPHABET " nm))))
        syms (into {} (for [[k n] symbolics] [k (char (dec n))]))
        symbolic (fn [x]
                   (if (and (map? x) (= :ref (:t x)) (contains? syms (:name x))
                            (empty? (:quals x)) (empty? (:subs x)) (not (:refmod x)))
                     {:t :fig :v :symbolic :char (syms (:name x))}
                     x))]
    (-> ast
        (update :data (fn [es] (mapv #(if (:pic %) (update % :pic pic-fix) %) es)))
        (update :procedure #(if (seq syms) (walk/postwalk symbolic %) %))
        (assoc :special {:edit-header (when (or decimal-comma currency)
                                        (str "\u0001" (if decimal-comma "," ".") (or currency "$") "\u0002"))
                         :comma decimal-comma
                         :collate (some-> (:program-collating ast) weights-of)
                         :weights-of weights-of
                         :classes (into {} (for [[k items] classes] [k (data/class-chars items)]))
                         :mnemonics mnemonics
                         :switches switches}))))

(declare generate*)

(defn generate
  "Compiles a jobol AST to JVM bytecode. Returns {:class-name .. :bytes ..}."
  [ast opts]
  (let [ast (special-setup ast)]
    (binding [data/*high-low* (data/high-low (get-in ast [:special :collate]))
              *compiled-at* (current-date-string)
              *options* (or (:options opts) (options/defaults))]
      (generate* ast opts))))

(defn- program-data [ast]
  (let [area-of (into {} (for [g (:same-record ast) f g] [f (first g)]))
        entries (map #(if-let [a (and (= 1 (:level %)) (area-of (:fd %)))] (assoc % :same-area a) %) (:data ast))]
    (assoc (data/analyze (if (some #(= "RETURN-CODE" (:name %)) entries)
                           entries
                           (concat entries [{:level 1 :name "RETURN-CODE" :pic "S9(4)"}]))
                         {:edit-header (get-in ast [:special :edit-header])})
           :special (:special ast))))

(defn- entry-trees
  "Data entries grouped by 01/77 item: [[01-entry & its subordinates] ..]."
  [entries]
  (reduce (fn [acc e]
            (if (or (empty? acc) (#{1 77} (:level e)))
              (conj acc [e])
              (update acc (dec (count acc)) conj e)))
          [] entries))

(defn- import-globals
  "Adds the GLOBAL data items and files of the containing programs (nearest first) that this program
  does not declare itself. Imported 01s keep :global-from, the program whose storage they are."
  [ast ancestors]
  (reduce
   (fn [ast anc]
     (let [pid (:program-id anc)
           taken (set (concat (keep (comp :name first) (entry-trees (:data ast))) (map :name (:files ast))))
           trees (entry-trees (:data anc))
           gfiles (for [f (:files anc) :when (and ((:global-fds anc #{}) (:name f)) (not (taken (:name f))))] f)
           gnames (set (map :name gfiles))
           tree-of (fn [nm] (first (filter (fn [t] (some #(= nm (:name %)) t)) trees)))
           pick (for [t trees
                      :let [root (first t)]
                      :when (and (:name root) (not (taken (:name root)))
                                 (or (:global root) (gnames (:fd root))))]
                  t)
           ;; a GLOBAL file's FILE STATUS item comes along, as the I/O statements set it
           status-trees (for [f gfiles :let [t (some-> (:status f) :name tree-of)]
                              :when (and t (not (taken (:name (first t)))))]
                          t)
           imported (distinct (concat pick status-trees))
           strip #(dissoc % :linkage :external :ext-key :global)]
       (-> ast
           (update :data #(vec (concat % (mapcat (fn [t] (cons (assoc (strip (first t)) :global-from pid)
                                                                (map strip (rest t))))
                                                  imported))))
           (update :files #(vec (concat % gfiles)))
           (update :fds #(vec (concat % (map :name gfiles))))
           (update :varying merge (select-keys (:varying anc) gnames))
           (update :imported-files merge (into {} (for [nm gnames] [nm (str "GLOBAL " pid " " nm)]))))))
   ast ancestors))

(defn- link-globals
  "Points each imported 01 at its owner's storage: {:cls :offset} in the owner's WS, or :ptr, the
  owner's pointer pair, when the owner's item is LINKAGE or EXTERNAL."
  [d ancestors]
  (let [owners (into {} (for [a ancestors] [(:program-id a) (delay (program-data a))]))]
    (update d :nodes
            (fn [nodes]
              (mapv (fn [n]
                      (if-let [pid (and (= 0 (:parent n)) (:global-from n))]
                        (let [on (first (filter #(and (= 0 (:parent %)) (= (:name n) (:name %)) (= (:fd n) (:fd %)))
                                                (:nodes @(owners pid))))]
                          (assoc n :global-link {:cls (class-name pid) :offset (:offset on)
                                            :ptr (when (or (:linkage on) (:external on)) (:id on))}))
                        n))
                    nodes)))))

(defn- generate* [ast {:keys [source-file ancestors]}]
  (let [ancestors (map special-setup ancestors)
        ast (import-globals ast ancestors)
        d (link-globals (program-data ast) ancestors)
        cls (class-name (:program-id ast))
        linkage (filter #(or (:linkage %) (and (:external %) (= 0 (:parent %)))) (rest (:nodes d)))
        using (vec (for [nm (:using (:procedure ast))
                         :let [n (data/resolve-data d {:t :ref :name nm :quals []})]]
                     (if (and (:linkage n) (= 0 (:parent n)))
                       (:id n)
                       (semantic-error (str "PROCEDURE DIVISION USING " nm ": not a 01/77 item of the LINKAGE SECTION")))))
        rc (data/resolve-data d return-code-ref)
        files (file-table ast d)
        sorts (sort-table ast d)
        cw (proxy [ClassWriter] [(int ClassWriter/COMPUTE_FRAMES)]
             (getCommonSuperClass [_ _] "java/lang/Object"))]
    (.visit cw Opcodes/V17 (bit-or Opcodes/ACC_PUBLIC Opcodes/ACC_FINAL Opcodes/ACC_SUPER) cls nil "java/lang/Object" nil)
    (when source-file (.visitSource cw source-file nil))
    (.visitEnd (.visitField cw (bit-or Opcodes/ACC_PUBLIC Opcodes/ACC_STATIC) "WS" "[B" nil nil))
    (.visitEnd (.visitField cw (bit-or Opcodes/ACC_PUBLIC Opcodes/ACC_STATIC Opcodes/ACC_FINAL) "FIELDS" STR nil nil))
    (doseq [f (vals files)]
      (.visitEnd (.visitField cw (bit-or Opcodes/ACC_PRIVATE Opcodes/ACC_STATIC) (:field f) (str "L" FILE ";") nil nil)))
    (doseq [sf (vals sorts)]
      (.visitEnd (.visitField cw (bit-or Opcodes/ACC_PRIVATE Opcodes/ACC_STATIC) (:field sf) (str "L" SORT ";") nil nil)))
    (doseq [n linkage]
      (.visitEnd (.visitField cw (bit-or Opcodes/ACC_PUBLIC Opcodes/ACC_STATIC) (str "L$" (:id n)) "[B" nil nil))
      (.visitEnd (.visitField cw (bit-or Opcodes/ACC_PUBLIC Opcodes/ACC_STATIC) (str "LO$" (:id n)) "I" nil nil)))

    (let [m (.visitMethod cw Opcodes/ACC_STATIC "<clinit>" "()V" nil nil)
          ctx {:mv m :cls cls}]
      (.visitCode m)
      (ldc-long-string ctx (fields-descriptor d))
      (.visitFieldInsn m Opcodes/PUTSTATIC cls "FIELDS" STR)
      (doseq [f (vals files)]
        (.visitTypeInsn m Opcodes/NEW FILE)
        (insn ctx Opcodes/DUP)
        (ldc ctx (:name f))
        (push-int ctx ({:line 0 :record 1 :relative 2 :indexed 3} (:org (:sel f))))
        (push-int ctx ({:sequential 0 :random 1 :dynamic 2} (:access (:sel f))))
        (push-bool ctx (:optional (:sel f)))
        (push-int ctx (:size (:area f)))
        (push-int-array ctx (:key-specs f))
        (.visitMethodInsn m Opcodes/INVOKESPECIAL FILE "<init>" (str "(" STR "IIZI[I)V") false)
        (when-let [v (:varying f)]
          (insn ctx Opcodes/DUP)
          (push-int ctx (:min v 0))
          (.visitMethodInsn m Opcodes/INVOKEVIRTUAL FILE "varying" "(I)V" false))
        (when-let [rk (and (= :relative (:org (:sel f))) (:relative-key (:sel f)))]
          (let [digits (- (:digits (data/resolve-data d rk) 18) (:scale (data/resolve-data d rk) 0))]
            (when (<= digits 9)
              (insn ctx Opcodes/DUP)
              (push-int ctx (dec (long (Math/pow 10 digits))))
              (.visitMethodInsn m Opcodes/INVOKEVIRTUAL FILE "relativeKeyMax" "(I)V" false))))
        (when-let [k (:shared-key f)]
          (ldc ctx k)
          (.visitMethodInsn m Opcodes/INVOKESTATIC FILE "shared" (str "(L" FILE ";" STR ")L" FILE ";") false))
        (.visitFieldInsn m Opcodes/PUTSTATIC cls (:field f) (str "L" FILE ";")))
      (doseq [sf (vals sorts)]
        (.visitTypeInsn m Opcodes/NEW SORT)
        (insn ctx Opcodes/DUP)
        (ldc ctx (:name sf))
        (push-int ctx (:size (:area sf)))
        (.visitMethodInsn m Opcodes/INVOKESPECIAL SORT "<init>" (str "(" STR "I)V") false)
        (.visitFieldInsn m Opcodes/PUTSTATIC cls (:field sf) (str "L" SORT ";")))
      (.visitMethodInsn m Opcodes/INVOKESTATIC cls "reset" "()V" false)
      (insn ctx Opcodes/RETURN)
      (.visitMaxs m 0 0)
      (.visitEnd m))

    (let [m (.visitMethod cw (bit-or Opcodes/ACC_PRIVATE Opcodes/ACC_STATIC) "closeFiles" "()V" nil nil)
          ctx {:mv m :cls cls :files files}]
      (.visitCode m)
      (doseq [f (vals files) :when (not (:shared-key f))]
        (push-file ctx f)
        (.visitMethodInsn m Opcodes/INVOKEVIRTUAL FILE "closeQuietly" "()V" false))
      (insn ctx Opcodes/RETURN)
      (.visitMaxs m 0 0)
      (.visitEnd m))

    (let [m (.visitMethod cw (bit-or Opcodes/ACC_PRIVATE Opcodes/ACC_STATIC) "unlink" "()V" nil nil)
          ctx {:mv m :cls cls}]
      (.visitCode m)
      (doseq [n linkage]
        (if (:external n)
          (do (ldc ctx (or (:ext-key n) (:name n)))
              (push-int ctx (if (:ext-key n) (:size (get-in d [:fd-areas (:fd n)])) (:size n)))
              (rt ctx "external" (str "(" STR "I)[B")))
          (push-mem ctx))
        (.visitFieldInsn m Opcodes/PUTSTATIC cls (str "L$" (:id n)) "[B")
        (push-int ctx (if (:external n) 0 (:offset n)))
        (.visitFieldInsn m Opcodes/PUTSTATIC cls (str "LO$" (:id n)) "I"))
      (insn ctx Opcodes/RETURN)
      (.visitMaxs m 0 0)
      (.visitEnd m))

    (let [m (.visitMethod cw (bit-or Opcodes/ACC_PUBLIC Opcodes/ACC_STATIC) "reset" "()V" nil nil)
          ctx {:mv m :cls cls}]
      (.visitCode m)
      (.visitMethodInsn m Opcodes/INVOKESTATIC cls "closeFiles" "()V" false)
      (ldc-long-string ctx (latin1 (data/initial-image d)))
      (rt ctx "image" (str "(" STR ")[B"))
      (.visitFieldInsn m Opcodes/PUTSTATIC cls "WS" "[B")
      (.visitMethodInsn m Opcodes/INVOKESTATIC cls "unlink" "()V" false)
      (.visitMethodInsn m Opcodes/INVOKESTATIC cls "resetAlter" "()V" false)
      (insn ctx Opcodes/RETURN)
      (.visitMaxs m 0 0)
      (.visitEnd m))

    (gen-procedures cw cls d files sorts (length-of-registers d (:procedure ast)) ancestors (:sql-decls ast))

    ;; run(): this program starts the run unit, so it is where STOP RUN ends up.
    (let [m (.visitMethod cw (bit-or Opcodes/ACC_PUBLIC Opcodes/ACC_STATIC) "run" "()V" nil nil)
          ctx {:mv m :cls cls}
          start (Label.) end (Label.) handler (Label.) failed (Label.) done (Label.)]
      (.visitCode m)
      (.visitTryCatchBlock m start end handler "jobol/rt/StopRun")
      (.visitTryCatchBlock m start end failed nil)
      (mark ctx start)
      (.visitMethodInsn m Opcodes/INVOKESTATIC cls "body" "()V" false)
      (mark ctx end)
      (jump ctx Opcodes/GOTO done)
      (mark ctx handler)
      (insn ctx Opcodes/POP)
      (mark ctx done)
      (.visitMethodInsn m Opcodes/INVOKESTATIC cls "closeFiles" "()V" false)
      (.visitMethodInsn m Opcodes/INVOKESTATIC FILE "closeShared" "()V" false)
      (sql-call ctx "endRun" "()V")
      (insn ctx Opcodes/RETURN)
      ;; a run that fails rolls back the database work jobol's own connection did
      (mark ctx failed)
      (sql-call ctx "abortRun" "()V")
      (insn ctx Opcodes/ATHROW)
      (.visitMaxs m 0 0)
      (.visitEnd m))

    ;; call(byte[][], int[]): entry point for CALL. Files stay open between calls, as in COBOL;
    ;; a STOP RUN passing through closes them.
    (let [m (.visitMethod cw (bit-or Opcodes/ACC_PUBLIC Opcodes/ACC_STATIC) "call" "([[B[I)I" nil nil)
          ctx {:mv m :cls cls}
          start (Label.) end (Label.) on-stop (Label.) on-error (Label.)]
      (.visitCode m)
      (.visitTryCatchBlock m start end on-stop "jobol/rt/StopRun")
      (.visitTryCatchBlock m start end on-error nil)
      ;; IS INITIAL: every CALL finds the program in its initial state
      (when (:initial ast)
        (.visitMethodInsn m Opcodes/INVOKESTATIC cls "reset" "()V" false))
      (push-mem ctx) (push-int ctx (:offset rc)) (push-int ctx (data/num-len rc)) (push-zero ctx)
      (push-int ctx (or (:scale rc) 0)) (push-bool ctx (:signed rc)) (push-bool ctx false)
      (rt ctx "setNum" (str "([BII" BD "IZZ)V"))
      (doseq [[i id] (map-indexed vector using)]
        (let [skip (Label.)]
          (var-insn ctx Opcodes/ALOAD 0) (insn ctx Opcodes/ARRAYLENGTH) (push-int ctx i)
          (jump ctx Opcodes/IF_ICMPLE skip)
          (var-insn ctx Opcodes/ALOAD 0) (push-int ctx i) (insn ctx Opcodes/AALOAD)
          (.visitFieldInsn m Opcodes/PUTSTATIC cls (str "L$" id) "[B")
          (var-insn ctx Opcodes/ALOAD 1) (push-int ctx i) (insn ctx Opcodes/IALOAD)
          (.visitFieldInsn m Opcodes/PUTSTATIC cls (str "LO$" id) "I")
          (mark ctx skip)))
      (mark ctx start)
      (.visitMethodInsn m Opcodes/INVOKESTATIC cls "body" "()V" false)
      (mark ctx end)
      (.visitMethodInsn m Opcodes/INVOKESTATIC cls "unlink" "()V" false)
      (push-mem ctx) (push-int ctx (:offset rc)) (push-int ctx (data/num-len rc))
      (push-int ctx (or (:scale rc) 0)) (push-bool ctx (:signed rc))
      (rt ctx "getNum" (str "([BIIIZ)" BD))
      (.visitMethodInsn m Opcodes/INVOKEVIRTUAL "java/math/BigDecimal" "intValue" "()I" false)
      (insn ctx Opcodes/IRETURN)
      (mark ctx on-stop)
      (var-insn ctx Opcodes/ASTORE 2)
      (.visitMethodInsn m Opcodes/INVOKESTATIC cls "closeFiles" "()V" false)
      (.visitMethodInsn m Opcodes/INVOKESTATIC cls "unlink" "()V" false)
      (var-insn ctx Opcodes/ALOAD 2)
      (insn ctx Opcodes/ATHROW)
      (mark ctx on-error)
      (var-insn ctx Opcodes/ASTORE 2)
      (.visitMethodInsn m Opcodes/INVOKESTATIC cls "unlink" "()V" false)
      (var-insn ctx Opcodes/ALOAD 2)
      (insn ctx Opcodes/ATHROW)
      (.visitMaxs m 0 0)
      (.visitEnd m))

    (let [m (.visitMethod cw (bit-or Opcodes/ACC_PUBLIC Opcodes/ACC_STATIC) "main" "([Ljava/lang/String;)V" nil nil)]
      (.visitCode m)
      (.visitMethodInsn m Opcodes/INVOKESTATIC cls "run" "()V" false)
      ;; like a DOS program's ERRORLEVEL: a non-zero RETURN-CODE becomes the exit status
      (let [ctx {:mv m :cls cls} done (Label.)]
        (push-mem ctx) (push-int ctx (:offset rc)) (push-int ctx (data/num-len rc))
        (push-int ctx (or (:scale rc) 0)) (push-bool ctx (:signed rc))
        (rt ctx "getNum" (str "([BIIIZ)" BD))
        (.visitMethodInsn m Opcodes/INVOKEVIRTUAL "java/math/BigDecimal" "intValue" "()I" false)
        (insn ctx Opcodes/DUP)
        (jump ctx Opcodes/IFEQ done)
        (.visitMethodInsn m Opcodes/INVOKESTATIC "java/lang/System" "exit" "(I)V" false)
        (insn ctx Opcodes/ICONST_0)
        (mark ctx done)
        (insn ctx Opcodes/POP))
      (.visitInsn m Opcodes/RETURN)
      (.visitMaxs m 0 0)
      (.visitEnd m))

    (.visitEnd cw)
    {:class-name cls :bytes (.toByteArray cw)}))
