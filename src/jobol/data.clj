(ns jobol.data
  (:require [clojure.string :as str])
  (:import [jobol.rt Rt]))

(defn- fail [msg data] (throw (ex-info msg (assoc data :type :semantic-error))))

(defn expand-pic [pic]
  (str/replace pic #"(.)\((\d+)\)" (fn [[_ c n]] (apply str (repeat (parse-long n) c)))))

(defn classify-pic [pic]
  (let [p (expand-pic pic)
        digits (count (filter #{\9} p))
        signed (str/starts-with? p "S")]
    (cond
      (and (re-matches #"S?9*(V9*)?" p) (pos? digits))
      (let [[int-part frac] (str/split (str/replace p "S" "") #"V" 2)]
        {:kind :numeric :signed signed :scale (count frac) :size (+ (count int-part) (count frac))})

      ;; P is a digit position that is not stored: 99PPP holds thousands, PPP99 or VPPP99 hundred-thousandths.
      (re-matches #"S?V?P+9*" p)
      {:kind :numeric :signed signed :scale (+ (count (filter #{\P} p)) digits) :size digits}

      (re-matches #"S?9+P+V?" p)
      {:kind :numeric :signed signed :scale (- (count (filter #{\P} p))) :size digits}

      (re-matches #"[XA9]+" p)
      {:kind :alnum :size (count p)}

      (re-matches #"[XA9B0/]*[XA][XA9B0/]*" p)
      {:kind :alnum :alnum-mask p :size (count p)}

      (re-matches #"(?:[9ZPV.,$+\-*B0/]|CR|DB)+" p)
      {:kind :edited :mask p :size (count (str/replace p #"[VSP]" ""))}

      :else (fail (str "Unsupported PICTURE " pic) {:pic pic}))))

(def ^:private usage-format
  {"DISPLAY" 0
   "COMP-3" 1 "COMPUTATIONAL-3" 1 "PACKED-DECIMAL" 1
   "COMP" 2 "COMPUTATIONAL" 2 "COMP-4" 2 "COMPUTATIONAL-4" 2 "BINARY" 2
   "COMP-5" 3 "COMPUTATIONAL-5" 3})

(defn- binary-bytes [digits] (cond (<= digits 4) 2 (<= digits 9) 4 :else 8))

(defn- sign-format
  "The DISPLAY format of a signed item with a SIGN clause (see Rt.byteLen)."
  [{:keys [leading separate]}]
  (cond (and leading separate) 5 leading 4 separate 6 :else 0))

(defn- apply-usage
  "Numeric items get :digits, :format (0 display, 1 packed, 2 binary, 3 native binary, 4-6 display
  with a SIGN clause) and their real byte :size."
  [n info]
  (let [usage (:usage n "DISPLAY")
        fmt (usage-format usage)
        fmt (if (and (= 0 fmt) (:sign n) (:signed info)) (sign-format (:sign n)) fmt)]
    (cond
      (nil? fmt) (fail (str "USAGE " usage " (floating point) is not supported, item " (:name n)) {:name (:name n)})
      (not= :numeric (:kind info)) (if (zero? fmt)
                                     info
                                     (fail (str "USAGE " usage " needs a numeric PICTURE, item " (:name n)) {:name (:name n)}))
      :else (let [d (:size info)]
              (when (and (pos? fmt) (> d 18))
                (fail (str "USAGE " usage " supports at most 18 digits, item " (:name n)) {:name (:name n)}))
              (when (and (:blank-when-zero n) (pos? fmt))
                (fail (str "BLANK WHEN ZERO needs USAGE DISPLAY, item " (:name n)) {:name (:name n)}))
              (assoc info :digits d :format fmt
                     :size (case (int fmt) (0 4) d (5 6) (inc d) 1 (inc (quot d 2)) (binary-bytes d)))))))

(defn num-len
  "The length argument the runtime's numeric routines take: (format << 24) | digits. The runtime's
  string routines take it too, as a byte length (Rt.byteLen)."
  [n]
  (if (= :numeric (:kind n))
    (bit-or (bit-shift-left (:format n 0) 24) (:digits n (:size n)))
    (:size n)))

(defn- link
  "Turns the flat level-numbered entry list into a vector of nodes with :parent/:children; node 0 is the root.
  Level 66 entries are set aside with the record they follow, in :renames of node 0."
  [entries]
  (let [nodes (reduce
               (fn [{:keys [nodes stack]} e]
                 (case (long (:level e))
                   88 {:nodes (update-in nodes [(peek stack) :conds] (fnil conj []) e) :stack stack}
                   66 (do (when (< (count stack) 2)
                            (fail (str "RENAMES " (:name e) " must follow a record") {:entry e}))
                          {:nodes (update-in nodes [0 :renames] (fnil conj []) (assoc e :record (stack 1)))
                           :stack stack})
                   (let [lvl (if (= 77 (:level e)) 1 (:level e))
                         stack (loop [s stack]
                                 (if (>= (:level (nodes (peek s))) lvl) (recur (pop s)) s))
                         id (count nodes)]
                     {:nodes (conj nodes (assoc e :id id :level lvl :parent (peek stack)))
                      :stack (conj stack id)})))
               {:nodes [{:id 0 :level 0}] :stack [0]}
               entries)
        nodes (:nodes nodes)]
    (reduce (fn [ns n] (if-let [p (:parent n)] (update-in ns [p :children] (fnil conj []) (:id n)) ns))
            nodes nodes)))

(defn- sibling-offset [nodes siblings name]
  (or (some #(when (= name (:name (nodes %))) (:offset (nodes %))) siblings)
      (fail (str "REDEFINES target " name " not found") {:name name})))

(defn- layout [nodes id offset]
  (let [n (nodes id)
        kids (:children n)]
    (if (or (seq kids) (zero? id))
      (do (when (and (:pic n) (not (:index n))) (fail (str "Group item " (:name n) " cannot have a PICTURE") {:name (:name n)}))
          (loop [[k & ks] kids, nodes nodes, cur offset, done []]
            (if (nil? k)
              (-> (update nodes id merge {:offset offset :size (- cur offset) :kind :group})
                  (update id dissoc :pic :index))
              (let [nodes (reduce (fn [nodes clause]
                                    (if (and (clause n) (not (clause (nodes k))))
                                      (assoc-in nodes [k clause] (clause n))
                                      nodes))
                                  nodes (if (:index n) [:usage :sign :pic :index] [:usage :sign]))
                    kn (nodes k)
                    area (fn [x] (or (:same-area x) (:fd x)))
                    fd-sibling (when (:fd kn) (some #(when (= (area kn) (area (nodes %))) %) done))
                    start (cond (:redefines kn) (sibling-offset nodes done (:redefines kn))
                                fd-sibling (:offset (nodes fd-sibling))
                                :else cur)
                    nodes (layout nodes k start)
                    end (+ start (* (:size (nodes k)) (or (:occurs kn) 1)))]
                (recur ks nodes (max cur end) (conj done k))))))
      (if (:pic n)
        (update nodes id merge (apply-usage n (classify-pic (:pic n))) {:offset offset})
        (fail (str "Elementary item " (:name n) " needs a PICTURE") {:name (:name n)})))))

(defn- add-dims [nodes id dims]
  (let [n (nodes id)
        dims (if-let [c (:occurs n)] (conj dims {:count c :stride (:size n) :name (:name n) :depending (:depending n)}) dims)
        nodes (assoc-in nodes [id :dims] dims)]
    (reduce #(add-dims %1 %2 dims) nodes (:children n))))

(defn- record-fd [nodes id]
  (:fd (nodes (last (take-while pos? (iterate #(:parent (nodes %)) id))))))

(defn- ancestors-of [nodes id]
  (->> (iterate #(:parent (nodes %)) (:parent (nodes id)))
       (take-while some?)
       (keep #(:name (nodes %)))))

(defn- mark-odo
  "An OCCURS DEPENDING ON table must end its record: every group around it gets :odo (the table's id)
  and a length that depends on the current count."
  [nodes]
  (reduce
   (fn [nodes {:keys [id name depending]}]
     (if-not depending
       nodes
       (do
         (when (some #(:occurs (nodes %)) (rest (take-while some? (iterate #(:parent (nodes %)) id))))
           (fail (str "OCCURS DEPENDING ON inside another OCCURS is not supported, item " name) {:name name}))
         (loop [nodes nodes, c id]
           (let [p (:parent (nodes c))]
             (if (zero? p)
               nodes
               (do (when (not= c (last (:children (nodes p))))
                     (fail (str "Only the last item of a record can have OCCURS DEPENDING ON, item " name) {:name name}))
                   (recur (assoc-in nodes [p :odo] id) p))))))))
   nodes nodes))

(declare pick)

(defn- subtree? [nodes root id]
  (some #(= root %) (take-while some? (iterate #(:parent (nodes %)) id))))

(defn- add-renames
  "Level 66: an item of the record before it (an alias), or the bytes from one item through another
  (a group). It takes no storage of its own and is not a child of the record."
  [nodes]
  (reduce
   (fn [nodes {:keys [name renames thru record]}]
     (let [named (for [n (rest nodes) :when (and (:name n) (not= 66 (:level n)) (subtree? nodes record (:id n)))]
                   (assoc n :path (ancestors-of nodes (:id n))))
           find (fn [r]
                  (let [n (or (pick (filter #(= (:name r) (:name %)) named) r "data item")
                              (fail (str "RENAMES " name ": " (:name r) " is not in the record") {:name name}))]
                    (when (or (seq (:dims n)) (:occurs n))
                      (fail (str "RENAMES " name ": " (:name r) " is in a table") {:name name}))
                    n))
           a (find renames)
           id (count nodes)
           base {:id id :name name :level 66 :parent record :dims []}]
       (conj nodes
             (if thru
               (let [b (find thru)
                     end (+ (:offset b) (:size b))]
                 (when (<= end (:offset a))
                   (fail (str "RENAMES " name ": " (:name thru) " ends before " (:name renames) " starts") {:name name}))
                 (assoc base :kind :group :offset (:offset a) :size (- end (:offset a))))
               (merge (dissoc a :children :conds :values :redefines :path :occurs :depending :odo :fd :linkage :external) base)))))
   nodes
   (:renames (nodes 0))))

(defn analyze
  "Lays out WORKING-STORAGE. Returns {:nodes [...] :size n :by-name {...} :conds {...}}.
  edit-header goes before each numeric-edited mask the runtime sees (DECIMAL-POINT IS COMMA, CURRENCY)."
  [entries & [{:keys [edit-header]}]]
  (let [nodes (cond->> (-> (link entries) (layout 0 0) (add-dims 0 []) mark-odo add-renames)
                edit-header (mapv #(if (:mask %) (assoc % :rmask (str edit-header (:mask %))) %)))
        named (filter :name (rest nodes))]
    {:nodes nodes
     :size (:size (nodes 0) 0)
     :fd-areas (into {} (for [[fd recs] (group-by :fd (filter :fd (rest nodes)))]
                          [fd {:offset (:offset (first recs))
                               :size (apply max (map :size recs))
                               :first-record (:id (first recs))}]))
     ;; A file's records can also be qualified by the file name: PRINT-REC IN PRINT-FILE.
     :by-name (group-by :name (map #(assoc % :path (concat (ancestors-of nodes (:id %))
                                                           (some-> (or (:qualifier %) (record-fd nodes (:id %))) list)))
                                   named))
     :conds (group-by :name (for [n nodes, c (:conds n)]
                              (assoc c :parent (:id n) :path (cons (:name n) (ancestors-of nodes (:id n))))))}))

(defn- qualifies? [path quals]
  (loop [path path, quals quals]
    (cond (empty? quals) true
          (empty? path) false
          (= (first path) (first quals)) (recur (rest path) (rest quals))
          :else (recur (rest path) quals))))

(defn- pick [candidates {:keys [name quals]} what]
  (let [hits (filter #(qualifies? (:path %) quals) candidates)]
    (case (count hits)
      0 nil
      1 (first hits)
      (fail (str "Ambiguous reference to " what " " name " (qualify it with OF)") {:name name}))))

(defn resolve-data [{:keys [by-name nodes]} ref]
  (if-let [id (:node ref)]
    (nodes id)
    (if-let [hit (pick (by-name (:name ref)) ref "data item")]
      (nodes (:id hit))
      (fail (str "Undefined data item " (:name ref)) {:name (:name ref)}))))

(defn resolve-cond [{:keys [conds]} ref]
  (pick (conds (:name ref)) ref "condition"))

(def ^:private fig-chars {:zero "0" :space " " :high "\u00ff" :low "\u0000" :quote "\""})

(def ^:dynamic *high-low*
  "{:high c :low c} under a PROGRAM COLLATING SEQUENCE: the characters it orders last and first."
  nil)

(defn fig-pattern
  "What a figurative constant repeats: one character, or the literal of ALL \"literal\"."
  ^String [fig]
  (case (:v fig)
    :all (:lit fig)
    :symbolic (str (:char fig))
    (or (get *high-low* (:v fig)) (fig-chars (:v fig)))))

(defn- literal-chars
  "The characters a SPECIAL-NAMES literal stands for: an integer is an ordinal (1 is the first character)."
  [lit]
  (cond (integer? lit) [(char (dec lit))]
        (= :fig (:t lit)) [(first (fig-pattern lit))]
        :else (seq (:v lit))))

(defn- char-range [a b]
  (map char (if (<= (int a) (int b)) (range (int a) (inc (int b))) (range (int b) (inc (int a))))))

(defn class-chars
  "The characters of a CLASS definition, as a sorted string."
  [items]
  (apply str (sort (distinct (mapcat (fn [[a b]]
                                       (if (= a b)
                                         (literal-chars a)
                                         (char-range (first (literal-chars a)) (first (literal-chars b)))))
                                     items)))))

(defn alphabet-weights
  "A 256-character string whose char at c is the weight of character c, or nil for the native order.
  Characters an ALPHABET does not name follow the named ones, in native order."
  [spec]
  (cond
    (#{"STANDARD-1" "STANDARD-2" "NATIVE" "ASCII"} spec) nil
    (= "EBCDIC" spec) (let [cs (java.nio.charset.Charset/forName "Cp037")]
                        (apply str (for [c (range 256)]
                                     (char (bit-and 0xff (aget (.getBytes (str (char c)) cs) 0))))))
    :else (let [w (int-array 256 -1)
                next-w (reduce (fn [n {:keys [lits thru]}]
                                 (let [set-all! (fn [cs wt] (doseq [c cs :when (neg? (aget w (int c)))] (aset w (int c) (int wt))))]
                                   (cond
                                     thru (reduce (fn [n c] (set-all! [c] n) (inc n)) n
                                                  (let [a (first (literal-chars (first lits))) b (first (literal-chars thru))]
                                                    (if (<= (int a) (int b)) (char-range a b) (reverse (char-range b a)))))
                                     (> (count lits) 1) (do (set-all! (mapcat literal-chars lits) n) (inc n))
                                     :else (reduce (fn [n c] (set-all! [c] n) (inc n)) n (literal-chars (first lits))))))
                               0 spec)]
            (reduce (fn [n c] (if (neg? (aget w c)) (do (aset w c (int n)) (inc n)) n)) next-w (range 256))
            (apply str (map char w)))))

(defn high-low
  "LOW-VALUE and HIGH-VALUE under a collating sequence: the first characters with the lowest and highest weight."
  [^String weights]
  (when weights
    (let [ws (map int weights)
          lo (apply min ws) hi (apply max ws)]
      {:low (str (char (.indexOf weights (int lo))))
       :high (str (char (.indexOf weights (int hi))))})))

(defn- write-literal! [^bytes bs n off lit]
  (let [size (int (num-len n))]
    (case (:t lit)
      :fig (cond
             (and (= :zero (:v lit)) (= :edited (:kind n)))
             (Rt/setEdited bs off size BigDecimal/ZERO ^String (:rmask n (:mask n)))
             (and (= :zero (:v lit)) (= :numeric (:kind n)))
             (Rt/setNum bs off size BigDecimal/ZERO (int (:scale n)) (boolean (:signed n)) false)
             :else (Rt/fill bs off size (fig-pattern lit)))
      :num (case (:kind n)
             :numeric (Rt/setNum bs off size (BigDecimal. ^String (:v lit)) (int (:scale n)) (boolean (:signed n)) false)
             :edited (Rt/setEdited bs off size (BigDecimal. ^String (:v lit)) ^String (:rmask n (:mask n)))
             (Rt/setStr bs off size ^String (:v lit)))
      ;; An alphanumeric VALUE on a numeric DISPLAY item (an extension NIST uses) is stored as characters.
      :str (if (and (= :numeric (:kind n)) (not= 0 (:format n 0)))
             (fail (str "Alphanumeric VALUE for numeric item " (:name n)) {:name (:name n)})
             (Rt/setStr bs off (int (if (= :numeric (:kind n)) (:size n) size)) ^String (:v lit))))))

(defn- init-node! [bs nodes id base values?]
  (let [n (nodes id)]
    (if (seq (:children n))
      (do (doseq [k (:children n)
                  :let [kn (nodes k)]
                  :when (not (:redefines kn))
                  i (range (or (:occurs kn) 1))]
            (init-node! bs nodes k (+ base (- (:offset kn) (:offset n)) (* i (:size kn))) values?))
          (when-let [v (and values? (first (:values n)))]
            (write-literal! bs n base (:lo v))))
      (do (if-let [mask (:alnum-mask n)]
            (Rt/setAlnumEdited bs (int base) (int (:size n)) "" ^String mask)
            (write-literal! bs n base (if (= :alnum (:kind n)) {:t :fig :v :space} {:t :fig :v :zero})))
          (when-let [v (and values? (first (:values n)))]
            (write-literal! bs n base (:lo v)))))))

(defn initial-image
  "Initial bytes for the whole storage area, applying VALUE clauses."
  ^bytes [{:keys [nodes size]}]
  (let [bs (byte-array size)]
    (init-node! bs nodes 0 0 true)
    bs))

(defn category
  "The category INITIALIZE ... REPLACING names an elementary item by."
  [n]
  (case (:kind n)
    :numeric :numeric
    :edited :numeric-edited
    :alnum (cond (:alnum-mask n) :alphanumeric-edited
                 (some->> (:pic n) expand-pic (re-matches #"A+")) :alphabetic
                 :else :alphanumeric)
    nil))

(defn initialize-targets
  "[offset node] of each elementary item INITIALIZE changes, every occurrence; not REDEFINES, FILLER or indexes."
  [{:keys [nodes]} id]
  (letfn [(walk [k base]
            (let [n (nodes k)]
              (if (seq (:children n))
                (for [c (:children n)
                      :let [cn (nodes c)]
                      :when (and (not (:redefines cn)) (:name cn))
                      i (range (or (:occurs cn) 1))
                      t (walk c (+ base (- (:offset cn) (:offset n)) (* i (:size cn))))]
                  t)
                (when-not (:index n) [[base n]]))))]
    (walk id 0)))

(defn initialize-skips?
  "Whether a node holds an elementary FILLER or index item, which INITIALIZE must leave unchanged."
  [{:keys [nodes]} n]
  (some #(and (empty? (:children %)) (not= (:id %) (:id n)) (or (nil? (:name %)) (:index %)))
        (tree-seq (comp seq :children) #(map nodes (:children %)) n)))

(defn initialize-template
  "Bytes INITIALIZE writes into one occurrence of a node: zeros for numerics, spaces otherwise."
  ^bytes [{:keys [nodes]} id]
  (let [bs (byte-array (:size (nodes id)))]
    (init-node! bs nodes id 0 false)
    bs))
