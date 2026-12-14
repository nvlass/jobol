(ns jobol.ast
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [instaparse.core :as insta]
            [jobol.sql :as sql]))

(defn- fold-binary [x more ops]
  (reduce (fn [l [op r]] {:t :bin :op (ops op) :l l :r r}) x (partition 2 more)))

(defn- unquote-lit
  "The text of a literal; X'4142' (hexadecimal) is the characters with those codes."
  [s]
  (if (= \X (first s))
    (apply str (map #(char (Integer/parseInt (apply str %) 16)) (partition 2 (subs s 2 (dec (count s))))))
    (let [q (subs s 0 1)]
      (str/replace (subs s 1 (dec (count s))) (str q q) q))))

(def ^:private figuratives
  {"ZERO" :zero "ZEROS" :zero "ZEROES" :zero
   "SPACE" :space "SPACES" :space
   "HIGH-VALUE" :high "HIGH-VALUES" :high
   "LOW-VALUE" :low "LOW-VALUES" :low
   "QUOTE" :quote "QUOTES" :quote})

(defn- single-or [tag xs]
  (if (= 1 (count xs)) (first xs) {:t tag :cs (vec xs)}))

(defn- split-targets [xs]
  (let [[ops tgts] (split-with (complement :dst) xs)]
    [(vec ops) (vec (remove :remainder tgts)) (some :remainder tgts)]))

(defn- sum [ops]
  (reduce (fn [l r] {:t :bin :op :add :l l :r r}) ops))

(defn- assign [targets f]
  {:op :compute :assigns (mapv (fn [t] (assoc t :expr (f (:dst t)))) targets)})

(defn- bin [op l r] {:t :bin :op op :l l :r r})

(defn- size-error-phrases
  "Wraps an arithmetic statement's transform: its ON SIZE ERROR / NOT ON SIZE ERROR phrases are
  taken out of the children and merged into the statement."
  [f]
  (fn [& xs]
    (let [phrase? #(and (map? %) (or (:on-size-error %) (:not-on-size-error %)))]
      (apply merge (apply f (remove phrase? xs)) (filter phrase? xs)))))

(defn- resolve-abbreviations
  "Fills in abbreviated combined relations (A = 1 OR 2, A > 1 AND < 9): an omitted subject and operator
  come from the relation before, in reading order. A bare data name there may still turn out to be a
  condition name, so it becomes a :cond-name that carries the relation it would otherwise be."
  [c]
  (let [prev (volatile! nil)]
    (letfn [(walk [c]
              (case (:t c)
                (:or :and) (update c :cs #(mapv walk %))
                :not (update c :c walk)
                :rel (do (vreset! prev c) c)
                :abbrev (if-let [p @prev]
                          (vreset! prev {:t :rel :op (:op c) :l (:l p) :r (:e c)})
                          c)
                :bare (if-let [p @prev]
                        (let [rel {:t :rel :op (:op p) :l (:l p) :r (:e c)}]
                          (if (= :ref (:t (:e c))) {:t :cond-name :ref (:e c) :abbrev rel} rel))
                        c)
                c))]
      (walk c))))

(defn- from-or-clause
  "WRITE/REWRITE children: the FROM operand is an expression (:t), everything else a clause map."
  [x]
  (if (:t x) {:from x} x))

(defn- inspect-patterns
  "ALL/LEADING/FIRST pattern lists: operands each followed by their BEFORE/AFTER regions; when
  replacing, operands come in (pattern, replacement) pairs."
  [mode xs replacing]
  (let [mode ({"ALL" :all "LEADING" :leading "FIRST" :first} mode)]
    (loop [[x & more] xs, acc []]
      (cond
        (nil? x) acc
        (:ba x) (recur more (update-in acc [(dec (count acc)) :regions] conj x))
        replacing (recur (rest more) (conj acc {:mode mode :pattern x :by (first more) :regions []}))
        :else (recur more (conj acc {:mode mode :pattern x :regions []}))))))

(defn- nest-programs
  "Programs in source order, each with the :parent program that contains it: one that starts before
  the program above it has ended (END PROGRAM). Without any END PROGRAM the programs are separate."
  [items]
  (if (not-any? :end-program items)
    (vec items)
    (loop [[x & more] items, stack [], out []]
      (cond
        (nil? x) out
        (:program-id x) (recur more (if (:end-program x) stack (conj stack (:program-id x)))
                               (conj out (assoc x :parent (peek stack))))
        :else (recur more (vec (take-while #(not= (:end-program x) %) stack)) out)))))

(def ^:private xf
  {:WORD identity
   :compilation-unit (fn [& items] (nest-programs items))
   :program (fn [& parts] (apply merge parts))
   :id-division (fn [pid] pid)
   :program-id (fn [x & [attrs]] (cond-> {:program-id (if (map? x) (:v x) x)} (get attrs "INITIAL") (assoc :initial true)))
   :program-attrs (fn [& xs] (set xs))
   :end-program (fn [x] {:end-program (if (map? x) (:v x) x)})
   :env-division (fn [& xs] (apply merge {} xs))
   :config-section (fn [& xs] (apply merge {} xs))
   :object-computer (fn [text]
                      (when-let [[_ a] (re-find #"COLLATING\s+SEQUENCE\s+(?:IS\s+)?([A-Z0-9][A-Z0-9-]*)" text)]
                        {:program-collating a}))
   :config-body identity
   :special-names (fn [& clauses]
                    {:special-names (apply merge-with (fn [a b] (if (map? a) (merge a b) b)) {} clauses)})
   :currency (fn ([sign] {:currency (:v sign)}) ([sign sym] {:currency (:v sign) :currency-symbol (:v sym)}))
   :decimal-comma (constantly {:decimal-comma true})
   :class-def (fn [nm & items] {:classes {nm (vec items)}})
   :class-item (fn ([a] [a a]) ([a b] [a b]))
   :alphabet-def (fn [nm & items] {:alphabets {nm (if (string? (first items)) (first items) (vec items))}})
   :alphabet-name identity
   :alphabet-item (fn [a & xs] (cond-> {:lits (into [a] (keep :also xs))} (some :thru xs) (assoc :thru (some :thru xs))))
   :alphabet-thru (fn [a] {:thru a})
   :alphabet-also (fn [a] {:also a})
   :symbolic (fn [& groups] {:symbolics (apply merge (filter map? groups))})
   :symbolic-group (fn [& xs] (let [[names ords] (split-with string? xs)] (zipmap names ords)))
   :mnemonic (fn [system & xs]
               (let [[mnemonic statuses] (if (string? (first xs)) [(first xs) (rest xs)] [nil xs])]
                 {:mnemonics (if mnemonic {mnemonic system} {})
                  :switches (into {} (for [[on c] statuses] [c {:switch system :on on}]))}))
   :switch-status (fn [s c] [(= s "ON") c])
   :io-section (fn [& xs] (apply merge {:files (vec (remove :same-record xs))} (filter :same-record xs)))
   ;; SAME RECORD AREA FOR f1 f2 ...: the files' records share one area. Other I-O-CONTROL entries
   ;; (SAME [SORT] AREA, MULTIPLE FILE, RERUN) do not change what a program sees.
   :io-control (fn [body]
                 {:same-record (vec (for [[_ names] (re-seq #"\bSAME\s+RECORD\s+(?:AREA\s+)?(?:FOR\s+)?((?:[A-Z0-9][A-Z0-9-]*[\s,]*)+?)(?=\.|\bSAME\b|\bMULTIPLE\b|\bRERUN\b|$)" body)]
                                      (vec (remove #{"FOR"} (str/split (str/trim names) #"[\s,]+")))))})
   :skipped-body identity
   :select (fn [& xs]
             (let [[opt xs] (if (= :optional (first xs)) [true (rest xs)] [false xs])]
               (apply merge-with (fn [a b] (if (vector? a) (into a b) b))
                      {:name (first xs) :optional opt :org :record :access :sequential :alternate-keys []}
                      (rest xs))))
   :optional (constantly :optional)
   :assign (fn [x] {:assign x})
   :organization (fn [org] {:org org})
   :line-sequential (constantly :line)
   :record-sequential (constantly :record)
   :indexed (constantly :indexed)
   :relative (constantly :relative)
   :access (fn [a] {:access (keyword (str/lower-case a))})
   :record-key (fn [r] {:record-key r})
   :alternate-key (fn ([r] {:alternate-keys [{:ref r}]}) ([r _] {:alternate-keys [{:ref r :duplicates true}]}))
   :duplicates (constantly :duplicates)
   :relative-key (fn [r] {:relative-key r})
   :file-status (fn [r] {:status r})
   :data-division (fn [& secs]
                    (let [fds (mapcat :fds (filter map? secs))
                          section-entries (apply concat (remove map? secs))
                          entries (concat (mapcat :entries fds) (remove :sql-entry section-entries))]
                      {:sql-decls (vec (keep :sql-entry section-entries))
                       :data (vec (concat entries
                                          (for [e entries, nm (:indexed-by e)]
                                            {:level 1 :name nm :pic "S9(9)" :usage "COMP-5" :index true
                                             :values [{:lo {:t :num :v "1"}}]})
                                          (for [f fds :when (:linage f)]
                                            {:level 1 :name "LINAGE-COUNTER" :pic "9(9)" :usage "COMP-5"
                                             :qualifier (:fd f)})))
                       :fds (mapv :fd fds)
                       :varying (into {} (for [f fds :when (:varying f)] [(:fd f) (:varying f)]))
                       :linage (into {} (for [f fds :when (:linage f)] [(:fd f) (:linage f)]))
                       :external-fds (set (map :fd (filter :external fds)))
                       :global-fds (set (map :fd (filter :global fds)))
                       :sds (set (map :fd (filter :sd fds)))}))
   :file-section (fn [& fds] {:fds fds})
   :fd (fn [nm & xs]
         (let [[clauses entries] (split-with (complement :level) xs)
               external (some :external clauses)]
           (apply merge {:fd nm :entries (mapv #(cond-> % (= 1 (:level %)) (assoc :fd nm)
                                                  (and external (= 1 (:level %))) (assoc :external true :ext-key (str "FD " nm)))
                                               entries)}
                  clauses)))
   :fd-external (constantly {:external true})
   :sd (fn [nm & xs]
         (let [[clauses entries] (split-with (complement :level) xs)]
           (apply merge {:fd nm :sd true :entries (mapv #(if (= 1 (:level %)) (assoc % :fd nm) %) entries)} clauses)))
   :record-varying (fn [& xs] {:varying (apply merge {} xs)})
   :record-range (fn [& xs] {:varying (apply merge {} xs)})
   :varying-from (fn [n] {:min n})
   :varying-to (fn [n] {:max n})
   :linage (fn [n & xs] {:linage (apply merge {:lines n} xs)})
   :linage-footing (fn [n] {:footing n})
   :linage-top (fn [n] {:top n})
   :linage-bottom (fn [n] {:bottom n})
   :storage-section (fn [& entries] entries)
   :linkage-section (fn [& entries] (map #(if (#{1 77} (:level %)) (assoc % :linkage true) %) entries))
   :sql-entry (fn [x] {:sql-entry x})
   :exec-sql (fn [text] (assoc (sql/analyze text) :op :sql))
   :sql-text identity
   :data-entry (fn [level & xs]
                 (let [[nm clauses] (if (string? (first xs)) [(first xs) (rest xs)] [nil xs])]
                   (apply merge {:level level :name nm} clauses)))
   :level parse-long
   :picture (fn [p] {:pic p})
   :pic-string identity
   :value (fn [& items] {:values (vec items)})
   :value-item (fn ([a] {:lo a}) ([a b] {:lo a :hi b}))
   :occurs (fn [n & xs]
             (let [m (apply merge-with into {:occurs n} xs)]
               (if-let [hi (:occurs-to m)] (-> m (assoc :occurs hi :occurs-min n) (dissoc :occurs-to)) m)))
   :occurs-to (fn [n] {:occurs-to n})
   :depending (fn [r] {:depending r})
   :occurs-key (fn [dir & names] {:keys [{:dir (if (= dir "ASCENDING") :asc :desc) :names (vec names)}]})
   :indexed-by (fn [& names] {:indexed-by (vec names)})
   :integer parse-long
   :redefines (fn [w] {:redefines w})
   :sign-clause (fn [pos & sep] {:sign {:leading (= pos "LEADING") :separate (boolean (seq sep))}})
   :separate (constantly true)
   :sync (constantly {})
   :external (constantly {:external true})
   :global (constantly {:global true})
   :fd-global (constantly {:global true})
   :renames (fn ([a] {:renames a}) ([a b] {:renames a :thru b}))
   :justified (constantly {:justified true})
   :blank-zero (constantly {:blank-when-zero true})
   :usage (fn [k] (if (= k "INDEX") {:usage "COMP-5" :pic "S9(9)" :index true} {:usage k}))
   :usage-kind identity

   :proc-division (fn [& xs]
                    {:procedure {:using (vec (some :proc-using xs))
                                 :declaratives (vec (some :declaratives xs))
                                 :leading (vec (apply concat (filter vector? xs)))
                                 :paras (vec (filter :para xs))
                                 :sections (vec (filter :section xs))}})
   :declaratives (fn [& secs] {:declaratives (vec secs)})
   :proc-using (fn [& names] {:proc-using (vec names)})
   :decl-section (fn [nm use & xs]
                   {:section nm
                    :use use
                    :leading (vec (apply concat (filter vector? xs)))
                    :paras (vec (filter map? xs))})
   :use (fn [& xs]
          (let [global (= :global (first xs)) xs (if global (rest xs) xs)]
            (cond-> (if (keyword? (first xs)) {:mode (first xs)} {:files (vec xs)}) global (assoc :global true))))
   :use-global (constantly :global)
   :use-mode {"INPUT" :input "OUTPUT" :output "EXTEND" :extend "I-O" :i-o}
   :section (fn [nm & xs]
              {:section nm
               :leading (vec (apply concat (filter vector? xs)))
               :paras (vec (filter map? xs))})
   :paragraph (fn [nm & sentences] {:para nm :stmts (vec (apply concat sentences))})
   :sentence (fn [& stmts] [{:op :sentence :body (vec stmts)}])

   :display (fn [& xs]
              {:op :display
               :items (vec (remove #{:no-advancing} xs))
               :newline (not (some #{:no-advancing} xs))})
   :no-advancing (constantly :no-advancing)
   :accept (fn [r] {:op :accept :dst r})
   :accept-from (fn [r src & [fmt]]
                  (if (#{"DATE" "DAY" "DAY-OF-WEEK" "TIME"} src)
                    {:op :accept-date :dst r :what (cond-> src fmt (str " " fmt))}
                    {:op :accept :dst r :device src}))
   :display-screen (fn [& items] {:op :display-at :items (vec items)})
   :screen-item (fn [& xs] {:items (vec (filter :t xs)) :spec (apply merge-with into {} (remove :t xs))})
   :accept-screen (fn [r & phrases] {:op :accept-at :dst r :spec (apply merge-with into {} phrases)})
   :at-pos (fn [e] {:at e})
   :line-pos (fn [e] {:line e})
   :col-pos (fn [e] {:col e})
   :fg-color (fn [e] {:fg e})
   :bg-color (fn [e] {:bg e})
   :screen-attr (fn [a] (if (map? a) a {:attrs #{a}}))
   :blank-screen (constantly "BLANK SCREEN")
   :blank-line (constantly "BLANK LINE")
   :erase-eol (constantly "ERASE EOL")
   :erase-eos (constantly "ERASE EOS")
   :prompt (fn ([] {:attrs #{"PROMPT"}}) ([c] {:attrs #{"PROMPT"} :prompt (:v c)}))
   :move (fn [src & dsts] {:op :move :src src :dsts (vec dsts)})
   :move-corr (fn [src & dsts] {:op :move-corr :src src :dsts (vec dsts)})
   :initialize (fn [& xs] (cond-> {:op :initialize :refs (vec (remove :category xs))}
                            (some :category xs) (assoc :replacing (into {} (map (juxt :category :value)) (filter :category xs)))))
   :init-replacing (fn [c v] {:category c :value v})
   :init-category (fn [c] (keyword (str/lower-case c)))
   :set-true (fn [& refs] {:op :set-true :refs (vec refs)})
   :set-switch (fn [& settings] {:op :set-switch :settings (vec settings)})
   :switch-setting (fn [& xs] {:names (vec (butlast xs)) :on (= "ON" (last xs))})
   :set-to (fn [& xs] {:op :move :src (last xs) :dsts (vec (butlast xs))})
   :set-by (fn [& xs]
             (let [[refs [dir n]] (split-with map? xs)]
               {:op :compute
                :assigns (vec (for [r refs] {:dst r :expr {:t :bin :op (if (= dir "UP") :add :sub) :l r :r n}}))}))
   :search (fn [table & xs]
             (merge {:op :search :table table :whens (vec (filter :when xs))} (apply merge (remove :when xs))))
   :search-all (fn [table & xs]
                 (merge {:op :search-all :table table :whens (vec (filter :when xs))} (apply merge (remove :when xs))))
   :search-varying (fn [r] {:varying r})
   :search-when (fn [c body] {:when c :body body})

   :target (fn ([r] {:dst r}) ([r _] {:dst r :rounded true}))
   :rounded (constantly :rounded)
   :on-size-error (fn [body] {:on-size-error body})
   :not-on-size-error (fn [body] {:not-on-size-error body})
   :remainder (fn [r] {:remainder r})
   :add-to (size-error-phrases (fn [& xs] (let [[ops tgts] (split-targets xs)]
                        (assign tgts #(bin :add % (sum ops))))))
   :add-giving (size-error-phrases (fn [& xs] (let [[ops tgts] (split-targets xs)]
                            (assign tgts (constantly (sum ops))))))
   :sub-from (size-error-phrases (fn [& xs] (let [[ops tgts] (split-targets xs)]
                          (assign tgts #(bin :sub % (sum ops))))))
   :sub-giving (size-error-phrases (fn [& xs] (let [[ops tgts] (split-targets xs)]
                            (assign tgts (constantly (bin :sub (peek ops) (sum (pop ops))))))))
   :mul-by (size-error-phrases (fn [a & tgts] (assign tgts #(bin :mul % a))))
   :mul-giving (size-error-phrases (fn [a b & tgts] (assign tgts (constantly (bin :mul a b)))))
   :div-into (size-error-phrases (fn [a & tgts] (assign tgts #(bin :div % a))))
   :div-into-giving (size-error-phrases (fn [a b & xs] (let [[_ tgts rem] (split-targets xs)]
                                     (cond-> (assign tgts (constantly (bin :div b a)))
                                       rem (assoc :remainder {:ref rem :dividend b :divisor a})))))
   :div-by-giving (size-error-phrases (fn [a b & xs] (let [[_ tgts rem] (split-targets xs)]
                                   (cond-> (assign tgts (constantly (bin :div a b)))
                                     rem (assoc :remainder {:ref rem :dividend a :divisor b})))))
   :add-corr (size-error-phrases (fn [src t] (assoc t :op :add-corr :src src)))
   :sub-corr (size-error-phrases (fn [src t] (assoc t :op :sub-corr :src src)))
   :compute (size-error-phrases (fn [& xs] (let [e (last xs)] (assign (butlast xs) (constantly e)))))

   :if (fn ([c then] {:op :if :cond c :then then :else []})
         ([c then else] {:op :if :cond c :then then :else else}))
   :stmts (fn [& ss] (vec ss))

   :evaluate (fn [& xs]
               (let [[subjects clauses] (split-with #(contains? % :subject) xs)]
                 {:op :evaluate
                  :subjects (mapv :subject subjects)
                  :whens (vec (filter :objs clauses))
                  :other (some :other clauses)}))
   :eval-subject (fn [s] {:subject s})
   :eval-true (constantly :true)
   :eval-false (constantly :false)
   :eval-any (constantly :any)
   :when (fn [& xs] {:objs (vec (butlast xs)) :body (last xs)})
   :when-objs (fn [& objs] (vec objs))
   :when-range (fn [& xs]
                 (let [[neg [a b]] (if (= "NOT" (first xs)) [true (rest xs)] [false xs])]
                   (cond-> {:value a} b (assoc :thru b) neg (assoc :not true))))
   :when-other (fn [body] {:other body})

   :perform identity
   :perform-proc (fn [p & xs]
                   {:op :perform :proc p :thru (first (remove :loop xs)) :loop (first (filter :loop xs))})
   :perform-inline (fn [& xs]
                     (let [[lp body] (if (:loop (first xs)) [(first xs) (rest xs)] [nil xs])]
                       {:op :perform-inline :loop lp :body (vec body)}))
   :proc-name (fn ([p] p) ([p section] {:name p :in section}))
   :times (fn [n] {:loop :times :n n})
   :until (fn [& xs] {:loop :until :after (boolean (some :after xs)) :cond (last xs)})
   :varying (fn [& xs]
              (let [[tw [v from by c & afters]] (if (contains? (first xs) :after) [(first xs) (rest xs)] [nil xs])]
                {:loop :varying :after (boolean (:after tw)) :var v :from from :by by :cond c :afters (vec afters)}))
   :varying-after (fn [v from by c] {:var v :from from :by by :cond c})
   :test-when (fn [s] {:after (= s "AFTER")})
   :open (fn [& groups] {:op :open :groups (vec groups)})
   :open-group (fn [mode & files] {:mode mode :files (vec files)})
   :open-mode {"INPUT" :input "OUTPUT" :output "EXTEND" :extend "I-O" :i-o}
   :close (fn [& files] {:op :close :files (vec files)})
   :close-file (fn [f & opts] (apply merge {:file f} opts))
   :close-lock (constantly {:lock true})
   :close-reel (constantly {:reel true})
   :close-no-rewind (constantly {:no-rewind true})
   :read (fn [f & xs] (apply merge {:op :read :file f} xs))
   :next (constantly {:next true})
   :into (fn [r] {:into r})
   :key-is (fn [r] {:key r})
   :invalid-key (fn [body] {:invalid-key body})
   :not-invalid-key (fn [body] {:not-invalid-key body})
   :at-eop (fn [body] {:at-eop body})
   :not-at-eop (fn [body] {:not-at-eop body})
   :at-end (fn [body] {:at-end body})
   :not-at-end (fn [body] {:not-at-end body})
   :write (fn [rec & xs] (apply merge {:op :write :record rec} (map from-or-clause xs)))
   :rewrite (fn [rec & xs] (apply merge {:op :rewrite :record rec} (map from-or-clause xs)))
   :delete (fn [f & xs] (apply merge {:op :delete :file f} xs))
   :start (fn [f & xs] (apply merge {:op :start :file f} xs))
   :start-key (fn [op r] {:key r :key-op op})
   :advancing (fn [when-kw n] {:advancing (keyword (str/lower-case when-kw)) :lines n})
   :page (constantly :page)
   :sort (fn [f & xs] (apply merge-with into {:op :sort :file f :keys []} xs))
   :merge (fn [f & xs] (apply merge-with into {:op :merge :file f :keys []} xs))
   :sort-key (fn [dir & refs] {:keys (mapv (fn [r] {:descending (= dir "DESCENDING") :ref r}) refs)})
   :collating (fn [a] {:collating a})
   :using (fn [& fs] {:using (vec fs)})
   :giving (fn [& fs] {:giving (vec fs)})
   :input-procedure (fn [& ps] {:input-procedure (vec ps)})
   :output-procedure (fn [& ps] {:output-procedure (vec ps)})
   :release (fn ([r] {:op :release :record r}) ([r from] {:op :release :record r :from from}))
   :return (fn [f & xs] (apply merge {:op :return :file f} xs))
   :goto (fn [p] {:op :goto :proc p})
   :goto-depending (fn [& xs] {:op :goto-depending :procs (vec (butlast xs)) :on (last xs)})
   :stop-run (constantly {:op :stop})
   :stop-literal (fn [x] {:op :display :items [x] :newline true})
   :alter (fn [& pairs] {:op :alter :pairs (vec pairs)})
   :alter-to (fn [from to] {:from from :to to})
   :goto-altered (constantly {:op :goto})
   :goback (constantly {:op :goback})
   :exit-program (constantly {:op :goback})
   :call (fn [target & xs] (apply merge {:op :call :target target :args []} xs))
   :call-using (fn [& xs]
                 {:args (first (reduce (fn [[args mode] x]
                                         (if (keyword? x) [args x] [(conj args {:mode mode :e x}) mode]))
                                       [[] :reference] xs))})
   :call-mode {"REFERENCE" :reference "CONTENT" :content "VALUE" :value}
   :on-exception (fn [body] {:on-exception body})
   :not-on-exception (fn [body] {:not-on-exception body})
   :cancel (fn [& targets] {:op :cancel :targets (vec targets)})

   :function-call (fn [nm & xs]
                    (merge {:t :fn :name nm :args (or (some :args xs) [])} (some #(when (:refmod %) %) xs)))
   :fn-args (fn [& args] {:args (vec args)})
   :fn-keyword (fn [k] {:t :kw :v k})

   :string-stmt (fn [& xs]
                  (let [[groups [target & more]] (split-with :sources xs)]
                    (apply merge {:op :string :groups (vec groups) :target target} more)))
   :string-group (fn [& xs] {:sources (vec (butlast xs)) :delim (last xs)})
   :delim-size (constantly :size)
   :pointer (fn [r] {:pointer r})
   :on-overflow (fn [body] {:on-overflow body})
   :not-on-overflow (fn [body] {:not-on-overflow body})

   :unstring (fn [src & xs]
               (apply merge {:op :unstring :src src :delims (or (some :delims xs) [])
                             :targets (vec (filter :target xs))}
                      (remove #(or (:delims %) (:target %)) xs)))
   :unstring-delims (fn [& ds] {:delims (vec ds)})
   :unstring-delim (fn ([e] {:all false :e e}) ([_ e] {:all true :e e}))
   :all-kw (constantly :all)
   :unstring-target (fn [r & xs] (apply merge {:target r} xs))
   :delimiter-in (fn [r] {:delimiter-in r})
   :count-in (fn [r] {:count-in r})
   :tallying-in (fn [r] {:tallying r})

   :inspect (fn [r & xs] (apply merge {:op :inspect :subject r} xs))
   :inspect-tallying (fn [& clauses] {:tallying (vec clauses)})
   :tally-clause (fn [counter & items] {:counter counter :ops (vec (apply concat items))})
   :tally-chars (fn [& regions] [{:mode :characters :regions (vec regions)}])
   :tally-pattern (fn [mode & xs] (inspect-patterns mode xs false))
   :region (fn [ba e] {:ba (if (= ba "BEFORE") :before :after) :e e})
   :inspect-replacing (fn [& items] {:replacing (vec (apply concat items))})
   :repl-chars (fn [by & regions] [{:mode :characters :by by :regions (vec regions)}])
   :repl-pattern (fn [mode & xs] (inspect-patterns mode xs true))
   :inspect-converting (fn [from to & regions] {:converting {:from from :to to :regions (vec regions)}})
   :exit-perform (constantly {:op :exit-perform})
   :exit-paragraph (constantly {:op :exit-paragraph})
   :exit (constantly {:op :noop})
   :next-sentence (constantly {:op :next-sentence})
   :continue (constantly {:op :noop})

   :condition (fn [& cs] (resolve-abbreviations (single-or :or cs)))
   :and-cond (fn [& cs] (single-or :and cs))
   :negation (fn [c] {:t :not :c c})
   :relation (fn [l op r] {:t :rel :op op :l l :r r})
   :eq (constantly :eq) :ne (constantly :ne) :gt (constantly :gt)
   :lt (constantly :lt) :ge (constantly :ge) :le (constantly :le)
   :class-cond (fn [r & xs] {:t :class :ref r :negated (boolean (some #{"NOT"} xs))
                             :class (let [c (last xs)] (if (map? c) c (keyword (str/lower-case c))))})
   :class-name (fn [w] {:user w})
   :sign-cond (fn [e & xs] {:t :sign :e e :negated (boolean (some #{"NOT"} xs))
                            :op ({"POSITIVE" :gt "NEGATIVE" :lt "ZERO" :eq} (last xs))})
   :bare (fn [e] {:t :bare :e e})
   :abbrev (fn [op e] {:t :abbrev :op op :e e})

   :arith (fn [x & more] (fold-binary x more {"+" :add "-" :sub}))
   :add-op identity
   :list-arith (fn [x & more] (fold-binary x more {"+" :add "-" :sub}))
   :list-add-op identity
   :term (fn [x & more] (fold-binary x more {"*" :mul "/" :div}))
   :mul-op identity
   :power (fn [x & more] (reduce #(bin :pow %1 %2) x more))
   :unary (fn ([p] p) ([s p] (if (= s "-") {:t :neg :e p} p)))
   :sign identity

   :string-lit (fn [s] {:t :str :v (unquote-lit s)})
   :number-lit (fn [s] {:t :num :v s})
   :figurative (fn [s] {:t :fig :v (figuratives s)})
   :all-lit (fn [x] (if (= :fig (:t x)) x {:t :fig :v :all :lit (:v x)}))
   :ref (fn [w & parts]
          (reduce (fn [r p] (if-let [q (:qual p)] (update r :quals conj q) (merge r p)))
                  {:t :ref :name w :quals []}
                  parts))
   :qualifier (fn [w] {:qual w})
   :subscript (fn [& subs] {:subs (vec subs)})
   :all-sub (constantly {:t :all})
   :refmod (fn ([s] {:refmod [s nil]}) ([s l] {:refmod [s l]}))})

(defn- line-index [^String text]
  (long-array (cons 0 (keep-indexed (fn [i c] (when (= c \newline) (inc i))) text))))

(defn- line-of [^longs starts ^String text idx]
  ;; auto-whitespace puts the whitespace preceding a token inside the node's span
  (let [idx (loop [i idx] (if (and (< i (count text)) (Character/isWhitespace (.charAt text i))) (recur (inc i)) i))
        i (java.util.Arrays/binarySearch starts (long idx))]
    (if (neg? i) (- (- i) 1) (inc i))))

(defn- apply-whenever
  "Each EXEC SQL statement gets :whenever {condition paragraph}, from the WHENEVER statements before
  it in the source text, whatever the order they run in."
  [tree]
  (let [whenevers (->> (tree-seq coll? seq tree)
                       (filter #(and (map? %) (= :sql (:op %)) (= :whenever (:kind %))))
                       (sort-by :pos))]
    (if (empty? whenevers)
      tree
      (walk/postwalk (fn [x]
                       (if (and (map? x) (= :sql (:op x)) (#{:exec :commit :rollback :open :fetch :close :positioned} (:kind x)))
                         (assoc x :whenever (into {} (comp (take-while #(< (:pos %) (:pos x)))
                                                           (map (juxt :cond :goto)))
                                                  whenevers))
                         x))
                     tree))))

(defn build
  "Transforms an instaparse tree into the jobol AST. Statements carry :line (in the main source, for
  the class file's line table) and :origin {:file :line} (where the text really came from)."
  [tree text origins]
  (let [starts (line-index text)]
    (letfn [(walk [node]
              (if (vector? node)
                (let [[tag & kids] node
                      f (or (xf tag) (throw (ex-info (str "No AST transform for " tag) {:tag tag})))
                      v (apply f (map walk kids))]
                  (if (and (map? v) (:op v))
                    (let [o (get origins (dec (line-of starts text (first (insta/span node)))))]
                      (cond-> (assoc v :line (:main-line o) :origin (select-keys o [:file :line]))
                        (= :sql (:op v)) (assoc :pos (first (insta/span node)))))
                    v))
                node))]
      (apply-whenever (walk tree)))))
