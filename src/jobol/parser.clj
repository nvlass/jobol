(ns jobol.parser
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [instaparse.core :as insta]
            [instaparse.gll :as gll]
            [jobol.preprocess :refer [preprocess-source]]))

(def ^:private keyword-literal #"(?<!#)'([A-Z][A-Z0-9-]*)'")

(defn- word-regex [keywords]
  (str "(?!(?:" (str/join "|" (sort-by (comp - count) keywords)) ")(?![A-Z0-9-]))"
       "(?=[A-Z0-9-]*[A-Z])[A-Z0-9]+(?:-+[A-Z0-9]+)*(?![\\x22\\x27])"))

(defn- build-grammar [ebnf]
  (let [kws (into #{} (map second) (re-seq keyword-literal ebnf))
        word (word-regex kws)]
    {:word word
     :grammar (str (str/replace ebnf keyword-literal "#'$1(?![A-Z0-9-])'")
                   "\nWORD = #'" word "'\n")}))

(def ^:private grammar (delay (build-grammar (slurp (io/resource "jobol/cobol.ebnf")))))

(def parser
  (delay
    (insta/parser (:grammar @grammar)
                  ;; A comma before "(" separates (FUNCTION MAX(B, (C + 1))), so it is not whitespace there.
                  :auto-whitespace (insta/parser "ws = #'(?:[\\s;]++|,(?!\\s*\\())++'"))))

(def ^:private regex-descriptions
  {:WORD "a name" :string-lit "a literal" :number-lit "a number" :integer "an integer"
   :level "a level number" :pic-string "a PICTURE string"})

(def ^:private regex-rules
  "Pattern text of each rule that is a regular expression (or a choice of them) -> the rule's name."
  (delay (into {} (for [[rule comb] (:grammar @parser)
                        r (if (= :regexp (:tag comb)) [comb] (filter #(= :regexp (:tag %)) (:parsers comb)))]
                    [(str (:regexp r)) rule]))))

(defn- describe-expected [{:keys [tag expecting]}]
  (if (= :string tag)
    (str "\"" expecting "\"")
    (let [p (str expecting)]
      (or (second (re-matches #"([A-Z][A-Z0-9-]*)\(\?!\[A-Z0-9-\]\)" p))
          (regex-descriptions (@regex-rules p))))))

(def ^:private unsupported
  "Words that start something jobol does not support yet; a parse that fails at one of them says so."
  #{"ENTRY" "GENERATE" "INITIATE" "TERMINATE" "CICS" "DLI" "RECURSIVE" "SCREEN"})

(def ^:private statement-verbs
  #{"ACCEPT" "ADD" "CALL" "CANCEL" "CLOSE" "COMPUTE" "CONTINUE" "DELETE" "DISPLAY" "DIVIDE" "EVALUATE"
    "EXEC" "EXIT" "GO" "GOBACK" "IF" "INITIALIZE" "INSPECT" "MERGE" "MOVE" "MULTIPLY" "NEXT" "OPEN" "PERFORM"
    "READ" "RELEASE" "RETURN" "REWRITE" "SEARCH" "SET" "SORT" "START" "STOP" "STRING" "SUBTRACT"
    "UNSTRING" "WRITE"})

(defn- summarize-verbs
  "Where any statement may start, says so instead of listing every verb."
  [expected]
  (if (< 5 (count (filter statement-verbs expected)))
    (concat (remove statement-verbs expected) ["a statement"])
    expected))

(defn- failure-message
  "What went wrong, the line with a caret under it, and what the grammar would have accepted there.
  The line is the preprocessed one: COPY expanded, fixed-format columns 1-7 removed."
  [{:keys [text column reason]}]
  (let [rest-text (str/triml (subs text (min (dec column) (count text))))
        found (re-find #"^(?:\"[^\"\n]*\"?|'[^'\n]*'?|[A-Z0-9][A-Z0-9-]*|\S)" rest-text)
        expected (->> reason (keep describe-expected) distinct
                      (sort-by #(vector (Character/isLetter (char (first %))) %))
                      summarize-verbs)
        shown (take 30 expected)]
    (str (cond (nil? found) "Unexpected end of program"
               (unsupported found) (str found " is not supported yet")
               :else (str "Unexpected " (if (re-find #"^[\"']" found) found (str "\"" found "\""))))
         "\n" (str/trimr text)
         "\n" (apply str (repeat (dec column) " ")) "^"
         (when (seq expected)
           (str "\nExpected " (str/join ", " shown) (when (< (count shown) (count expected)) ", ..."))))))

(def ^:private comma-literal
  #"\"(?:[^\"]|\"\")*\"|'(?:[^']|'')*'|\bPIC(?:TURE)?\s+(?:IS\s+)?\S+|(?<![A-Z0-9-])([+-]?[0-9]*),([0-9]+)(?![A-Z0-9-])")

(defn- decimal-comma-literals
  "With DECIMAL-POINT IS COMMA, 1,5 is a number: it becomes 1.5 (same length, so positions hold).
  Literals and PICTURE strings are left alone."
  [text]
  (if (re-find #"DECIMAL-POINT\s+(?:IS\s+)?COMMA" text)
    (str/replace text comma-literal (fn [[m int-part frac]] (if frac (str int-part "." frac) m)))
    text))

(def ^:dynamic *chunk-chars*
  "instaparse keeps a few KB per character of its input until the parse ends, so long runs of data
  entries and procedure code are parsed in chunks of about this many characters; nil parses whole."
  2000)

(defn- units
  "[start end] of each period-terminated piece of text: a period followed by whitespace (or the end)
  outside literals and EXEC SQL blocks ends one, as it ends a data entry or a sentence. Literals end
  at the line's end."
  [^String text]
  (let [n (count text)
        sql-block (re-matcher #"\GEXEC\s+SQL(?![A-Z0-9-])(?s:.*?)END-EXEC(?![A-Z0-9-])" text)]
    (loop [i 0, start 0, quote nil, acc (transient [])]
      (if (>= i n)
        (persistent! (cond-> acc (not (str/blank? (subs text start n))) (conj! [start n])))
        (let [c (.charAt text i)]
          (cond
            (= c \newline) (recur (inc i) start nil acc)
            quote (recur (inc i) start (when-not (= c quote) quote) acc)
            (or (= c \") (= c \')) (recur (inc i) start c acc)
            (and (= c \E) (or (zero? i) (not (re-matches #"[A-Z0-9-]" (str (.charAt text (dec i))))))
                 (.find sql-block i))
            (recur (.end sql-block) start nil acc)
            (and (= c \.) (or (= (inc i) n) (Character/isWhitespace (.charAt text (inc i)))))
            (recur (inc i) (inc i) nil (conj! acc [start (inc i)]))
            :else (recur (inc i) start nil acc)))))))

(defn- classify
  "Each unit as [kind start end]: :entry (a data entry), :proc (procedure code outside DECLARATIVES)
  or :frame (everything else, which the whole-program grammar parses)."
  [^String text us]
  (loop [[[s e :as u] & more] us, state :other, acc []]
    (if-not u
      acc
      (let [t (str/triml (subs text s e))
            starts? #(re-find % t)
            [kind state'] (cond
                            (starts? #"^(?:IDENTIFICATION|ID)\s+DIVISION(?![A-Z0-9-])") [:frame :other]
                            (starts? #"^END\s+PROGRAM(?![A-Z0-9-])") [:frame :other]
                            (starts? #"^DATA\s+DIVISION(?![A-Z0-9-])") [:frame :data]
                            (starts? #"^PROCEDURE\s+DIVISION(?![A-Z0-9-])") [:frame :proc]
                            (and (= state :proc) (starts? #"^DECLARATIVES(?![A-Z0-9-])")) [:frame :decl]
                            (and (= state :decl) (starts? #"^END\s+DECLARATIVES(?![A-Z0-9-])")) [:frame :proc]
                            (and (= state :data) (starts? #"^(?:[0-9]{1,2}(?![0-9A-Z-])|EXEC\s+SQL(?![A-Z0-9-]))")) [:entry :data]
                            (= state :proc) [:proc :proc]
                            :else [:frame state])]
        (recur more state' (conj acc [kind s e]))))))

(defn- chunks
  "Runs of :entry or :proc units, cut into pieces of about limit characters: [kind start end]."
  [classified limit]
  (->> (partition-by first classified)
       (remove #(= :frame (ffirst %)))
       (mapcat (fn [run]
                 (loop [[[k s e :as u] & more] run, cur nil, acc []]
                   (cond
                     (nil? u) (cond-> acc cur (conj cur))
                     (nil? cur) (recur more [k s e] acc)
                     (>= (- (nth cur 2) (nth cur 1)) limit) (recur more [k s e] (conj acc cur))
                     :else (recur more (assoc cur 2 e) acc)))))))

(defn- blank-out
  "text with each chunk's characters turned to spaces (newlines kept), so positions do not move."
  [^String text cs]
  (let [sb (StringBuilder. text)]
    (doseq [[_ s e] cs, i (range s e)]
      (when-not (= \newline (.charAt sb (int i))) (.setCharAt sb (int i) \space)))
    (str sb)))

(defn- shift
  "The tree with every node's span moved by offset."
  [node offset]
  (if (vector? node)
    (let [m (meta node)]
      (with-meta (into [(first node)] (map #(shift % offset)) (rest node))
        (cond-> m
          (:instaparse.gll/start-index m) (-> (update :instaparse.gll/start-index + offset)
                                              (update :instaparse.gll/end-index + offset)))))
    node))

(defn- line-starts [^String text]
  (into [0] (keep-indexed (fn [i c] (when (= c \newline) (inc i)))) text))

(defn- failure-at
  "A failure in a chunk, as instaparse would give it for the whole text: past the chunk's end it
  points at the next token, not at the end of the program."
  [^String text starts offset chunk-end failure]
  (let [i (+ offset (:index failure))
        i (if (>= i chunk-end)
            (or (some #(when-not (Character/isWhitespace (.charAt text (int %))) %) (range i (count text)))
                i)
            i)
        line (loop [lo 0 hi (dec (count starts))]
               (if (>= lo hi) lo (let [mid (quot (+ lo hi 1) 2)] (if (<= (starts mid) i) (recur mid hi) (recur lo (dec mid))))))
        line-end (or (str/index-of text "\n" (starts line)) (count text))]
    (assoc (gll/->Failure i (:reason failure))
           :line (inc line) :column (inc (- i (starts line))) :text (subs text (starts line) line-end))))

(defn- attach
  "Adds a sentence, paragraph or section from a chunk to the procedure code before it, where the
  whole-program grammar would have put it."
  [items [tag :as x]]
  (let [last-item (peek items)
        lt (when (vector? last-item) (first last-item))
        into-last #(conj (pop items) (conj last-item %))]
    (case tag
      :section (conj items x)
      :paragraph (if (= :section lt) (into-last x) (conj items x))
      :sentence (cond
                  (= :paragraph lt) (into-last x)
                  (= :section lt) (let [inner (peek last-item)]
                                    (if (and (vector? inner) (= :paragraph (first inner)))
                                      (conj (pop items) (conj (pop last-item) (conj inner x)))
                                      (into-last x)))
                  :else (conj items x)))))

(def ^:private data-containers #{:fd :sd :storage-section :linkage-section})

(defn- splice
  "The frame's tree with each chunk's parsed nodes put in the last container starting before it:
  data entries into their FD, SD or section, procedure code into its PROCEDURE DIVISION. A span
  takes in the whitespace before it, here the blanked chunks too, so a container starts at its first
  word in the blanked text."
  [frame ^String blanked parsed]
  (let [nodes (filter vector? (tree-seq vector? rest frame))
        start (fn [node] (when-let [[i] (insta/span node)]
                           (loop [i i] (if (and (< i (count blanked)) (Character/isWhitespace (.charAt blanked (int i)))) (recur (inc i)) i))))
        starts-of (fn [tags] (sort (keep #(when (tags (first %)) (start %)) nodes)))
        data-starts (starts-of data-containers)
        proc-starts (starts-of #{:proc-division})
        owner (fn [ss s] (last (take-while #(<= % s) ss)))
        by-owner (reduce (fn [m [kind s kids]]
                           (let [o (owner (if (= kind :entry) data-starts proc-starts) s)]
                             (when-not o (throw (ex-info "chunk without a container" {:start s})))
                             (update m o (fnil into []) kids)))
                         {} parsed)]
    (letfn [(walk [node]
              (if (vector? node)
                (let [kids (map walk (rest node))
                      extra (when (or (data-containers (first node)) (= :proc-division (first node)))
                              (by-owner (start node)))
                      kids (if (= :proc-division (first node))
                             (reduce attach (vec kids) extra)
                             (into (vec kids) extra))]
                  (with-meta (into [(first node)] kids) (meta node)))
                node))]
      (walk frame))))

(defn- parse-chunked
  "The tree insta/parse would give for text, or a failure positioned in text."
  [^String text limit]
  (let [cs (chunks (classify text (units text)) limit)
        blanked (blank-out text cs)
        frame (insta/parse @parser blanked)
        ;; the first failure is the one to report, so after a failing frame only earlier chunks are parsed
        cs (if (insta/failure? frame) (take-while #(< (second %) (:index frame)) cs) cs)
        starts (line-starts text)]
    (loop [[[kind s e] & more :as todo] cs, parsed []]
      (cond
        (empty? todo) (if (insta/failure? frame) frame (splice frame blanked parsed))
        :else (let [r (insta/parse @parser (subs text s e) :start (if (= kind :entry) :entries :proc-part))]
                (if (insta/failure? r)
                  (failure-at text starts s e r)
                  (recur more (conj parsed [kind s (rest (shift r s))]))))))))

(defn parse-text
  "Parses preprocessed text: in chunks unless *chunk-chars* is nil."
  [text]
  (if *chunk-chars*
    (parse-chunked text *chunk-chars*)
    (insta/parse @parser text)))

(defn parse
  "Parses COBOL source into {:tree .. :text .. :origins .. :warnings ..}. opts as for preprocess-source."
  ([src] (parse src {}))
  ([src opts]
   (let [{:keys [text origins warnings]} (preprocess-source src opts)
         tree (parse-text (decimal-comma-literals text))]
     (when (insta/failure? tree)
       (let [origin (get origins (dec (:line tree)))]
         (throw (ex-info (failure-message tree)
                         {:type :parse-error :origin origin :warnings warnings}))))
     {:tree tree :text text :origins origins :warnings warnings})))
