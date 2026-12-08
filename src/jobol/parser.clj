(ns jobol.parser
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [instaparse.core :as insta]
            [jobol.preprocess :refer [preprocess-source]]))

(def ^:private keyword-literal #"(?<!#)'([A-Z][A-Z0-9-]*)'")

(defn- word-regex [keywords]
  (str "(?!(?:" (str/join "|" (sort-by (comp - count) keywords)) ")(?![A-Z0-9-]))"
       "(?=[A-Z0-9-]*[A-Z])[A-Z0-9]+(?:-+[A-Z0-9]+)*"))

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
  #{"ALTER" "ENTRY" "GLOBAL" "EXTERNAL" "GENERATE"
    "INITIATE" "TERMINATE" "EXEC" "ALSO" "COMMON" "RECURSIVE" "SCREEN"})

(def ^:private statement-verbs
  #{"ACCEPT" "ADD" "CALL" "CANCEL" "CLOSE" "COMPUTE" "CONTINUE" "DELETE" "DISPLAY" "DIVIDE" "EVALUATE"
    "EXIT" "GO" "GOBACK" "IF" "INITIALIZE" "INSPECT" "MERGE" "MOVE" "MULTIPLY" "NEXT" "OPEN" "PERFORM"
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

(defn parse
  "Parses COBOL source into {:tree .. :text .. :origins .. :warnings ..}. opts as for preprocess-source."
  ([src] (parse src {}))
  ([src opts]
   (let [{:keys [text origins warnings]} (preprocess-source src opts)
         tree (insta/parse @parser (decimal-comma-literals text))]
     (when (insta/failure? tree)
       (let [origin (get origins (dec (:line tree)))]
         (throw (ex-info (failure-message tree)
                         {:type :parse-error :origin origin :warnings warnings}))))
     {:tree tree :text text :origins origins :warnings warnings})))
