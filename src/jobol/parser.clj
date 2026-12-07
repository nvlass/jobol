(ns jobol.parser
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [instaparse.core :as insta]
            [jobol.preprocess :refer [preprocess]]))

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
                  :auto-whitespace (insta/parser "ws = #'[\\s,;]+'"))))

(defn- failure-message [failure]
  (-> (with-out-str (print failure))
      (str/replace (str "#\"" (:word @grammar) "\"") "<name>")
      (str/replace "#\"[\\s,;]+\"\n" "")
      (str/replace "(?![A-Z0-9-])" "")))

(defn parse
  "Parses COBOL source text into an instaparse tree. Returns [tree preprocessed-text]."
  [src]
  (let [text (preprocess src)
        tree (insta/parse @parser text)]
    (when (insta/failure? tree)
      (throw (ex-info (str "Parse error\n" (failure-message tree)) {:type :parse-error})))
    [tree text]))
