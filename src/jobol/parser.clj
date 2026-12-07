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
                  :auto-whitespace (insta/parser "ws = #'[\\s,;]+'"))))

(defn- failure-message [failure]
  (-> (with-out-str (print failure))
      (str/replace (str "#\"" (:word @grammar) "\"") "<name>")
      (str/replace "#\"[\\s,;]+\"\n" "")
      (str/replace "(?![A-Z0-9-])" "")))

(defn parse
  "Parses COBOL source into {:tree .. :text .. :origins .. :warnings ..}. opts as for preprocess-source."
  ([src] (parse src {}))
  ([src opts]
   (let [{:keys [text origins warnings]} (preprocess-source src opts)
         tree (insta/parse @parser text)]
     (when (insta/failure? tree)
       (let [origin (get origins (dec (:line tree)))]
         (throw (ex-info (str/replace (failure-message tree) #"^Parse error at line \d+" "Parse error")
                         {:type :parse-error :origin origin :warnings warnings}))))
     {:tree tree :text text :origins origins :warnings warnings})))
