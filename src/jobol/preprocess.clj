(ns jobol.preprocess
  (:require [clojure.string :as str]))

(defn- normalize-line
  "Uppercases outside literals and drops a trailing *> comment. Returns [text open-quote-char]."
  [^String s]
  (let [sb (StringBuilder.)
        n (count s)]
    (loop [i 0, q nil]
      (if (>= i n)
        [(str sb) q]
        (let [c (.charAt s i)]
          (cond
            q (do (.append sb c) (recur (inc i) (when-not (= c q) q)))
            (or (= c \") (= c \')) (do (.append sb c) (recur (inc i) c))
            (and (= c \*) (< (inc i) n) (= \> (.charAt s (inc i)))) [(str sb) nil]
            :else (do (.append sb (Character/toUpperCase c)) (recur (inc i) nil))))))))

(defn- fixed-format? [lines]
  (and (not-any? #(re-find #"(?i)>>\s*SOURCE\s+(FORMAT\s+)?(IS\s+)?FREE" %) lines)
       (every? (fn [l] (or (str/blank? l)
                           (re-matches #"[0-9 ]{6}([ *\-/dD$].*)?" l)))
               lines)))

(defn- fixed-line [l]
  (let [l (if (> (count l) 72) (subs l 0 72) l)]
    (if (< (count l) 7)
      [:code ""]
      (case (.charAt ^String l 6)
        (\* \/ \D \d) [:comment]
        \- [:cont (str/triml (subs l 7))]
        [:code (subs l 7)]))))

(defn- process-fixed [lines]
  (loop [[l & more] lines, out [], open-quote nil]
    (if (nil? l)
      out
      (let [[kind text] (fixed-line l)]
        (case kind
          :comment (recur more (conj out "") open-quote)
          :code (let [[t q] (normalize-line text)]
                  (recur more (conj out t) q))
          :cont (let [prev-idx (dec (count out))
                      prev (get out prev-idx "")
                      ;; a continued literal runs to column 72; the continuation resumes after its quote
                      joined (if (and open-quote (seq text) (= (first text) open-quote))
                               (str (format "%-65s" prev) (subs text 1))
                               (str (str/trimr prev) text))
                      [t q] (normalize-line joined)]
                  (recur more (conj (assoc out prev-idx t) "") q)))))))

(defn- process-free [lines]
  (mapv (fn [l]
          (if (re-find #"^\s*>>" l) "" (first (normalize-line l))))
        lines))

(defn preprocess
  "Returns source text with comments removed and keywords uppercased; line numbers are preserved."
  [src]
  (let [lines (str/split-lines src)]
    (str/join "\n" (if (fixed-format? lines) (process-fixed lines) (process-free lines)))))
