(ns jobol.parse-bench
  "Parse time and memory, and a check that chunked parsing changes nothing; inputs come from the NIST
  sources (run clojure -M:nist once first). clojure -M:parse-bench [synthetic|real|optimize|check] [whole]"
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [instaparse.core :as insta]
            [jobol.ast :as ast]
            [jobol.parser :as parser]
            [jobol.preprocess :refer [preprocess-source]])
  (:import (java.lang.management ManagementFactory MemoryPoolMXBean MemoryType)))

(def ^:private src-dir (io/file "target/nist/src"))

(defn- heap-pools [] (filter #(= MemoryType/HEAP (.getType ^MemoryPoolMXBean %)) (ManagementFactory/getMemoryPoolMXBeans)))

(defn- old-gen [] (first (filter #(re-find #"Old|Tenured" (.getName ^MemoryPoolMXBean %)) (heap-pools))))

(defn- used [] (let [rt (Runtime/getRuntime)] (- (.totalMemory rt) (.freeMemory rt))))

(defn- mb [b] (quot b (* 1024 1024)))

(defn measure
  "Runs f; :ms, :peak-mb (largest heap in use, sampled) and :old-mb (largest old generation, which is
  roughly what the parse keeps alive), both above the heap in use before."
  [f]
  (System/gc) (System/gc)
  (let [base (used)
        og ^MemoryPoolMXBean (old-gen)
        og-base (.getUsed (.getUsage og))
        peak (atom base)
        sampler (doto (Thread. #(while (not (Thread/interrupted))
                                  (swap! peak max (used))
                                  (try (Thread/sleep 2) (catch InterruptedException _ (.interrupt (Thread/currentThread))))))
                  (.setDaemon true) (.start))
        _ (.resetPeakUsage og)
        t0 (System/nanoTime)
        result (try (f) (catch OutOfMemoryError _ :oom))
        ms (quot (- (System/nanoTime) t0) 1000000)]
    (.interrupt sampler) (.join sampler)
    {:ms ms :peak-mb (mb (- @peak base)) :old-mb (mb (- (.getUsed (.getPeakUsage og)) og-base))
     :result result}))

(defn- lines-of [name] (str/split-lines (slurp (io/file src-dir (str name ".CBL")))))

(defn- index-of [lines re] (first (keep-indexed #(when (re-find re %2) %1) lines)))

(defn- take-sentences
  "At least n lines of xs, repeated as needed, ending at a line whose code ends with a period."
  [n xs]
  (let [[a b] (split-at n (cycle xs))]
    (concat a (let [[c d] (split-with #(not (str/ends-with? (str/trimr (subs (format "%-72s" %) 0 72)) ".")) b)]
                (concat c (take 1 d))))))

(defn- proc-heavy
  "NC105A with its procedure division repeated until the program has about n lines."
  [n]
  (let [ls (lines-of "NC105A")
        p (inc (index-of ls #"^.{6} PROCEDURE DIVISION"))
        [head body] (split-at p ls)]
    (str/join "\n" (concat head (take-sentences (max 0 (- n p)) body)))))

(defn- data-heavy
  "NC105A with its WORKING-STORAGE entries repeated until about n lines, and a one-line procedure."
  [n]
  (let [ls (lines-of "NC105A")
        w (inc (index-of ls #"^.{6} WORKING-STORAGE SECTION"))
        p (index-of ls #"^.{6} PROCEDURE DIVISION")
        ws (drop-while #(not (re-find #"^.{6} 01" %)) (subvec (vec ls) w p))]
    (str/join "\n" (concat (take w ls) (take-sentences (max 0 (- n w 3)) ws)
                           [(format "%-72s" "000000 PROCEDURE DIVISION.") (format "%-72s" "000000     STOP RUN.")]))))

(defn- row [label lines {:keys [ms peak-mb old-mb result]}]
  (println (format "%-26s %7d %9d %9d %9d %8.1f  %s" label lines ms peak-mb old-mb
                   (if (pos? lines) (/ (double old-mb) (/ lines 1000.0)) 0.0)
                   (cond (= :oom result) "OUT OF MEMORY" (insta/failure? result) "PARSE FAILED" :else ""))))

(defn- header [] (println (format "%-26s %7s %9s %9s %9s %8s" "input" "lines" "ms" "peak MB" "old MB" "old/kl")))

(defn- parse-text [text & opts]
  (if (seq opts) (apply insta/parse @parser/parser text opts) (parser/parse-text text)))

(defn synthetic []
  (header)
  (doseq [[label gen] [["procedure" proc-heavy] ["data" data-heavy]]
          n [1500 3000 6000 12000]]
    (let [src (gen n)
          {:keys [text]} (preprocess-source src {})
          lines (count (str/split-lines src))]
      (row (str label " " n) lines (measure #(parse-text text))))))

(defn real []
  (header)
  (let [rows (doall (for [f (sort (.listFiles src-dir)) :when (str/ends-with? (.getName f) ".CBL")
                          :let [src (slurp f)
                                text (try (:text (preprocess-source src {:copy-paths ["target/nist/lib"]})) (catch Exception _ nil))]
                          :when text]
                      [(str/replace (.getName f) ".CBL" "") (count (str/split-lines src)) (measure #(parse-text text))]))]
    (doseq [[n l m] (take 12 (sort-by (comp - :old-mb #(nth % 2)) rows))] (row n l m))
    (let [tot (fn [k] (reduce + (map (comp k #(nth % 2)) rows)))
          lines (reduce + (map second rows))]
      (println (format "all %d programs: %d lines, %d ms, %.1f old MB per 1000 lines on average"
                       (count rows) lines (tot :ms) (/ (double (tot :old-mb)) (/ lines 1000.0)))))))

(defn optimize []
  (header)
  (doseq [n [3000 6000]
          [label opts] [["default" []] [":optimize :memory" [:optimize :memory]]]]
    (let [{:keys [text]} (preprocess-source (proc-heavy n) {})
          m (measure #(apply parse-text text opts))
          same (when-not (keyword? (:result m)) (= (:result m) (parse-text text)))]
      (row (str label " " n) n m)
      (println "   same tree as the default parse:" same))))

(defn- same-parse?
  "nil when the chunked parse (at chunk-chars) gives the tree and the AST the whole parse does, else why not."
  [text origins chunk-chars]
  (let [whole (binding [parser/*chunk-chars* nil] (parser/parse-text text))
        chunked (binding [parser/*chunk-chars* chunk-chars] (parser/parse-text text))]
    (cond
      (insta/failure? whole) (when-not (and (insta/failure? chunked) (= (:index whole) (:index chunked)))
                               (str "whole parse fails at " (:index whole) ", chunked " (if (insta/failure? chunked) (str "at " (:index chunked)) "succeeds")))
      (insta/failure? chunked) (str "chunked parse fails: line " (:line chunked) " " (:text chunked))
      (not= whole chunked) "different trees"
      (not= (ast/build whole text origins) (ast/build chunked text origins)) "different ASTs")))

(defn check []
  (let [files (concat (filter #(str/ends-with? (.getName %) ".cbl") (.listFiles (io/file "examples")))
                      (filter #(str/ends-with? (.getName %) ".CBL") (.listFiles src-dir)))
        bad (doall (for [f (sort files)
                         :let [{:keys [text origins]} (try (preprocess-source (slurp f) {:file (str f) :copy-paths ["target/nist/lib"]})
                                                           (catch Exception _ nil))]
                         :when text
                         n [1 parser/*chunk-chars*]
                         :let [why (same-parse? (#'parser/decimal-comma-literals text) origins n)]
                         :when why]
                     (do (println (.getName f) "chunks of" n ":" why) f)))]
    (println (count files) "files," (count (distinct bad)) "differ")))

(defn -main [& [what mode]]
  (parser/parse "       IDENTIFICATION DIVISION.\n       PROGRAM-ID. W.\n       PROCEDURE DIVISION.\n           STOP RUN.\n")
  (binding [parser/*chunk-chars* (when-not (= "whole" mode) parser/*chunk-chars*)]
    (case (or what "synthetic")
      "synthetic" (synthetic)
      "real" (real)
      "optimize" (optimize)
      "check" (check)))
  (shutdown-agents))
