(ns jobol.preprocess
  (:require [clojure.java.io :as io]
            [clojure.string :as str]))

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

(defn- normalize-source
  "One output line per source line: comments removed, keywords uppercased."
  [src]
  (let [lines (str/split-lines src)]
    (if (fixed-format? lines) (process-fixed lines) (process-free lines))))

;; ---------------------------------------------------------------- COPY

(defn- fail [origin msg]
  (throw (ex-info msg {:type :preprocess-error :origin origin})))

(def ^:private literal-re "\"(?:[^\"]|\"\")*\"|'(?:[^']|'')*'")
(def ^:private copy-re (re-pattern (str "(?s)(" literal-re ")|(?<![A-Z0-9-])COPY(?![A-Z0-9-])")))
(def ^:private token-re (re-pattern (str "(?s)\\G\\s*(==.*?==|" literal-re "|\\.(?=\\s|$)|[^\\s.]+)")))

(defn- next-token [^String s pos origin]
  (let [m (re-matcher token-re s)]
    (if (.find m (int pos))
      [(.group m 1) (.end m)]
      (fail origin "Unterminated COPY statement (missing period?)"))))

(defn- literal? [t] (or (str/starts-with? t "\"") (str/starts-with? t "'")))

(defn- operand-text [t]
  (if (str/starts-with? t "==")
    (str/trim (str/replace (subs t 2 (- (count t) 2)) #"\s+" " "))
    t))

(defn- parse-replacing [s pos origin]
  (loop [pos pos, acc []]
    (let [[t pos] (next-token s pos origin)]
      (if (= t ".")
        [acc pos]
        (let [[mode [from pos]] (if (#{"LEADING" "TRAILING"} t)
                                  [(keyword (str/lower-case t)) (next-token s pos origin)]
                                  [:whole [t pos]])
              [by pos] (next-token s pos origin)
              [to pos] (next-token s pos origin)]
          (when (not= "BY" by) (fail origin (str "COPY REPLACING: expected BY, got " by)))
          (recur pos (conj acc {:mode mode :from (operand-text from) :to (operand-text to)})))))))

(defn- parse-copy
  "Parses a COPY statement starting right after the COPY keyword."
  [s pos origin]
  (let [[name pos] (next-token s pos origin)
        [t pos'] (next-token s pos origin)
        [lib pos] (if (#{"OF" "IN"} t) (next-token s pos' origin) [nil pos])
        [t pos'] (next-token s pos origin)
        pos (if (= t "SUPPRESS") pos' pos)
        [t pos'] (next-token s pos origin)]
    (when (= "." name) (fail origin "COPY without a copybook name"))
    (cond
      (= t ".") {:name name :lib lib :replacing [] :end pos'}
      (= t "REPLACING") (let [[reps end] (parse-replacing s pos' origin)]
                          {:name name :lib lib :replacing reps :end end})
      :else (fail origin (str "Unexpected " t " in COPY statement")))))

(def ^:private extensions ["" ".cpy" ".CPY" ".cbl" ".CBL" ".cob" ".COB"])

(defn- find-copybook [{:keys [name lib]} dirs origin]
  (let [unquote #(if (literal? %) (subs % 1 (dec (count %))) %)
        literal-name (literal? name)
        names (distinct (if literal-name [(unquote name)] [(str/lower-case name) name]))
        libs (if lib (distinct [(str/lower-case (unquote lib)) (unquote lib)]) [nil])
        candidates (for [d dirs, l libs, n names, ext (if literal-name [""] extensions)]
                     (io/file d (or l "") (str n ext)))]
    (or (first (filter #(.isFile ^java.io.File %) candidates))
        (fail origin (str "Copybook " (unquote name) " not found in " (str/join ", " (distinct dirs)))))))

(defn- replacement-pattern [{:keys [mode from]}]
  (let [word-char? #(re-matches #"[A-Z0-9-]" (str %))
        body (str/join "\\s+" (map #(java.util.regex.Pattern/quote %) (str/split from #" ")))
        before (when (and (not= mode :trailing) (word-char? (first from))) "(?<![A-Z0-9-])")
        after (when (and (not= mode :leading) (word-char? (last from))) "(?![A-Z0-9-])")]
    (str before body after)))

(defn- apply-replacing
  "Applies REPLACING in one left-to-right pass; literals are only matched whole. Keeps the line count."
  [^String text reps]
  (if (empty? reps)
    text
    (let [m (re-matcher (re-pattern (str/join "|" (concat (map #(str "(" (replacement-pattern %) ")") reps)
                                                         [(str "(?:" literal-re ")")])))
                        text)
          sb (StringBuffer.)]
      (while (.find m)
        (let [i (first (filter #(.group m (int (inc %))) (range (count reps))))
              newlines (count (filter #{\newline} (.group m)))]
          (.appendReplacement m sb (java.util.regex.Matcher/quoteReplacement
                                    (if i
                                      (str (:to (nth reps i)) (apply str (repeat newlines "\n")))
                                      (.group m))))))
      (.appendTail m sb)
      (str sb))))

(defn- line-starts [^String s]
  (long-array (cons 0 (keep-indexed (fn [i c] (when (= c \newline) (inc i))) s))))

(defn- line-at [^longs starts pos]
  (let [i (java.util.Arrays/binarySearch starts (long pos))]
    (if (neg? i) (- (- i) 2) i)))

(defn- expand
  "lines: [[text origin] ...] -> same shape, with COPY statements replaced by copybook lines."
  [lines {:keys [dirs] :as opts} stack]
  (let [s (str/join "\n" (map first lines))
        starts (line-starts s)
        origin-at #(second (nth lines (line-at starts %)))
        out (transient [])
        emit-segment (fn [a b]
                       (let [l0 (line-at starts a)]
                         (doseq [[i piece] (map-indexed vector (str/split (subs s a b) #"\n" -1))]
                           (conj! out [piece (second (nth lines (+ l0 i)))]))))
        m (re-matcher copy-re s)]
    (loop [cursor 0, pos 0]
      (if-not (.find m (int pos))
        (emit-segment cursor (count s))
        (if (.group m 1)
          (recur cursor (.end m))
          (let [origin (origin-at (.start m))
                stmt (parse-copy s (.end m) origin)
                f (find-copybook stmt (cons (:dir origin) dirs) origin)
                path (.getCanonicalPath ^java.io.File f)
                _ (when (some #{path} stack) (fail origin (str "Recursive COPY of " (.getName ^java.io.File f))))
                book-lines (map-indexed (fn [i t] [t {:file (str f) :dir (.getParent f) :line (inc i)
                                                      :main-line (:main-line origin)}])
                                        (normalize-source (slurp f)))
                expanded (expand (vec book-lines) opts (conj stack path))
                replaced (str/split (apply-replacing (str/join "\n" (map first expanded)) (:replacing stmt)) #"\n" -1)]
            (emit-segment cursor (.start m))
            (doseq [[t [_ o]] (map vector replaced expanded)] (conj! out [t o]))
            (recur (:end stmt) (:end stmt))))))
    (persistent! out)))

(defn preprocess-source
  "Normalizes source and expands COPY. Returns {:text .. :origins [{:file :line :main-line} ...]}, one
  origin per line of :text. opts: :file (path of the source, for COPY lookup), :copy-paths."
  ([src] (preprocess-source src {}))
  ([src {:keys [file copy-paths]}]
   (let [dir (if file (or (.getParent (io/file file)) ".") ".")
         env-dirs (some-> (System/getenv "COBCPY") (str/split (re-pattern java.io.File/pathSeparator)))
         lines (map-indexed (fn [i t] [t {:file file :dir dir :line (inc i) :main-line (inc i)}])
                            (normalize-source src))
         out (expand (vec lines) {:dirs (concat copy-paths env-dirs)} (if file [(.getCanonicalPath (io/file file))] []))]
     {:text (str/join "\n" (map first out))
      :origins (mapv (comp #(dissoc % :dir) second) out)})))

(defn preprocess
  "Returns the normalized, COPY-expanded source text."
  [src]
  (:text (preprocess-source src)))
