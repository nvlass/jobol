(ns jobol.preprocess
  (:require [clojure.java.io :as io]
            [clojure.string :as str]))

(def ^:private debug-mark
  "Starts a debugging line (D in column 7). COPY REPLACING and REPLACE match text across debugging
  lines; once they are done, the lines are blanked, as there is no WITH DEBUGGING MODE."
  \u0001)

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

(defn- fixed-format?
  "No >>SOURCE FREE, every line has an indicator in column 7, and most have digits or spaces in the
  sequence area (which may hold any characters)."
  [lines]
  (let [code (remove str/blank? lines)]
    (and (not-any? #(re-find #"(?i)>>\s*SOURCE\s+(FORMAT\s+)?(IS\s+)?FREE" %) lines)
         (every? #(re-matches #"(?s).{0,6}|.{6}[ *\-/dD$].*" %) code)
         (>= (* 2 (count (filter #(re-matches #"[0-9 ]{6}([ *\-/dD$].*)?" %) code))) (count code)))))

(defn- expand-tabs
  "Tab stops every width columns."
  [width ^String l]
  (if (neg? (.indexOf l "\t"))
    l
    (let [sb (StringBuilder.)]
      (doseq [c l]
        (if (= c \tab)
          (loop [] (.append sb \space) (when (pos? (mod (.length sb) width)) (recur)))
          (.append sb c)))
      (str sb))))

(defn- fixed-line [l]
  (let [l (if (> (count l) 72) (subs l 0 72) l)]
    (if (< (count l) 7)
      [:code ""]
      (case (.charAt ^String l 6)
        (\* \/) [:comment]
        (\D \d) [:debug (subs l 7)]
        \- (let [t (str/triml (subs l 7))] [:cont t (- 65 (- (count (subs l 7)) (count t)))])
        [:code (subs l 7)]))))

(defn- unclosed-literal-warning [lines idx]
  (let [n (count (nth lines idx))]
    {:line (inc idx)
     :message (str "literal is not closed by column 72"
                   (when (> n 72) (str " (the line is " n " columns long)"))
                   "; split it with a '-' continuation line")}))

(defn- process-fixed
  "Returns [lines warnings]; warns about literals left open at column 72 with no continuation."
  [lines]
  (let [lines (vec lines)]
    ;; prev-idx: the last line with code; continuation lines (and comments between them) leave empty
    ;; lines behind. width: how far column 72 of the last physical line is into that line's text.
    (loop [i 0, out [], prev-idx -1, width 65, open-quote nil, open-at nil, warnings []]
      (if (= i (count lines))
        [out (cond-> warnings open-quote (conj (unclosed-literal-warning lines open-at)))]
        (let [[kind text cont-width] (fixed-line (nth lines i))
              dangling (and open-quote (= kind :code))
              warnings (cond-> warnings dangling (conj (unclosed-literal-warning lines open-at)))]
          (case kind
            :comment (recur (inc i) (conj out "") prev-idx width open-quote open-at warnings)
            :debug (recur (inc i) (conj out (str debug-mark (first (normalize-line text)))) prev-idx width open-quote open-at warnings)
            :code (let [[t q] (normalize-line text)]
                    (recur (inc i) (conj out t) (count out) 65 q (when q i) warnings))
            :cont (let [prev (get out prev-idx "")
                        ;; a continued literal runs to column 72; the continuation resumes after its quote
                        ;; a literal closed exactly at column 72, continued with a quote: the two quotes
                        ;; are a doubled quote split across the lines, and the literal goes on
                        split-quote (and (nil? open-quote) (= (count prev) width) (seq text)
                                         (#{\" \'} (first text)) (= (last prev) (first text)))
                        [joined width] (if (or split-quote (and open-quote (seq text) (= (first text) open-quote)))
                                         [(str (format (str "%-" width "s") prev) (subs text 1)) (+ width cont-width -1)]
                                         (let [p (str/trimr prev)] [(str p text) (+ (count p) cont-width)]))
                        [t q] (normalize-line joined)]
                    (recur (inc i) (conj (assoc out prev-idx t) "") prev-idx width q (when q i) warnings))))))))

(defn- column-warnings
  "Text past column 72 is ignored in fixed format. Columns 73-80 are the identification area, so text
  there is only flagged when the file does not use card-style sequence numbers in columns 1-6."
  [lines]
  (let [card-style (some #(re-matches #"[0-9]{6}.*" %) lines)]
    (keep-indexed
     (fn [i ^String l]
       (when (and (> (count l) 72) (not (#{\* \/} (.charAt l 6))))
         (let [area (str/trim (subs l 72 (min 80 (count l))))
               beyond (if (> (count l) 80) (str/trim (subs l 80)) "")]
           (cond
             (seq beyond) {:line (inc i) :message (str "text after column 80 is ignored: \"" (str/trim (subs l 72)) "\"")}
             (and (seq area) (not card-style)) {:line (inc i) :message (str "text after column 72 is ignored: \"" area "\"")}))))
     lines)))

(defn- process-free [lines]
  (mapv (fn [l]
          (if (re-find #"^\s*>>" l) "" (first (normalize-line l))))
        lines))

(defn- normalize-source
  "Returns {:lines [...] :warnings [{:line :message}]}, one output line per source line: comments
  removed, keywords uppercased. format is :fixed, :free or :auto; tabs stop every tab-width columns."
  [src {:keys [format tab-width]}]
  (let [lines (mapv (partial expand-tabs tab-width) (str/split-lines src))]
    (if (case format :fixed true :free false (fixed-format? lines))
      (let [[out literal-warnings] (process-fixed lines)]
        {:lines out :warnings (sort-by :line (concat (column-warnings lines) literal-warnings))})
      {:lines (process-free lines) :warnings []})))

;; ---------------------------------------------------------------- COPY

(defn- fail [origin msg]
  (throw (ex-info msg {:type :preprocess-error :origin origin})))

(def ^:private literal-re "\"(?:[^\"]|\"\")*\"|'(?:[^']|'')*'")
(def ^:private copy-re
  (re-pattern (str "(?s)(" literal-re ")"
                   "|(?<![A-Z0-9-])EXEC\\s+SQL\\s+INCLUDE\\s+([A-Z0-9][A-Z0-9-]*|" literal-re ")\\s+END-EXEC(?![A-Z0-9-])(?:\\s*\\.(?=\\s|$))?"
                   "|(?<![A-Z0-9-])COPY(?![A-Z0-9-])")))

(def ^:private sqlca
  "What EXEC SQL INCLUDE SQLCA brings in when there is no SQLCA copybook: DB2's layout."
  (str/join "\n" (map #(str "       " %)
                      ["01 SQLCA."
                       "   05 SQLCAID  PIC X(8) VALUE \"SQLCA\"."
                       "   05 SQLCABC  PIC S9(9) COMP-5 VALUE 136."
                       "   05 SQLCODE  PIC S9(9) COMP-5."
                       "   05 SQLERRM."
                       "      49 SQLERRML PIC S9(4) COMP-5."
                       "      49 SQLERRMC PIC X(70)."
                       "   05 SQLERRP  PIC X(8)."
                       "   05 SQLERRD  PIC S9(9) COMP-5 OCCURS 6 TIMES."
                       "   05 SQLWARN."
                       "      10 SQLWARN0 PIC X. 10 SQLWARN1 PIC X. 10 SQLWARN2 PIC X."
                       "      10 SQLWARN3 PIC X. 10 SQLWARN4 PIC X. 10 SQLWARN5 PIC X."
                       "      10 SQLWARN6 PIC X. 10 SQLWARN7 PIC X."
                       "   05 SQLEXT."
                       "      10 SQLWARN8 PIC X. 10 SQLWARN9 PIC X. 10 SQLWARNA PIC X."
                       "      10 SQLSTATE PIC X(5)."])))
(def ^:private token-re (re-pattern (str "(?s)\\G\\s*(==.*?==|" literal-re "|[+-]?[0-9]*\\.[0-9]+|\\.(?=\\s|$)|[^\\s.]+)")))

(defn- next-token [^String s pos origin]
  (let [m (re-matcher token-re s)]
    (if (.find m (int pos))
      [(.group m 1) (.end m)]
      (fail origin "Unterminated COPY statement (missing period?)"))))

(defn- literal? [t] (or (str/starts-with? t "\"") (str/starts-with? t "'")))

(defn- operand-text [t]
  (if (str/starts-with? t "==")
    (-> (subs t 2 (- (count t) 2))
        (str/replace (re-pattern (str "(" literal-re ")|[,;](?=\\s|$)")) (fn [[_ lit]] (or lit " ")))
        (str/replace #"\s+" " ")
        str/trim)
    t))

(defn- next-operand
  "A REPLACING operand: pseudo-text, a literal, or a word with any OF/IN qualifiers and subscripts."
  [s pos origin]
  (let [[t pos] (next-token s pos origin)
        parens #(- (count (filter #{\(} %)) (count (filter #{\)} %)))]
    (if (or (= t ".") (str/starts-with? t "==") (literal? t))
      [t pos]
      (loop [words [t], pos pos, depth (parens t)]
        (let [[n pos'] (next-token s pos origin)]
          (cond
            (pos? depth) (recur (conj words n) pos' (+ depth (parens n)))
            (#{"OF" "IN"} n) (let [[q pos''] (next-token s pos' origin)]
                               (recur (conj words n q) pos'' (parens q)))
            (str/starts-with? n "(") (recur (conj words n) pos' (parens n))
            :else [(str/join " " words) pos]))))))

(defn- parse-replacing [s pos origin]
  (loop [pos pos, acc []]
    (let [pos0 pos
          [t pos] (next-token s pos origin)]
      (if (= t ".")
        [acc pos]
        (let [[mode [from pos]] (if (#{"LEADING" "TRAILING"} t)
                                  [(keyword (str/lower-case t)) (next-operand s pos origin)]
                                  [:whole (next-operand s pos0 origin)])
              [by pos] (next-token s pos origin)
              [to pos] (next-operand s pos origin)]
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

(def ^:private extensions ["" ".cpy" ".CPY" ".cbl" ".CBL" ".cob" ".COB" ".dcl" ".DCL"])

(defn- find-copybook
  "COPY name [IN lib]: name.ext in the copybook dirs, or in the dirs given for lib (by name, any case)
  or else its subdirectory lib of a copybook dir. A literal name is tried as it is first."
  [{:keys [name lib sqlca?]} dirs libs origin]
  (let [unquote #(if (literal? %) (subs % 1 (dec (count %))) %)
        names (distinct (if (literal? name)
                          [(unquote name) (str/lower-case (unquote name)) (str/upper-case (unquote name))]
                          [(str/lower-case name) name]))
        lib-dirs (when lib (some (fn [[k v]] (when (.equalsIgnoreCase (str k) (unquote lib)) v)) libs))
        subdirs (if (and lib (not lib-dirs)) (distinct [(str/lower-case (unquote lib)) (unquote lib)]) [nil])
        candidates (for [d (or lib-dirs dirs), l subdirs, n names, ext extensions]
                     (io/file d (or l "") (str n ext)))]
    (or (first (filter #(.isFile ^java.io.File %) candidates))
        (when sqlca? :sqlca)
        (fail origin (str "Copybook " (unquote name) " not found in " (str/join ", " (distinct dirs)))))))

(defn- replacement-pattern [{:keys [mode from]}]
  (let [word-char? #(re-matches #"[A-Z0-9-]" (str %))
        body (str/join "(?:[\\s\u0001]|[,;](?=\\s))+" (map #(java.util.regex.Pattern/quote %) (str/split from #" ")))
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
                include (.group m 2)
                stmt (if include
                       {:name include :replacing [] :end (.end m) :sqlca? (= "SQLCA" include)}
                       (parse-copy s (.end m) origin))
                f (find-copybook stmt (cons (:dir origin) dirs) (:libs opts) origin)
                path (if (= :sqlca f) "SQLCA" (.getCanonicalPath ^java.io.File f))
                _ (when (some #{path} stack) (fail origin (str "Recursive COPY of " path)))
                book (if (= :sqlca f) (normalize-source sqlca {:format :fixed :tab-width 8}) (normalize-source (slurp f) (:source opts)))
                _ (swap! (:warnings opts) into (map #(assoc % :file (str f)) (:warnings book)))
                book-lines (map-indexed (fn [i t] [t {:file (if (= :sqlca f) "SQLCA" (str f))
                                                      :dir (if (= :sqlca f) (:dir origin) (.getParent ^java.io.File f))
                                                      :line (inc i)
                                                      :main-line (:main-line origin)}])
                                        (:lines book))
                expanded (expand (vec book-lines) opts (conj stack path))
                replaced (str/split (apply-replacing (str/join "\n" (map first expanded)) (:replacing stmt)) #"\n" -1)]
            (emit-segment cursor (.start m))
            (doseq [[t [_ o]] (map vector replaced expanded)] (conj! out [t o]))
            (recur (:end stmt) (:end stmt))))))
    (persistent! out)))

;; ---------------------------------------------------------------- REPLACE

(def ^:private replace-re (re-pattern (str "(?s)(" literal-re ")|(?<![A-Z0-9-])REPLACE(?![A-Z0-9-])")))

(defn- expect-period [s pos origin]
  (let [[t end] (next-token s pos origin)]
    (when (not= "." t) (fail origin (str "Expected a period to end REPLACE, got " t)))
    end))

(defn- parse-replace
  "Parses a REPLACE statement starting right after the REPLACE keyword."
  [s pos origin]
  (let [[t p] (next-token s pos origin)
        operands (fn [from]
                   (let [[reps end] (parse-replacing s from origin)]
                     (when (empty? reps) (fail origin "REPLACE needs at least one 'x BY y' pair"))
                     [reps end]))]
    (case t
      "OFF" {:action :off :end (expect-period s p origin)}
      "LAST" (let [[t2 p2] (next-token s p origin)]
               (when (not= "OFF" t2) (fail origin "Expected REPLACE LAST OFF"))
               {:action :pop :end (expect-period s p2 origin)})
      "ALSO" (let [[reps end] (operands p)] {:action :push :reps reps :end end})
      (let [[reps end] (operands pos)] {:action :set :reps reps :end end}))))

(defn- apply-replace-statements
  "Second pass over COPY-expanded text: REPLACE statements are blanked out (keeping newlines) and the
  active replacements, innermost REPLACE ALSO first, apply to the text that follows them."
  [^String text origins]
  (let [starts (line-starts text)
        m (re-matcher replace-re text)
        sb (StringBuilder.)
        replaced (fn [a b stack] (reduce apply-replacing (subs text a b) (rseq stack)))]
    (loop [cursor 0, pos 0, stack []]
      (if-not (.find m (int pos))
        (str (.append sb (replaced cursor (count text) stack)))
        (if (.group m 1)
          (recur cursor (.end m) stack)
          (let [origin (get origins (line-at starts (.start m)))
                {:keys [action reps end]} (parse-replace text (.end m) origin)]
            (.append sb (replaced cursor (.start m) stack))
            (.append sb (str/replace (subs text (.start m) end) #"[^\n]" " "))
            (recur end end (case action
                             :off []
                             :pop (if (seq stack) (pop stack) [])
                             :push (conj stack reps)
                             :set [reps]))))))))

(defn preprocess-source
  "Normalizes source, expands COPY, then applies REPLACE. Returns {:text .. :origins [{:file :line :main-line} ...]
  :warnings [{:file :line :message} ...]}, one origin per line of :text.
  opts: :file (path of the source, for COPY lookup), :copy-paths, :copy-libs ({LIB [dir ..]} for
  COPY .. IN LIB), :options (its :format)."
  ([src] (preprocess-source src {}))
  ([src {:keys [file copy-paths copy-libs options]}]
   (let [dir (if file (or (.getParent (io/file file)) ".") ".")
         env-dirs (some-> (System/getenv "COBCPY") (str/split (re-pattern java.io.File/pathSeparator)))
         source {:format (:format options :auto) :tab-width (:tab-width options 8)}
         main (normalize-source src source)
         warnings (atom (mapv #(assoc % :file file) (:warnings main)))
         lines (map-indexed (fn [i t] [t {:file file :dir dir :line (inc i) :main-line (inc i)}])
                            (:lines main))
         out (try
               (expand (vec lines)
                       {:dirs (concat copy-paths env-dirs) :libs copy-libs :source source :warnings warnings}
                       (if file [(.getCanonicalPath (io/file file))] []))
               (catch clojure.lang.ExceptionInfo e
                 (throw (ex-info (ex-message e) (assoc (ex-data e) :warnings @warnings) e))))
         origins (mapv (comp #(dissoc % :dir) second) out)
         text (try
                (apply-replace-statements (str/join "\n" (map first out)) origins)
                (catch clojure.lang.ExceptionInfo e
                  (throw (ex-info (ex-message e) (assoc (ex-data e) :warnings @warnings) e))))]
     {:text (str/replace text #"(?m)^\u0001[^\n]*" "")
      :origins origins
      :warnings @warnings})))

(defn preprocess
  "Returns the normalized source text, after COPY and REPLACE."
  [src]
  (:text (preprocess-source src)))
