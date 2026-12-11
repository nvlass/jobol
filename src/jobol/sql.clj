(ns jobol.sql
  "The text of EXEC SQL ... END-EXEC: its kind, and its host variables replaced by ? markers."
  (:require [clojure.string :as str]))

(def ^:private host-var
  ;; :NAME or :GROUP.NAME, then an optional indicator: :IND or INDICATOR :IND
  (let [name "[A-Z](?:[A-Z0-9]|-(?=[A-Z0-9]))*(?:\\.[A-Z](?:[A-Z0-9]|-(?=[A-Z0-9]))*)*"]
    (re-pattern (str "\\s*(?<![:A-Z0-9_]):\\s*(" name ")(?:\\s*(?:INDICATOR\\s*)?:\\s*(" name "))?"))))

(def ^:private token
  (re-pattern (str "'(?:[^']|'')*'|\"(?:[^\"]|\"\")*\"|" host-var "|(?<![A-Z0-9_-])INTO(?![A-Z0-9_-])")))

(defn- ref-of
  "SQL qualifies a host variable as GROUP.NAME; COBOL as NAME OF GROUP."
  [s]
  (let [parts (str/split s #"\.")]
    {:t :ref :name (last parts) :quals (vec (reverse (butlast parts)))}))

(defn- host [name ind] (cond-> {:ref (ref-of name)} ind (assoc :ind (ref-of ind))))

(def marker
  "Stands for an input host variable in :sql; the compiler writes one ? per item it stands for."
  "\u0001")

(defn- markers
  "{:sql text with a marker for each input host variable :in [..] :out [..]}: the host variables
  after INTO (SELECT ... INTO :a, :b FROM) are outputs and leave the text."
  [text]
  (let [m (re-matcher token text)
        sb (StringBuilder.)]
    (loop [pos 0, in [], out []]
      (if-not (.find m pos)
        {:sql (str (.append sb (subs text pos))) :in in :out out}
        (let [t (.group m)]
          (.append sb (subs text pos (.start m)))
          (cond
            (.group m 1)
            (do (.append sb (if (Character/isWhitespace (.charAt t 0)) (str " " marker) marker))
                (recur (.end m) (conj in (host (.group m 1) (.group m 2))) out))

            (= "INTO" t)
            (let [list-m (re-matcher (re-pattern (str "\\G(?:" host-var ")(?:\\s*,(?:" host-var "))*")) text)]
              (if (.find list-m (.end m))
                (let [vars (re-seq host-var (.group list-m))]
                  (recur (.end list-m) in (into out (map (fn [[_ n i]] (host n i))) vars)))
                (do (.append sb t) (recur (.end m) in out))))

            :else (do (.append sb t) (recur (.end m) in out))))))))

(defn- whenever [text]
  (let [[_ c action target] (re-matches #"(?s)WHENEVER\s+(SQLERROR|SQLWARNING|NOT\s+FOUND)\s+(CONTINUE|GO\s*TO)\s*:?\s*([A-Z0-9][A-Z0-9-]*)?\s*" text)]
    (if c
      {:kind :whenever
       :cond (case (first c) \S (if (= "SQLERROR" c) :error :warning) \N :not-found)
       :goto (when-not (= "CONTINUE" action) target)}
      {:kind :unsupported :what (str "EXEC SQL " text)})))

(def ^:private sql-name "[A-Z][A-Z0-9_-]*")

(defn- declare-cursor [text]
  (when-let [[_ nm attrs hold select]
             (re-matches (re-pattern (str "(?s)DECLARE\\s+(" sql-name ")\\s+((?:(?:ASENSITIVE|INSENSITIVE|SENSITIVE|STATIC|"
                                          "DYNAMIC|NO|SCROLL)\\s+)*)CURSOR((?:\\s+WITH(?:OUT)?\\s+(?:HOLD|RETURN"
                                          "(?:\\s+TO\\s+(?:CALLER|CLIENT))?))*)\\s+FOR\\s+(.*)"))
                         text)]
    (if (re-find #"^(?:SELECT|WITH|VALUES)\b|^\(" select)
      (let [{:keys [sql in out]} (markers select)]
        (if (seq out)
          {:kind :unsupported :what "EXEC SQL DECLARE CURSOR with INTO"}
          {:kind :declare-cursor :name nm :sql sql :in in
           :hold (boolean (re-find #"WITH\s+HOLD" hold))
           :scroll (boolean (re-find #"(?<!NO\s)SCROLL" attrs))}))
      {:kind :unsupported :what (str "EXEC SQL DECLARE " nm " CURSOR FOR a prepared statement")})))

(defn- fetch [text]
  (when-let [[_ orientation how-far nm into]
             (re-matches (re-pattern (str "(?s)FETCH\\s+(?:(NEXT|PRIOR|FIRST|LAST|CURRENT|ABSOLUTE|RELATIVE)\\s+"
                                          "(?:(:\\s*" sql-name "|[+-]?[0-9]+)\\s+)?)?(?:FROM\\s+)?(" sql-name ")\\s+(INTO\\s+.*)"))
                         text)]
    (let [{:keys [sql out]} (markers into)
          step (when how-far
                 (if (str/starts-with? how-far ":")
                   (:ref (host (str/trim (subs how-far 1)) nil))
                   {:t :num :v how-far}))]
      (cond
        (or (not (str/blank? sql)) (empty? out)) nil
        (and (#{"ABSOLUTE" "RELATIVE"} orientation) (not step)) nil
        (and step (not (#{"ABSOLUTE" "RELATIVE"} orientation))) nil
        :else {:kind :fetch :name nm :orientation (keyword (str/lower-case (or orientation "NEXT")))
               :step step :out out}))))

(def ^:private table-name
  (let [part "(?:\"(?:[^\"]|\"\")+\"|[A-Z][A-Z0-9_$#@]*)"]
    (str part "(?:\\." part ")?")))

(defn- positioned
  "UPDATE table ... WHERE CURRENT OF c, DELETE FROM table WHERE CURRENT OF c: the statement without
  its WHERE clause, which the run time adds for the cursor's row."
  [text]
  (when-let [[_ stmt cursor] (re-matches (re-pattern (str "(?s)(.*?)\\s+WHERE\\s+CURRENT\\s+OF\\s+(" sql-name ")")) text)]
    (when-let [[_ verb table] (re-find (re-pattern (str "^(UPDATE|DELETE(?:\\s+FROM)?)\\s+(" table-name ")(?![A-Z0-9_$#@])")) stmt)]
      (let [{:keys [sql in out]} (markers stmt)]
        (when (empty? out)
          {:kind :positioned :cursor cursor :table table :sql sql :in in
           :delete (str/starts-with? verb "DELETE")})))))

(defn analyze
  "{:kind .. } for the text between EXEC SQL and END-EXEC: :whenever, :declare-section, :commit,
  :rollback, :declare-cursor, :open, :fetch, :close, :positioned, :unsupported (with :what), or :exec
  (with :sql, :in and :out)."
  [text]
  (let [text (str/trim text)
        words (str/split text #"\s+" 3)
        first-word (first words)
        bad {:kind :unsupported :what (str "EXEC SQL " text)}]
    (cond
      (= "WHENEVER" first-word) (whenever text)
      (re-find #"^(?:BEGIN|END)\s+DECLARE\s+SECTION$" text) {:kind :declare-section}
      (re-find #"^DECLARE\s+\S+\s+TABLE\b" text) {:kind :declare-section}
      (re-find #"^COMMIT(?:\s+WORK)?$" text) {:kind :commit}
      (re-find #"^ROLLBACK(?:\s+WORK)?$" text) {:kind :rollback}
      (re-find #"^DECLARE\s+\S+\s+(?:[A-Z]+\s+)*CURSOR\b" text) (or (declare-cursor text) bad)
      (= "OPEN" first-word) (if-let [[_ nm] (re-matches (re-pattern (str "OPEN\\s+(" sql-name ")")) text)]
                              {:kind :open :name nm}
                              {:kind :unsupported :what "EXEC SQL OPEN … USING"})
      (= "FETCH" first-word) (or (fetch text) bad)
      (= "CLOSE" first-word) (if-let [[_ nm] (re-matches (re-pattern (str "CLOSE\\s+(" sql-name ")")) text)]
                               {:kind :close :name nm}
                               bad)
      (re-find #"WHERE\s+CURRENT\s+OF\b" text) (or (positioned text) bad)
      (#{"DECLARE" "CONNECT" "PREPARE" "EXECUTE" "DESCRIBE" "INCLUDE" "ALLOCATE" "ASSOCIATE" "FREE"} first-word)
      {:kind :unsupported :what (str "EXEC SQL " first-word)}
      :else (assoc (markers text) :kind :exec))))
