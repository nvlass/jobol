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

(defn analyze
  "{:kind .. } for the text between EXEC SQL and END-EXEC: :whenever, :declare-section, :commit,
  :rollback, :unsupported (with :what), or :exec (with :sql, :in and :out)."
  [text]
  (let [text (str/trim text)
        words (str/split text #"\s+" 3)
        first-word (first words)]
    (cond
      (= "WHENEVER" first-word) (whenever text)
      (re-find #"^(?:BEGIN|END)\s+DECLARE\s+SECTION$" text) {:kind :declare-section}
      (re-find #"^DECLARE\s+\S+\s+TABLE\b" text) {:kind :declare-section}
      (re-find #"^COMMIT(?:\s+WORK)?$" text) {:kind :commit}
      (re-find #"^ROLLBACK(?:\s+WORK)?$" text) {:kind :rollback}
      (#{"DECLARE" "OPEN" "FETCH" "CLOSE" "CONNECT" "PREPARE" "EXECUTE" "DESCRIBE" "INCLUDE" "ALLOCATE"
         "ASSOCIATE" "FREE"} first-word)
      {:kind :unsupported :what (str "EXEC SQL " first-word)}
      :else (assoc (markers text) :kind :exec))))
