(ns jobol.nist
  "Runs the NIST COBOL-85 test suite (CCVS85) against jobol: clojure -M:nist [MODULE ...] [--save-baseline]"
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.pprint :refer [pprint]]
            [clojure.string :as str]
            [jobol.compiler :as c])
  (:import (java.io File)
           (java.util.concurrent TimeUnit)
           (jobol.rt Rt)))

(def ^:private suite-url "https://sourceforge.net/projects/gnucobol/files/nist/newcob.val.tar.gz/download")
(def ^:private root (.getAbsoluteFile (io/file "target/nist")))
(def ^:private baseline-file (io/file "nist/baseline.edn"))

(def ^:private core-modules ["NC" "SQ" "RL" "IX" "ST" "SM" "IC" "IF"])

(def ^:private library-names ["LIBA" "LIBB"])

;; Values for the suite's XXXXXnnn placeholders (the "X-cards" EXEC85 substitutes).
(def ^:private x-cards
  (merge
   (into {} (for [n (concat (range 1 31) [44 45 46 49 58 60 61 62 92])]
              [n (format "\"F%03d.DAT\"" n)]))
   {31 "\"PASSWORD1\"" 33 "\"PASSWORD2\""
    47 (first library-names) 48 (second library-names)
    51 "SWITCH-1" 52 "SWITCH-2"
    55 "\"REPORT.OUT\""
    56 "SYSOUT" 57 "SYSIN" 73 "C01"
    63 "\" $$()*+,-./0123456789;<=>ABCDEFGHIJKLMNOPQRSTUVWXYZ\""
    ;; ST144A: the native (ASCII) collating sequence in descending order, as the program's sample card
    64 "\"ZYXWVUTSRQPONMLKJIHGFEDCBA>=<;9876543210/.-,+*)($$ \""
    65 "1000" 67 "1000" 68 "1000"
    70 "STANDARD-1"
    74 "FILE-ID" 75 "\"F075.DAT\"" 86 "PIC X(8)"
    81 "\"#$&@!~^`\""
    82 "JOBOL" 83 "JOBOL"
    84 "STANDARD"
    90 "66" 91 "69"}))

;; ---------------------------------------------------------------- extraction

(defn- download! [^File f]
  (println "Downloading the NIST suite (3.4 MB) from" suite-url)
  (let [client (-> (java.net.http.HttpClient/newBuilder)
                   (.followRedirects java.net.http.HttpClient$Redirect/ALWAYS)
                   .build)
        req (.build (java.net.http.HttpRequest/newBuilder (java.net.URI. suite-url)))
        resp (.send client req (java.net.http.HttpResponse$BodyHandlers/ofFile (.toPath f)))]
    (when-not (= 200 (.statusCode resp))
      (.delete f)
      (throw (ex-info (str "Download failed: HTTP " (.statusCode resp)) {})))))

(defn- suite-file ^File []
  (let [val (io/file root "newcob.val")
        tgz (io/file root "newcob.val.tar.gz")]
    (when-not (.exists val)
      (.mkdirs root)
      (when-not (.exists tgz) (download! tgz))
      (let [p (.start (doto (ProcessBuilder. ["tar" "-xzf" (.getName tgz)])
                        (.directory root)
                        (.inheritIO)))]
        (when-not (zero? (.waitFor p)) (throw (ex-info "tar failed" {})))))
    val))

(def ^:private selected-options
  "Optional-code letters EXEC85 includes: A is the SPECIAL-NAMES switches (X-cards 51 and 52; the
  programs expect SWITCH-1 on and SWITCH-2 off when they run)."
  #{\A})

(def ^:private program-options
  "Further letters for single programs, where one of two variants must be chosen. T gives IX207A
  and IX208A their 29-character keys (U would give 8); without either, their records are short and
  the alternate key falls on constant text. H and E keep the CLOSE REEL / CLOSE UNIT tests of SQ109M
  and SQ110M (I and F would drop them); without either, the loop that writes their file never ends."
  {"IX207A" #{\T} "IX208A" #{\T} "SQ109M" #{\H} "SQ110M" #{\E}})

(defn- pad80 [^String l] (if (< (count l) 80) (format "%-80s" l) l))

(defn- substitute
  "EXEC85's line processing: a line with an optional-code letter in column 7 is kept (as code) when
  the letter is selected and commented out otherwise; XXXXXnnn in columns 12-19 is replaced by X-card
  nnn, keeping or dropping a following period."
  [options ^String l]
  (let [l (pad80 l)
        ind (.charAt l 6)
        l (cond (options ind) (str (subs l 0 6) " " (subs l 7))
                (and (Character/isLetter ind) (not= ind \D)) (str (subs l 0 6) "*" (subs l 7))
                :else l)]
    (if-let [[_ n] (re-matches #"XXXX.(\d{3})" (subs l 11 19))]
      (let [text (get x-cards (parse-long n) "**** X-CARD UNDEFINED ****")
            text (case (.charAt l 19)
                   \. (if (str/ends-with? text ".") text (str text "."))
                   \space (str/replace text #"\.$" "")
                   text)]
        (str (subs l 0 11) (format "%-61s" text) (subs l 72)))
      l)))

(defn- members
  "The suite's members in order: {:type \"COBOL\"|\"CLBRY\"|\"DATA*\", :group main-name, :name .., :role .., :lines ..}."
  [^File f]
  (with-open [r (io/reader f :encoding "ISO-8859-1")]
    (loop [[l & more] (line-seq r), cur nil, acc []]
      (cond
        (nil? l) acc
        (str/starts-with? l "*HEADER,")
        (let [[_ type group role nm] (str/split (str/trimr l) #",")]
          (recur more {:type type :group group :role (some-> role keyword) :name (or nm group) :lines []} acc))
        (str/starts-with? l "*END-OF,") (recur more nil (conj acc cur))
        cur (recur more (update cur :lines conj l) acc)
        :else (recur more cur acc)))))

(defn- write-lines! [^File f lines]
  (io/make-parents f)
  (spit f (str (str/join "\n" lines) "\n") :encoding "ISO-8859-1"))

(defn- extract!
  "Writes programs to src/NAME.CBL, copybooks to lib/ (and to each library directory), DATA* members
  to data/NAME. Returns the COBOL members."
  [ms]
  (doseq [{:keys [type name lines]} ms]
    (case type
      "COBOL" (write-lines! (io/file root "src" (str name ".CBL"))
                                (map (partial substitute (into selected-options (program-options name))) lines))
      "CLBRY" (doseq [dir (cons "lib" (map #(str "lib/" %) library-names))]
                (write-lines! (io/file root dir name) (map (partial substitute selected-options) lines)))
      "DATA*" (write-lines! (io/file root "data" name) lines)))
  ;; SM207A: the second library's ALTLB is member ALTL1 (plus-card "+ALTL1,,,ALTLB").
  (when-let [{:keys [lines]} (first (filter #(= ["CLBRY" "ALTL1"] [(:type %) (:name %)]) ms))]
    (write-lines! (io/file root "lib" (second library-names) "ALTLB") (map (partial substitute selected-options) lines)))
  (filter #(= "COBOL" (:type %)) ms))

;; ---------------------------------------------------------------- compile and run

(defn- first-line [s] (first (str/split-lines (str s))))

(defn- error-summary
  "A short, groupable description of a compile failure."
  [^Throwable e]
  (let [msg (str (ex-message e))
        data (ex-data e)]
    (cond
      (= :parse-error (:type data)) {:kind :parse :group (first-line msg) :message msg}
      (:type data) {:kind :semantic :group (str/replace msg #"\b[A-Z][A-Z0-9]*(-[A-Z0-9]+)+\b" "<name>") :message msg}
      :else {:kind :crash :group (str (.getName (class e)) ": " (first-line msg)) :message msg})))

(defn- compile-member [{:keys [name]} class-dir]
  (let [src (io/file root "src" (str name ".CBL"))]
    (try
      (let [compiled (c/compile-file (str src) {:copy-paths [(str (io/file root "lib"))]})]
        (c/write-class! compiled class-dir)
        {:compiled true :class (:class-name compiled)})
      (catch Throwable e
        (assoc (error-summary e) :compiled false)))))

(defn- rt-classpath []
  (str (io/file (.toURI (.getLocation (.getCodeSource (.getProtectionDomain Rt)))))))

(defn- report-lines
  "The print file's lines: a record sequential file has no line ends, so split it into 120-byte records."
  [^File f]
  (let [s (slurp f :encoding "ISO-8859-1")]
    (if (str/includes? s "\n")
      (str/split-lines s)
      (map #(apply str %) (partition-all 120 s)))))

(defn- summary-count
  "A summary count; the report's records may be longer than 120 bytes, so it is also looked for in
  the report as one string."
  [lines re]
  (some #(when-let [[_ n] (re-find re %)] (if (= "NO" n) 0 (parse-long n)))
        (concat lines [(str/join lines)])))

(defn- parse-report
  "Counts from the summary at the end of the report; a program that stopped before it is counted
  from its PASS and FAIL* lines (the column they are in varies between modules)."
  [lines]
  (let [passed (summary-count lines #"(\d+) OF +\d+ +TESTS WERE EXECUTED SUCCESSFULLY")
        failed-lines (vec (keep #(when (str/includes? % "FAIL*") (str/trim %)) lines))
        ;; an older footer (NC113M): END OF TEST- and only tests that need visual inspection
        visual (when (some #(str/includes? % "END OF TEST-") lines)
                 (summary-count lines #"(NO|\d+) +TESTS REQUIRE VISUAL INSPECTION"))]
    (cond
      visual
      {:complete true :pass 0 :fail (count failed-lines) :inspect visual :failures (vec (take 20 failed-lines))}

      passed
      {:complete true
       :pass passed
       :fail (summary-count lines #"(NO|\d+) +TEST\(S\) FAILED")
       :deleted (summary-count lines #"(NO|\d+) +TEST\(S\) DELETED")
       :inspect (summary-count lines #"(NO|\d+) +TEST\(S\) REQUIRE INSPECTION")
       :failures (vec (take 20 failed-lines))}

      :else
      {:complete false
       :pass (count (filter #(and (re-find #"\sPASS\s" %) (not (str/includes? % "PARAGRAPH-NAME"))) lines))
       :fail (count failed-lines)
       :failures (vec (take 20 failed-lines))})))

;; A program that writes in a loop until killed (as SQ109M, SQ110M and ST115A did, before their
;; options and X-cards were right) would leave hundreds of MB behind on every run.
(def ^:private max-file-bytes (* 64 1024 1024))

(defn- oversized [^File dir]
  (filter #(and (.isFile ^File %) (> (.length ^File %) max-file-bytes)) (.listFiles dir)))

(defn- wait-for [^Process p work-dir timeout-s]
  (let [deadline (+ (System/nanoTime) (* timeout-s 1000000000))]
    (loop []
      (cond
        (.waitFor p 250 TimeUnit/MILLISECONDS) :done
        (seq (oversized work-dir)) :runaway
        (> (System/nanoTime) deadline) :timeout
        :else (recur)))))

(defn- run-program [class work-dir stdin-file classpath timeout-s]
  (let [report (io/file work-dir "REPORT.OUT")
        _ (.delete report)
        java (str (io/file (System/getProperty "java.home") "bin" "java"))
        pb (doto (ProcessBuilder. [java "-Xss16m" "-cp" classpath class])
             (.directory work-dir)
             (.redirectErrorStream true)
             (.redirectOutput (io/file work-dir (str class ".log"))))
        _ (.put (.environment pb) "SWITCH_1" "ON")
        _ (when stdin-file (.redirectInput pb stdin-file))
        p (.start pb)
        _ (when-not stdin-file (.close (.getOutputStream p)))
        outcome (wait-for p work-dir timeout-s)
        done (= :done outcome)]
    (when-not done
      (.destroyForcibly p) (.waitFor p)
      (doseq [^File f (oversized work-dir)] (.delete f)))
    (let [log (str/trim (slurp (io/file work-dir (str class ".log"))))
          rep (when (.exists report)
                (let [kept (io/file work-dir (str class ".rpt"))]
                  (io/copy report kept)
                  (parse-report (report-lines kept))))]
      (merge {:exit (when done (.exitValue p)) :timeout (not done) :runaway (= :runaway outcome)
              :log (when (seq log) (str/join "\n" (take 5 (str/split-lines log))))}
             rep))))

(defn- status [{:keys [compiled timeout complete pass fail kind]}]
  (cond
    (not compiled) kind
    timeout :timeout
    (nil? pass) :no-report
    (and complete (zero? fail) (pos? pass)) :pass
    (and complete (zero? fail) (zero? pass)) :no-tests
    complete :fail
    :else :aborted))

(defn- module-dir ^File [module] (io/file root "work" module))

(defn- compile-module
  "Compiles one at a time: parsing a large program takes a lot of memory."
  [module programs]
  (let [dir (module-dir module)
        class-dir (io/file dir "classes")]
    (doseq [f (reverse (file-seq dir))] (.delete ^File f))
    (.mkdirs class-dir)
    (print module "") (flush)
    (into {} (map (fn [m] [(:name m) (compile-member m class-dir)])) programs)))

(def ^:private absent-files
  "Files a program needs not to exist when it starts (it tests OPEN of a missing file), though an
  earlier program of its module may have written them."
  {"SQ130A" ["F014.DAT"] "SQ141A" ["F001.DAT"] "SQ142A" ["F001.DAT"] "SQ225A" ["F014.DAT"]
   "IX216A" ["F025.DAT"] "IX217A" ["F024.DAT" "F025.DAT"] "IX218A" ["F024.DAT" "F025.DAT"]})

(defn- run-module [module programs compiled classpath]
  (let [dir (module-dir module)
        cp (str classpath File/pathSeparator (io/file dir "classes"))]
    ;; Files from an earlier run would break tests of OPTIONAL files that should not exist yet.
    (doseq [^File f (.listFiles dir) :when (.isFile f)] (.delete f))
    (vec (for [m programs
               :let [r (compiled (:name m))
                     data (io/file root "data" (:name m))]]
           (cond-> (do (doseq [f (absent-files (:name m))] (io/delete-file (io/file dir f) true))
                       (merge {:name (:name m) :group (:group m) :role (:role m)} r))
             (and (:compiled r) (not= :SUBRTN (:role m)))
             (merge (run-program (:class r) dir (when (.exists data) data) cp 20))
             true (as-> x (assoc x :status (if (= :SUBRTN (:role m)) (if (:compiled r) :subroutine (:kind r)) (status x)))))))))

;; ---------------------------------------------------------------- reporting

(defn- module-of [name] (subs name 0 2))

(defn- totals [rs]
  (let [ran (remove #(= :subroutine (:status %)) rs)]
    {:programs (count rs)
     :compiled (count (filter :compiled rs))
     :pass (count (filter #(= :pass (:status %)) ran))
     :tests-pass (reduce + (keep :pass ran))
     :tests-fail (reduce + (keep :fail ran))}))

(defn- table [rows]
  (let [cols [:module :programs :compiled :pass :tests-pass :tests-fail]
        hdr ["module" "programs" "compiled" "all pass" "tests ok" "tests failed"]
        cells (cons hdr (map (fn [r] (map #(str (get r %)) cols)) rows))
        widths (apply map (fn [& xs] (apply max (map count xs))) cells)
        fmt (fn [xs] (str/join "  " (map #(format (str "%" %1 "s") %2) widths xs)))]
    (str/join "\n" (concat [(fmt hdr) (str/join "  " (map #(apply str (repeat % "-")) widths))]
                           (map fmt (rest cells))))))

(defn- summary-rows [results]
  (let [by-mod (group-by (comp module-of :name) results)
        rows (for [m (sort (keys by-mod))] (assoc (totals (by-mod m)) :module m))]
    (concat rows [(assoc (totals results) :module "all")])))

(defn- top-errors [results n]
  (->> results
       (filter #(#{:parse :semantic :crash} (:status %)))
       (group-by :group)
       (sort-by (comp - count val))
       (take n)
       (map (fn [[g rs]] (format "%4d  %s  (%s)" (count rs) g (str/join " " (take 6 (sort (map :name rs)))))))))

(defn- status-counts [results]
  (str/join ", " (for [[k v] (sort-by (comp - val) (frequencies (map :status results)))] (str (name k) " " v))))

(defn- compare-baseline [results]
  (when (.exists baseline-file)
    (let [old (edn/read-string (slurp baseline-file))
          now (into {} (map (juxt :name :status)) results)
          changed (for [[nm st] (sort now) :let [was (old nm)] :when (and was (not= was st))] [nm was st])]
      (when (seq changed)
        (str "Changed since baseline:\n"
             (str/join "\n" (for [[nm was st] changed]
                              (str "  " nm ": " (name was) " -> " (name st)
                                   (cond (= st :pass) "  (fixed)" (= was :pass) "  (REGRESSION)" :else "")))))))))

(defn -main [& args]
  (let [save (some #{"--save-baseline"} args)
        mods (let [ms (remove #(str/starts-with? % "--") args)]
               (cond (empty? ms) core-modules
                     (= ["all"] ms) nil
                     :else (map str/upper-case ms)))
        programs (->> (extract! (members (suite-file)))
                      (remove #(= "EXEC85" (:name %)))
                      (filter #(or (nil? mods) (some #{(module-of (:group %))} mods))))
        classpath (rt-classpath)
        by-mod (group-by (comp module-of :group) programs)
        _ (print "Compiling: ")
        compiled (into {} (for [[m ps] (sort by-mod)] [m (compile-module m ps)]))
        _ (println "\nRunning...")
        results (vec (apply concat (pmap (fn [[m ps]] (run-module m ps (compiled m) classpath)) (sort by-mod))))
        out (io/file root "results.edn")]
    (with-open [w (io/writer out)] (binding [*out* w] (pprint results)))
    (println)
    (println (table (summary-rows results)))
    (println)
    (println "Status:" (status-counts results))
    (println)
    (println "Most common compile errors:")
    (run! println (top-errors results 25))
    (when-let [d (compare-baseline results)] (println) (println d))
    (println)
    (println "Details in" (str out) "; program output and reports in" (str (io/file root "work")))
    (when save
      (spit baseline-file (with-out-str (pprint (into (sorted-map) (map (juxt :name :status)) results))))
      (println "Saved" (str baseline-file)))
    (shutdown-agents)))
