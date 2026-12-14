(ns jobol.main
  (:require [clojure.pprint :refer [pprint]]
            [jobol.compiler :as c]
            [jobol.options :as options]
            [jobol.parser :as parser]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [jobol.preprocess :refer [preprocess-source]])
  (:import (jobol.rt Program Rt))
  (:gen-class))

(def ^:private usage
  "Usage: jobol <command> <file.cbl> [more.cbl ...] [options]

Commands:
  compile <files> [-d dir]  write a <PROGRAM-ID>.class per program into dir (default: .)
  compile <files> --jar f   write a runnable jar: the programs, the programs they CALL (found as
                            NAME.cbl in the -L directories) and the runtime; run it with java -jar f.
                            --with lib.jar (repeatable) adds a jar's classes, such as a JDBC driver
  run <file> [more files]   compile in memory and run the first program; the exit status is its
                            RETURN-CODE. CALLed programs come from the files given, or are
                            compiled on first CALL from NAME.cbl in the -L directories
  parse <file>              print the raw parse tree
  ast <file>                print the jobol AST
  expand <file>             print the source after COPY expansion
  version                   print the jobol version

Options:
  -I dir                    copybook directory (repeatable; COBCPY is also searched)
  --copy-lib NAME=dir       where COPY member IN NAME looks (repeatable); without it, NAME is a
                            subdirectory of the copybook directories
  -L dir                    where CALL looks for NAME.cbl (repeatable; default: the main file's directory)
  -f switch=value           a compiler switch (repeatable); see docs/language.md, Compiler switches:
                            accept=truncate-move|characters, format=auto|fixed|free, tab-width=1..12
  --sql-url url             the JDBC URL EXEC SQL connects to (run only; default: JOBOL_SQL_URL).
  --sql-user u, --sql-password p    its user and password (default: JOBOL_SQL_USER, JOBOL_SQL_PASSWORD).
                            The driver must be on the classpath: put its jar in JOBOL_CLASSPATH")

(defn- version [] (str/trim (slurp (io/resource "jobol/version.txt"))))

(defn- print-warnings [warnings]
  (binding [*out* *err*]
    (doseq [{:keys [file line message]} warnings]
      (println (str (or file "<source>") ":" line ": warning: " message)))))

(defn- report-error [^Throwable e]
  (let [{:keys [origin type warnings]} (ex-data e)]
    (print-warnings warnings)
    (binding [*out* *err*]
      (println (str (when origin (str (or (:file origin) "<source>") ":" (:line origin) ": ")) (ex-message e)))
      (when-not type (.printStackTrace e)))))

(defn- parse-opts [args]
  (loop [[k v & more :as args] args, opts {:copy-paths [] :call-paths [] :files []}]
    (case k
      nil opts
      "-I" (recur more (update opts :copy-paths conj v))
      "--copy-lib" (let [[lib dir] (str/split (str v) #"=" 2)]
                     (when (str/blank? dir) (throw (ex-info (str "--copy-lib is NAME=dir, not " v) {:type :usage})))
                     (recur more (update-in opts [:copy-libs (str/upper-case lib)] (fnil conj []) dir)))
      "-L" (recur more (update opts :call-paths conj v))
      "-d" (recur more (assoc opts :out-dir v))
      "--jar" (recur more (assoc opts :jar v))
      "--with" (recur more (update opts :libs (fnil conj []) v))
      "--sql-url" (recur more (assoc-in opts [:sql "url"] v))
      "--sql-user" (recur more (assoc-in opts [:sql "user"] v))
      "--sql-password" (recur more (assoc-in opts [:sql "password"] v))
      "-f" (recur more (update opts :options (fnil conj {}) (options/parse-switch v)))
      (if (str/starts-with? k "-")
        (throw (ex-info (str "Unknown option " k) {:type :usage}))
        (recur (rest args) (update opts :files conj k))))))

(defn- compile-all [file opts]
  (let [compile-opts (select-keys opts [:copy-paths :copy-libs :options])]
    (for [f (cons file (:files opts))]
      (let [compiled (c/compile-file f compile-opts)]
        (print-warnings (:warnings compiled))
        compiled))))

(defn- run-command [cmd file opts]
  (case cmd
    "compile" (if-let [jar (:jar opts)]
                (let [dirs (if (seq (:call-paths opts)) (:call-paths opts) [(or (.getParent (io/file file)) ".")])
                      {:keys [programs missing]} (c/write-jar! (doall (compile-all file opts)) jar
                                                               {:copy-paths (:copy-paths opts) :copy-libs (:copy-libs opts)
                                                                :options (:options opts)
                                                                :call-paths dirs :libs (:libs opts)
                                                                :on-warnings print-warnings})]
                  (println "wrote" jar (str "(" (str/join ", " programs) ")"))
                  (when (seq missing)
                    (binding [*out* *err*]
                      (println "warning: no source found for CALLed" (str/join ", " missing)
                               "- they must be on the classpath when the jar runs"))))
                (doseq [compiled (doall (compile-all file opts))
                        f (c/write-class! compiled (:out-dir opts "."))]
                  (println "wrote" (str f))))
    "run" (let [[main & more] (doall (compile-all file opts))
                classes (mapcat c/load-classes (reverse more))
                cls (c/load-class main)
                dirs (if (seq (:call-paths opts))
                       (:call-paths opts)
                       [(or (.getParent (io/file file)) ".")])
                program-classes (set (map #(.getName ^Class %) (cons cls classes)))]
            (doseq [[k v] (:sql opts)] (System/setProperty (str "jobol.sql." k) v))
            (Rt/setResolver (c/source-resolver dirs {:copy-paths (:copy-paths opts) :copy-libs (:copy-libs opts)
                                                    :options (:options opts)
                                                    :on-warnings print-warnings}))
            (try
              (let [p (Program/of cls)]
                (.run p)
                (shutdown-agents)
                (System/exit (.intValue ^java.math.BigDecimal (get (.fields p) "RETURN-CODE"))))
              (catch RuntimeException e
                (when (instance? clojure.lang.ExceptionInfo e) (throw e))
                (binding [*out* *err*]
                  (println "Runtime error:" (.getMessage e))
                  (doseq [^StackTraceElement f (.getStackTrace e)
                          :when (or (program-classes (.getClassName f))
                                    (and (.getFileName f) (re-find #"(?i)\.(cbl|cob)$" (.getFileName f))))]
                    (println (str "  at " (.getClassName f) " (" (.getFileName f) ":" (.getLineNumber f) ")"))))
                (System/exit 1))))
    "parse" (pprint (:tree (parser/parse (slurp file) (assoc opts :file file))))
    "ast" (pprint (c/source->ast (slurp file) (assoc opts :file file)))
    "expand" (let [{:keys [text warnings]} (preprocess-source (slurp file) (assoc opts :file file))]
               (print-warnings warnings)
               (println text))
    (do (println usage) (System/exit 2))))

(defn -main [& args]
  (let [[cmd file & more] args]
    (when (#{"version" "--version" "-v"} cmd)
      (println "jobol" (version))
      (System/exit 0))
    (when-not file
      (println usage)
      (System/exit 2))
    (try
      (run-command cmd file (parse-opts more))
      (shutdown-agents)
      (catch clojure.lang.ExceptionInfo e
        (report-error e)
        (System/exit 1)))))
