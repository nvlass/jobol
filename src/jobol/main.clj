(ns jobol.main
  (:require [clojure.pprint :refer [pprint]]
            [jobol.compiler :as c]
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
  run <file> [more files]   compile in memory and run the first program; the exit status is its
                            RETURN-CODE. CALLed programs come from the files given, or are
                            compiled on first CALL from NAME.cbl in the -L directories
  parse <file>              print the raw parse tree
  ast <file>                print the jobol AST
  expand <file>             print the source after COPY expansion

Options:
  -I dir                    copybook directory (repeatable; COBCPY is also searched)
  -L dir                    where CALL looks for NAME.cbl (repeatable; default: the main file's directory)")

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
      "-L" (recur more (update opts :call-paths conj v))
      "-d" (recur more (assoc opts :out-dir v))
      (if (str/starts-with? k "-")
        (throw (ex-info (str "Unknown option " k) {:type :usage}))
        (recur (rest args) (update opts :files conj k))))))

(defn- compile-all [file opts]
  (let [compile-opts (select-keys opts [:copy-paths])]
    (for [f (cons file (:files opts))]
      (let [compiled (c/compile-file f compile-opts)]
        (print-warnings (:warnings compiled))
        compiled))))

(defn- run-command [cmd file opts]
  (case cmd
    "compile" (doseq [compiled (doall (compile-all file opts))
                      f (c/write-class! compiled (:out-dir opts "."))]
                (println "wrote" (str f)))
    "run" (let [[main & more] (doall (compile-all file opts))
                classes (mapcat c/load-classes (reverse more))
                cls (c/load-class main)
                dirs (if (seq (:call-paths opts))
                       (:call-paths opts)
                       [(or (.getParent (io/file file)) ".")])
                program-classes (set (map #(.getName ^Class %) (cons cls classes)))]
            (Rt/setResolver (c/source-resolver dirs {:copy-paths (:copy-paths opts) :on-warnings print-warnings}))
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
    (when-not file
      (println usage)
      (System/exit 2))
    (try
      (run-command cmd file (parse-opts more))
      (shutdown-agents)
      (catch clojure.lang.ExceptionInfo e
        (report-error e)
        (System/exit 1)))))
