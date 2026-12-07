(ns jobol.main
  (:require [clojure.pprint :refer [pprint]]
            [jobol.compiler :as c]
            [jobol.parser :as parser]
            [jobol.preprocess :refer [preprocess-source]])
  (:gen-class))

(def ^:private usage
  "Usage: jobol <command> <file.cbl> [options]

Commands:
  compile <file> [-d dir]   write <PROGRAM-ID>.class into dir (default: .)
  run <file>                compile in memory and run
  parse <file>              print the raw parse tree
  ast <file>                print the jobol AST
  expand <file>             print the source after COPY expansion

Options:
  -I dir                    copybook directory (repeatable; COBCPY is also searched)")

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
  (loop [[k v & more] args, opts {:copy-paths []}]
    (case k
      nil opts
      "-I" (recur more (update opts :copy-paths conj v))
      "-d" (recur more (assoc opts :out-dir v))
      (throw (ex-info (str "Unknown option " k) {:type :usage})))))

(defn- run-command [cmd file opts]
  (case cmd
    "compile" (let [compiled (c/compile-file file opts)
                    _ (print-warnings (:warnings compiled))
                    f (c/write-class! compiled (:out-dir opts "."))]
                (println "wrote" (str f)))
    "run" (let [compiled (c/compile-file file opts)]
            (print-warnings (:warnings compiled))
            (try
              (c/run-compiled compiled)
              (catch java.lang.reflect.InvocationTargetException e
                (let [cause (.getCause e)]
                  (binding [*out* *err*]
                    (println "Runtime error:" (.getMessage cause))
                    (doseq [^StackTraceElement f (.getStackTrace cause)
                            :when (= (:class-name compiled) (.getClassName f))]
                      (println (str "  at " (.getFileName f) ":" (.getLineNumber f)))))
                  (System/exit 1)))))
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
