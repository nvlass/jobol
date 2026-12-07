(ns jobol.main
  (:require [clojure.pprint :refer [pprint]]
            [jobol.compiler :as c]
            [jobol.parser :as parser])
  (:gen-class))

(def ^:private usage
  "Usage: jobol <command> <file.cbl> [options]

Commands:
  compile <file> [-d dir]   write <PROGRAM-ID>.class into dir (default: .)
  run <file>                compile in memory and run
  parse <file>              print the raw parse tree
  ast <file>                print the jobol AST")

(defn- report-error [^Throwable e]
  (let [{:keys [line type]} (ex-data e)]
    (binding [*out* *err*]
      (println (str (when line (str "line " line ": ")) (ex-message e)))
      (when-not type (.printStackTrace e)))))

(defn- run-command [cmd file opts]
  (case cmd
    "compile" (let [compiled (c/compile-file file)
                    f (c/write-class! compiled (get opts "-d" "."))]
                (println "wrote" (str f)))
    "run" (let [compiled (c/compile-file file)]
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
    "parse" (pprint (first (parser/parse (slurp file))))
    "ast" (pprint (c/source->ast (slurp file)))
    (do (println usage) (System/exit 2))))

(defn -main [& args]
  (let [[cmd file & more] args]
    (when-not file
      (println usage)
      (System/exit 2))
    (try
      (run-command cmd file (apply hash-map more))
      (shutdown-agents)
      (catch clojure.lang.ExceptionInfo e
        (report-error e)
        (System/exit 1)))))
