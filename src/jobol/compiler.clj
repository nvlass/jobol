(ns jobol.compiler
  (:require [clojure.java.io :as io]
            [jobol.ast :as ast]
            [jobol.codegen :as codegen]
            [jobol.parser :as parser]))

(defn- with-warnings
  "Runs f; if it throws ExceptionInfo, the preprocessor warnings travel along in its ex-data."
  [warnings f]
  (try (f)
       (catch clojure.lang.ExceptionInfo e
         (throw (if (or (empty? warnings) (:warnings (ex-data e)))
                  e
                  (ex-info (ex-message e) (assoc (ex-data e) :warnings warnings) e))))))

(defn source->ast
  "The jobol AST, with the preprocessor's :warnings attached."
  ([src] (source->ast src {}))
  ([src opts]
   (let [{:keys [tree text origins warnings]} (parser/parse src opts)]
     (assoc (with-warnings warnings #(ast/build tree text origins)) :warnings warnings))))

(defn compile-source
  "COBOL source text -> {:class-name .. :bytes .. :warnings ..}. opts: :file (source path), :copy-paths."
  ([src] (compile-source src {}))
  ([src opts]
   (let [ast (source->ast src opts)]
     (with-warnings (:warnings ast)
       #(assoc (codegen/generate ast {:source-file (some-> (:file opts) io/file .getName)})
               :warnings (:warnings ast))))))

(defn compile-file
  ([path] (compile-file path {}))
  ([path opts] (compile-source (slurp path) (assoc opts :file path))))

(defn write-class! [{:keys [class-name ^bytes bytes]} out-dir]
  (let [f (io/file out-dir (str class-name ".class"))]
    (io/make-parents f)
    (with-open [o (io/output-stream f)] (.write o bytes))
    f))

(defn load-class ^Class [{:keys [class-name bytes]}]
  (.defineClass (clojure.lang.DynamicClassLoader.) class-name bytes nil))

(defn run-compiled [compiled]
  (.invoke (.getMethod (load-class compiled) "run" (make-array Class 0)) nil (object-array 0)))
