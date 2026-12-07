(ns jobol.compiler
  (:require [clojure.java.io :as io]
            [jobol.ast :as ast]
            [jobol.codegen :as codegen]
            [jobol.parser :as parser]))

(defn source->ast
  ([src] (source->ast src {}))
  ([src opts]
   (let [{:keys [tree text origins]} (parser/parse src opts)]
     (ast/build tree text origins))))

(defn compile-source
  "COBOL source text -> {:class-name .. :bytes ..}. opts: :file (source path), :copy-paths."
  ([src] (compile-source src {}))
  ([src opts]
   (codegen/generate (source->ast src opts)
                     {:source-file (some-> (:file opts) io/file .getName)})))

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
