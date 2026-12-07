(ns jobol.compiler
  (:require [clojure.java.io :as io]
            [jobol.ast :as ast]
            [jobol.codegen :as codegen]
            [jobol.parser :as parser]))

(defn source->ast [src]
  (let [[tree text] (parser/parse src)]
    (ast/build tree text)))

(defn compile-source
  "COBOL source text -> {:class-name .. :bytes ..}."
  ([src] (compile-source src nil))
  ([src source-file]
   (codegen/generate (source->ast src) {:source-file source-file})))

(defn compile-file [path]
  (compile-source (slurp path) (.getName (io/file path))))

(defn write-class! [{:keys [class-name ^bytes bytes]} out-dir]
  (let [f (io/file out-dir (str class-name ".class"))]
    (io/make-parents f)
    (with-open [o (io/output-stream f)] (.write o bytes))
    f))

(defn load-class ^Class [{:keys [class-name bytes]}]
  (.defineClass (clojure.lang.DynamicClassLoader.) class-name bytes nil))

(defn run-compiled [compiled]
  (.invoke (.getMethod (load-class compiled) "run" (make-array Class 0)) nil (object-array 0)))
