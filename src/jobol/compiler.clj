(ns jobol.compiler
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [jobol.ast :as ast]
            [jobol.codegen :as codegen]
            [jobol.parser :as parser])
  (:import (jobol.rt ProgramLoader Rt)))

(set! *warn-on-reflection* true)

(defn- with-warnings
  "Runs f; if it throws ExceptionInfo, the preprocessor warnings travel along in its ex-data."
  [warnings f]
  (try (f)
       (catch clojure.lang.ExceptionInfo e
         (throw (if (or (empty? warnings) (:warnings (ex-data e)))
                  e
                  (ex-info (ex-message e) (assoc (ex-data e) :warnings warnings) e))))))

(defn source->ast
  "The AST of the first program in the source, with the preprocessor's :warnings attached. Further
  programs in the same source (separated by END PROGRAM) are under :subprograms."
  ([src] (source->ast src {}))
  ([src opts]
   (let [{:keys [tree text origins warnings]} (parser/parse src opts)
         [main & more] (with-warnings warnings #(ast/build tree text origins))]
     (assoc main :warnings warnings :subprograms (vec more)))))

(defn compile-source
  "COBOL source text -> {:class-name .. :bytes .. :warnings .. :programs [{:class-name .. :bytes ..} ..]}
  for the first program; :programs holds every program in the source, the first one included.
  opts: :file (source path), :copy-paths."
  ([src] (compile-source src {}))
  ([src opts]
   (let [ast (source->ast src opts)
         gen #(codegen/generate % {:source-file (some-> (:file opts) io/file .getName)})]
     (with-warnings (:warnings ast)
       (fn []
         (let [programs (mapv gen (cons (dissoc ast :subprograms) (:subprograms ast)))]
           (when-let [dup (some (fn [[nm n]] (when (> n 1) nm)) (frequencies (map :class-name programs)))]
             (throw (ex-info (str "Program " dup " is defined more than once") {:type :semantic-error})))
           (assoc (first programs) :warnings (:warnings ast) :programs programs)))))))

(defn compile-file
  ([path] (compile-file path {}))
  ([path opts] (compile-source (slurp path) (assoc opts :file path))))

(defn- programs-of [compiled]
  (or (:programs compiled) [compiled]))

(defn write-class!
  "Writes a .class file per program into out-dir; returns the files."
  [compiled out-dir]
  (vec (for [{:keys [class-name ^bytes bytes]} (programs-of compiled)]
         (let [f (io/file out-dir (str class-name ".class"))]
           (io/make-parents f)
           (with-open [o (io/output-stream f)] (.write o bytes))
           f))))

(defn new-loader ^ProgramLoader []
  (ProgramLoader. (.getClassLoader Rt)))

(defn load-classes
  "Defines every program of a compilation. With no loader, a fresh ProgramLoader is used and the
  programs are also registered for CALL by name from anywhere; with one, they are defined in it and
  only programs in that loader see them first."
  ([compiled]
   (let [classes (load-classes compiled (new-loader))]
     (run! #(Rt/register %) classes)
     classes))
  ([compiled ^ProgramLoader loader]
   (mapv (fn [{:keys [class-name bytes]}] (.define loader class-name bytes))
         (programs-of compiled))))

(defn load-class
  "Loads (and registers) the compilation's programs; returns the first one."
  ^Class [compiled]
  (first (load-classes compiled)))

(defn- source-candidates [dirs class-name]
  (let [names (distinct [class-name (str/replace class-name "_" "-") (str/replace class-name "_" "")])]
    (for [d dirs
          nm (concat names (map str/lower-case names))
          ext [".cbl" ".cob" ".CBL" ".COB"]
          :let [f (io/file d (str nm ext))]
          :when (.isFile f)]
      f)))

(defn source-resolver
  "A jobol.rt.Rt resolver: on the first CALL of a program that is not loaded yet, compiles NAME.cbl
  (also .cob, lower case, with - or nothing for _) from dirs into the caller's ProgramLoader.
  opts as for compile-file, plus :on-warnings."
  ^java.util.function.BiFunction [dirs opts]
  (reify java.util.function.BiFunction
    (apply [_ class-name loader]
      (when-let [f (first (source-candidates dirs class-name))]
        (let [compiled (compile-file (str f) (dissoc opts :on-warnings))]
          (when-let [warn (:on-warnings opts)] (warn (:warnings compiled)))
          (some #(when (= class-name (.getName ^Class %)) %)
                (if loader (load-classes compiled loader) (load-classes compiled))))))))

(defn run-compiled [compiled]
  (.invoke (.getMethod (load-class compiled) "run" (make-array Class 0)) nil (object-array 0)))
