(ns jobol.repl
  "Compile and run COBOL from a Clojure REPL. DISPLAY goes to *out*, ACCEPT reads *in*, warnings go
  to *err*. Field names become kebab-case keywords: CUST-ID <-> :cust-id."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [jobol.compiler :as c])
  (:import (jobol.rt Console Program Rt VirtualScreen)))

(defn- print-warnings [warnings]
  (binding [*out* *err*]
    (doseq [{:keys [file line message]} warnings]
      (println (str (or file "<source>") ":" line ": warning: " message)))))

(defn- console [^java.io.Writer out in]
  (reify Console
    (display [_ s newline]
      (.write out ^String s)
      (when newline (.write out "\n"))
      (.flush out))
    (accept [_]
      (or (binding [*in* in] (read-line)) ""))))

(defn- runtime-error [^Program p ^Throwable e]
  (let [cls (.getName (.programClass p))
        frame ^StackTraceElement (first (filter #(= cls (.getClassName ^StackTraceElement %)) (.getStackTrace e)))]
    (ex-info (str "Runtime error: " (.getMessage e))
             (cond-> {:type :runtime :program cls}
               frame (assoc :origin {:file (.getFileName frame) :line (.getLineNumber frame)}))
             e)))

(def ^:private call-paths
  "Program -> {:dirs [..] :copy-paths [..]}: where its CALLs look for source not loaded yet."
  (java.util.Collections/synchronizedMap (java.util.WeakHashMap.)))

(def ^:dynamic *screen*
  "When bound to a virtual-screen, runs draw on it (ACCEPT answers still come from *in*)."
  nil)

(defn virtual-screen
  "An in-memory character screen for DISPLAY/ACCEPT, including the AT forms."
  (^VirtualScreen [] (VirtualScreen.))
  (^VirtualScreen [lines cols] (VirtualScreen. lines cols)))

(defn screen-text
  "What the screen shows now, one string with trailing spaces trimmed."
  [^VirtualScreen s]
  (.text s))

(defn screens
  "Every screen shown while the program waited for input, in order."
  [^VirtualScreen s]
  (vec (.snapshots s)))

(defn- with-console [^Program p f]
  (let [line-console (console *out* *in*)
        prev (Rt/setConsole (if-let [^VirtualScreen s *screen*] (.setInput s line-console) line-console))
        {:keys [dirs copy-paths]} (.get ^java.util.Map call-paths p)
        prev-resolver (Rt/setResolver (when (seq dirs)
                                        (c/source-resolver dirs {:copy-paths copy-paths
                                                                 :on-warnings print-warnings})))]
    (try (f)
         (catch RuntimeException e
           (throw (if (instance? clojure.lang.ExceptionInfo e) e (runtime-error p e))))
         (finally
           (Rt/setConsole prev)
           (Rt/setResolver prev-resolver)))))

(defn- ->cobol-names [m]
  (walk/postwalk #(if (keyword? %) (str/upper-case (name %)) %) m))

(defn- ->clj [x]
  (cond
    (instance? java.util.Map x) (into {} (for [[k v] x] [(keyword (str/lower-case k)) (->clj v)]))
    (instance? java.util.List x) (mapv ->clj x)
    :else x))

(defn- compiled->program [{:keys [warnings] :as compiled} dirs opts]
  (print-warnings warnings)
  (let [p (Program/of (c/load-class compiled))]
    (.put ^java.util.Map call-paths p {:dirs (vec dirs) :copy-paths (:copy-paths opts)})
    p))

(defn load-program
  "Compiles a COBOL file and loads it without running it; every program in the file becomes callable.
  CALLs of programs not loaded yet compile NAME.cbl from :call-paths, then the file's directory.
  opts: :copy-paths, :call-paths."
  (^Program [path] (load-program path {}))
  (^Program [path opts]
   (compiled->program (c/compile-file path opts)
                      (concat (:call-paths opts) [(or (.getParent (io/file path)) ".")])
                      opts)))

(defn load-source
  "Like load-program, for COBOL source text (CALLs search only :call-paths)."
  (^Program [src] (load-source src {}))
  (^Program [src opts] (compiled->program (c/compile-source src opts) (:call-paths opts) opts)))

(defn set-fields!
  "Moves values into fields by name, with COBOL MOVE rules. Nested maps address group members,
  vectors fill OCCURS tables from the first occurrence."
  [^Program p values]
  (.set p (->cobol-names values))
  p)

(defn run
  "Runs a loaded program, optionally setting fields first. Storage persists between runs."
  (^Program [^Program p] (with-console p #(.run p)) p)
  (^Program [^Program p values] (set-fields! p values) (run p)))

(defn reset
  "Restores every field to its initial VALUE and closes any files the program left open."
  ^Program [^Program p]
  (.reset p)
  p)

(defn fields
  "The program's storage as nested data. Numbers are BigDecimals; text has trailing spaces trimmed
  unless {:raw true}."
  ([^Program p] (fields p {}))
  ([^Program p {:keys [raw]}] (->clj (.fields p (boolean raw)))))

(defn cobol
  "Compiles and runs a COBOL file; returns the program for inspecting fields or running again.
  opts: :copy-paths, :set (field values to move in before the run)."
  ([path] (cobol path {}))
  ([path opts] (run (load-program path opts) (:set opts {}))))

(defn cobol-source
  "Like cobol, for COBOL source text."
  ([src] (cobol-source src {}))
  ([src opts] (run (load-source src opts) (:set opts {}))))

(defn run-screens
  "Runs a screen program on a fresh virtual screen, answering its ACCEPTs from inputs in order.
  Returns every screen it showed: one per ACCEPT, then the final one."
  ([^Program p inputs] (run-screens p inputs {}))
  ([^Program p inputs values]
   (let [s (virtual-screen)]
     (binding [*screen* s]
       (with-in-str (apply str (map #(str % "\n") inputs))
         (run p values)))
     (conj (screens s) (screen-text s)))))
