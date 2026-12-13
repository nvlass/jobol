(ns jobol.compiler
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [jobol.ast :as ast]
            [jobol.codegen :as codegen]
            [jobol.options :as options]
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
  opts: :file (source path), :copy-paths, :copy-libs ({LIB [dir ..]} for COPY .. IN LIB), :options
  (compiler switches, see jobol.options)."
  ([src] (compile-source src {}))
  ([src opts]
   (let [options (options/resolve-options (:options opts))
         ast (source->ast src opts)
         gen (fn [a ancestors] (codegen/generate a {:source-file (some-> (:file opts) io/file .getName) :options options
                                                    :ancestors ancestors}))]
     (with-warnings (:warnings ast)
       (fn []
         (let [asts (cons (dissoc ast :subprograms) (:subprograms ast))
               by-id (into {} (map (juxt :program-id identity) asts))
               ancestors (fn [a] (vec (take-while some? (rest (iterate (comp by-id :parent) a)))))
               programs (mapv #(gen % (ancestors %)) asts)
               calls (set (for [x (tree-seq coll? seq asts)
                                :when (and (map? x) (= :call (:op x)) (= :str (:t (:target x))))]
                            (codegen/class-name (:v (:target x)))))]
           (when-let [dup (some (fn [[nm n]] (when (> n 1) nm)) (frequencies (map :class-name programs)))]
             (throw (ex-info (str "Program " dup " is defined more than once") {:type :semantic-error})))
           (assoc (first programs) :warnings (:warnings ast) :programs programs :calls calls)))))))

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

(defn- runtime-entries
  "[path bytes] for every class of jobol.rt, read from wherever the runtime was loaded (a directory or a jar)."
  []
  (let [src (io/file (.toURI (.getLocation (.getCodeSource (.getProtectionDomain Rt)))))]
    (if (.isDirectory src)
      (for [^java.io.File f (file-seq (io/file src "jobol" "rt"))
            :when (str/ends-with? (.getName f) ".class")]
        [(str "jobol/rt/" (.getName f)) (java.nio.file.Files/readAllBytes (.toPath f))])
      (with-open [jar (java.util.jar.JarFile. src)]
        (doall (for [^java.util.jar.JarEntry e (enumeration-seq (.entries jar))
                     :when (and (str/starts-with? (.getName e) "jobol/rt/") (not (.isDirectory e)))]
                 [(.getName e) (with-open [in (.getInputStream jar e)] (.readAllBytes in))]))))))

(defn- lib-entries
  "[path bytes] of a jar's files, without its manifest and signature files (they would not match)."
  [jar]
  (with-open [z (java.util.zip.ZipFile. (io/file jar))]
    (vec (for [^java.util.zip.ZipEntry e (enumeration-seq (.entries z))
               :let [p (.getName e)]
               :when (not (or (.isDirectory e) (= "META-INF/MANIFEST.MF" p)
                              (re-matches #"META-INF/[^/]+\.(?:SF|RSA|DSA|EC)" p)))]
           [p (with-open [in (.getInputStream z e)] (.readAllBytes in))]))))

(defn- merge-entries
  "The first entry for each path, except service registrations (META-INF/services), which add up."
  [entries]
  (let [merged (reduce (fn [m [p ^bytes bs]]
                         (cond
                           (not (contains? m p)) (assoc m p bs)
                           (str/starts-with? p "META-INF/services/")
                           (assoc m p (.getBytes (str (String. ^bytes (m p) "UTF-8") "\n" (String. bs "UTF-8")) "UTF-8"))
                           :else m))
                       {} entries)]
    (map (fn [p] [p (merged p)]) (distinct (map first entries)))))

(defn write-jar!
  "Writes a runnable jar: the given compilations, every program they CALL by literal name that is found
  as source in :call-paths (transitively), the jobol runtime, and the contents of the :libs jars (a
  JDBC driver, say). Main-Class is the first program.
  Returns {:file .. :programs [class names] :missing [CALLed names not found]}."
  [compiled-list jar-path {:keys [call-paths on-warnings libs] :as opts}]
  (let [warn (or on-warnings (constantly nil))
        all (loop [queue (vec compiled-list), done []]
              (if (empty? queue)
                done
                (let [have (set (mapcat #(map :class-name (programs-of %)) (concat done queue)))
                      wanted (remove have (mapcat :calls queue))
                      found (keep (fn [nm]
                                    (when-let [f (first (source-candidates call-paths nm))]
                                      (let [c (compile-file (str f) (dissoc opts :on-warnings :call-paths))]
                                        (warn (:warnings c))
                                        c)))
                                  (distinct wanted))]
                  (recur (vec found) (into done queue)))))
        classes (mapcat programs-of all)
        names (set (map :class-name classes))
        manifest (doto (java.util.jar.Manifest.)
                   (-> .getMainAttributes (.put java.util.jar.Attributes$Name/MANIFEST_VERSION "1.0"))
                   (-> .getMainAttributes (.put java.util.jar.Attributes$Name/MAIN_CLASS (:class-name (first classes)))))
        f (io/file jar-path)]
    (io/make-parents f)
    (with-open [out (java.util.jar.JarOutputStream. (io/output-stream f) manifest)]
      (doseq [[path ^bytes bs] (->> (concat (for [{:keys [class-name bytes]} classes] [(str class-name ".class") bytes])
                                            (runtime-entries)
                                            (mapcat lib-entries libs))
                                    merge-entries)]
        (.putNextEntry out (java.util.jar.JarEntry. ^String path))
        (.write out bs)
        (.closeEntry out)))
    {:file f
     :programs (mapv :class-name classes)
     :missing (vec (sort (remove names (mapcat :calls all))))}))

(defn run-compiled [compiled]
  (.invoke (.getMethod (load-class compiled) "run" (make-array Class 0)) nil (object-array 0)))
