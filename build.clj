(ns build
  (:require [clojure.string :as str]
            [clojure.tools.build.api :as b]))

(def class-dir "target/classes")
(def basis (delay (b/create-basis {:project "deps.edn"})))
(def version (str/trim (slurp "resources/jobol/version.txt")))

(defn clean [_]
  (b/delete {:path "target"}))

(defn javac [_]
  (b/javac {:src-dirs ["src/java"]
            :class-dir class-dir
            :basis @basis
            :javac-opts ["--release" "17" "-proc:none"]}))

(defn uber
  "target/jobol.jar: compiler, runtime and their dependencies."
  [_]
  (clean nil)
  (javac nil)
  (b/copy-dir {:src-dirs ["src" "resources"] :target-dir class-dir})
  ;; AOT with the JVM running this build: classes compiled on Java 21+ can reference Java 21 types
  ;; (java.util.SequencedCollection) and then fail on 17. Build releases on Java 17.
  (b/compile-clj {:basis @basis :ns-compile '[jobol.main] :class-dir class-dir
                  :java-cmd (str (System/getProperty "java.home") "/bin/java")})
  (b/uber {:class-dir class-dir
           :uber-file "target/jobol.jar"
           :basis @basis
           :main 'jobol.main}))

(defn rt-jar
  "target/jobol-rt-VERSION.jar: only the runtime (jobol.rt), all a compiled program needs. No dependencies."
  [_]
  (let [dir "target/rt-classes"]
    (b/delete {:path dir})
    (b/javac {:src-dirs ["src/java"] :class-dir dir :javac-opts ["--release" "17" "-proc:none"]})
    (b/copy-file {:src "LICENSE" :target (str dir "/META-INF/LICENSE")})
    (b/jar {:class-dir dir :jar-file (str "target/jobol-rt-" version ".jar")})))

(defn dist
  "target/dist/jobol-VERSION/: bin/ launchers, lib/jobol.jar, LICENSE, README.md; plus the runtime jar.
  Archive it with tar to keep the launcher executable."
  [_]
  (uber nil)
  (rt-jar nil)
  (let [dir (str "target/dist/jobol-" version)]
    (b/copy-file {:src "target/jobol.jar" :target (str dir "/lib/jobol.jar")})
    (doseq [f ["bin/jobol" "bin/jobol.cmd" "LICENSE" "README.md"]]
      (b/copy-file {:src f :target (str dir "/" f)}))
    (b/process {:command-args ["chmod" "+x" (str dir "/bin/jobol")]})
    (println "built" dir "and" (str "target/jobol-rt-" version ".jar"))))
