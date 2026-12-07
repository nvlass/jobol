(ns build
  (:require [clojure.tools.build.api :as b]))

(def class-dir "target/classes")
(def basis (delay (b/create-basis {:project "deps.edn"})))

(defn clean [_]
  (b/delete {:path "target"}))

(defn javac [_]
  (b/javac {:src-dirs ["src/java"]
            :class-dir class-dir
            :basis @basis
            :javac-opts ["--release" "17" "-proc:none"]}))

(defn uber [_]
  (clean nil)
  (javac nil)
  (b/copy-dir {:src-dirs ["src" "resources"] :target-dir class-dir})
  (b/compile-clj {:basis @basis :ns-compile '[jobol.main] :class-dir class-dir})
  (b/uber {:class-dir class-dir
           :uber-file "target/jobol.jar"
           :basis @basis
           :main 'jobol.main}))
