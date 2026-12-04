(ns build
  (:require [clojure.tools.build.api :as b]))

(defn javac
  "Compile the SQLite data source."
  [_]
  (b/javac {:basis (b/create-basis {:project "deps.edn"})
            :class-dir "target/classes"
            :javac-opts ["--release" "21" "-Xlint:all" "-Werror"]
            :src-dirs ["src/java"]}))
