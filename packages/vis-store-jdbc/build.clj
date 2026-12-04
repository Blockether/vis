(ns build
  (:require [clojure.edn :as edn]
            [clojure.tools.build.api :as b]))

(defn javac
  "Compile the SQLite data source."
  [_]
  (b/delete {:path "target"})
  (b/javac {:basis (b/create-basis {:project "deps.edn"})
            :class-dir "target/classes"
            :javac-opts ["--release" "21" "-Xlint:all" "-Werror"]
            :src-dirs ["src/java"]})
  (b/write-file {:path (-> (slurp "deps.edn")
                           edn/read-string
                           :deps/prep-lib
                           :ensure)
                 :string ""}))
