(ns com.blockether.vis.runtime-fixture
  "Files from `bin/stage-runtime-packages --fixtures target/runtime-fixtures`."
  (:require [clojure.java.io :as io])
  (:import [java.io File]))

(def ^:private directory (io/file "target/runtime-fixtures"))

(defn archive ^File [id]
  (let [file (io/file directory id "package.tar.gz")]
    (when (.isFile file) file)))

(defn source-file ^File [id name]
  (let [file (io/file directory id "source" name)]
    (when-not (.isFile file)
      (throw (ex-info "Run bin/stage-runtime-packages --fixtures target/runtime-fixtures."
                      {:file (str file)})))
    file))
