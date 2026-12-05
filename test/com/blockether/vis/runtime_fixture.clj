(ns com.blockether.vis.runtime-fixture
  "Files from `bin/stage-runtime-packages --fixtures target/runtime-fixtures`."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.internal.runtime.process :as process])
  (:import [java.io File]))

(def ^:private directory (io/file "target/runtime-fixtures"))

(defn- find-archive ^File [dir id]
  (let [file (io/file dir id "package.tar.gz")]
    (when (.isFile file) file)))

(defn- find-source-file ^File [dir id name]
  (let [file (io/file dir id "source" name)]
    (when-not (.isFile file)
      (throw (ex-info "Run bin/stage-runtime-packages --fixtures target/runtime-fixtures."
                      {:file (str file)})))
    file))

(defn archive ^File [id] (find-archive directory id))

(defn source-file ^File [id name] (find-source-file directory id name))

(defn unpack!
  "Extract a staged test package into a private directory."
  [archive ^File dir]
  (.mkdirs dir)
  (let [{:keys [exit err]} (shell/sh "tar" "-xzf" (str archive) "-C" (str dir))]
    (when-not (zero? (long exit))
      (throw (ex-info "Cannot unpack the staged runtime." {:error err}))))
  dir)

(defn package-adapter!
  "Unpack and register a staged session package in the caller's test registry."
  [archive dir]
  (process/make-adapter (packages/register! (unpack! archive dir))))
