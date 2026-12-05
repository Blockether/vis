;; Each Java package in `packages/` compiles when a consumer runs `clojure -X:deps prep`.
;; tools.deps skips the compile when the `:ensure` marker exists, so a marker that does not
;; change with the sources keeps stale classes on the classpath.
(ns com.blockether.vis.package-prep-test
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [lazytest.core :refer [defdescribe expect it]])
  (:import (java.io File)
           (java.nio.charset StandardCharsets)
           (java.nio.file Files)
           (java.security MessageDigest)))

(defn- relative-path
  ^String [^File root ^File f]
  (str/replace (str (.relativize (.toPath root) (.toPath f))) File/separator "/"))

(defn- source-digest
  "The name of a package's prep marker: SHA-256 over every file under `src/java` in
   path order, each as its relative path, a NUL byte, its content and a NUL byte; the
   first 16 hex digits."
  [^File package-dir]
  (let [root
        (io/file package-dir "src/java")

        digest
        (MessageDigest/getInstance "SHA-256")]

    (doseq [^File f (sort-by #(relative-path root %) (filter #(.isFile ^File %) (file-seq root)))]
      (.update digest (.getBytes (relative-path root f) StandardCharsets/UTF_8))
      (.update digest (byte-array 1))
      (.update digest (Files/readAllBytes (.toPath f)))
      (.update digest (byte-array 1)))
    (subs (format "%064x" (BigInteger. 1 (.digest digest))) 0 16)))

(defn- java-packages
  "Every package directory with Java sources."
  []
  (->> (.listFiles (io/file "packages"))
       (filter #(.isDirectory (io/file ^File % "src/java")))
       (sort-by #(.getName ^File %))))

(defdescribe
  prep-marker-test
  (it "names each prep marker after the Java sources, so a changed source compiles again"
      (expect (seq (java-packages)))
      (doseq [^File dir (java-packages)]
        (let [deps-file
              (io/file dir "deps.edn")

              expected
              (str "target/prepared/" (source-digest dir))

              ensure
              (-> deps-file slurp edn/read-string :deps/prep-lib :ensure)]

          (expect (= expected ensure)
                  (str "Set :ensure in " deps-file " to \"" expected "\""))))))
