;; Each Java package in `packages/` compiles when a consumer runs `clojure -X:deps prep`.
;; tools.deps skips the compile when the `:ensure` marker exists, so a marker that does not
;; change with the sources keeps stale classes on the classpath.
(ns com.blockether.vis.package-prep-test
  (:require [charred.api :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [lazytest.core :refer [defdescribe expect it]])
  (:import (com.blockether.vis.display DisplayPack)
           (java.io File)
           (java.nio.charset StandardCharsets)
           (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)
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

(defdescribe prep-marker-test
             (it "names each prep marker after the Java sources, so a changed source compiles again"
                 (expect (seq (java-packages)))
                 (doseq [^File dir (java-packages)]
                   (let [deps-file (io/file dir "deps.edn")
                         expected (str "target/prepared/" (source-digest dir))
                         ensure (-> deps-file
                                    slurp
                                    edn/read-string
                                    :deps/prep-lib
                                    :ensure)]

                     (expect (= expected ensure)
                             (str "Set :ensure in " deps-file " to \"" expected "\""))))))

(defn- sha256
  [^bytes content]
  (format "%064x" (BigInteger. 1 (.digest (MessageDigest/getInstance "SHA-256") content))))

(defn- file-sha256 [^File file] (sha256 (Files/readAllBytes (.toPath file))))

(defdescribe display-pack-test
             (it "names the display pack prep marker after the lock file"
                 (let [marker
                       (subs (file-sha256 (io/file "display-pack.lock")) 0 16)

                       ensure
                       (-> "packages/vis-display/deps.edn"
                           slurp
                           edn/read-string
                           :deps/prep-lib
                           :ensure)]

                   (expect (= (str "target/prepared/" marker) ensure))))
             (it "includes the registry on the JVM classpath"
                 (let [registry
                       (io/resource "META-INF/vis-display-pack/registry.json")

                       staged
                       (io/file "packages/vis-display/target/pack/registry.json")]

                   (expect (= (slurp staged) (slurp registry)))
                   (expect (= (file-sha256 staged) (DisplayPack/registrySha256)))))
             (it "includes the public highlighter on the JVM classpath"
                 (let [manifest
                       (json/read-json (slurp "packages/vis-display/target/pack/pack.json"))

                       resource
                       (io/resource "prism.min.js")]

                   (expect (some? resource))
                   (with-open [^java.io.InputStream in (io/input-stream resource)]
                     (expect (= (get-in manifest ["sha256" "public/prism.min.js"])
                                (sha256 (.readAllBytes in)))))))
             (it "rejects a change to an already staged file"
                 (let [source
                       (io/file "packages/vis-display/target/pack")

                       dir
                       (.toFile (Files/createTempDirectory "vis-display-pack-test"
                                                           (make-array FileAttribute 0)))]

                   (try (doseq [^File file (filter #(.isFile ^File %) (file-seq source))]
                          (let [dest (io/file dir (relative-path source file))]
                            (io/make-parents dest)
                            (io/copy file dest)))
                        (let [stage! #(shell/sh "bin/stage-display-pack" "--verify" (.getPath dir))]
                          (expect (zero? (:exit (stage!))))
                          (spit (io/file dir "display-pack.jar") "Changed file")
                          (let [{:keys [exit err]} (stage!)]
                            (expect (= 1 exit))
                            (expect (str/includes? err "Wrong file digest"))))
                        (finally (doseq [file (reverse (file-seq dir))]
                                   (io/delete-file file true)))))))
