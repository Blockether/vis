(ns com.blockether.vis.internal.extension.loose-source
  "Bound, verify, and stage one loose extension file. Never run source."
  (:require [clojure.java.io :as io]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.internal.extension.declaration :as declaration]
            [com.blockether.vis.internal.extension.implementation :as implementation]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [com.blockether.vis.internal.util :as util])
  (:import [java.io File InputStream]
           [java.nio.file Files LinkOption StandardOpenOption]
           [java.nio.file.attribute FileAttribute]))

(set! *warn-on-reflection* true)

(def ^:private no-follow (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))

(def ^:private source-bytes
  (delay (get-in (document/schema-document "runtime-protocol")
                 ["$defs" "discover_source_bytes" "const"])))

(defn read!
  "Read one regular file into a bounded source record. Refuse links to files."
  [^File file]
  (let [entry (.getName file)
        directory (.getCanonicalFile (.getParentFile (.getAbsoluteFile file)))
        path (.toPath (io/file directory entry))]

    (when-not (and (document/valid? "runtime-protocol" "discover_entry" entry)
                   (Files/isRegularFile path no-follow))
      (implementation/refuse! "Use a regular file for a loose extension." {:entry entry}))
    (with-open [^InputStream in (Files/newInputStream path no-follow)]
      (let [source (.readNBytes in (inc (long @source-bytes)))]
        (when (> (alength source) (long @source-bytes))
          (implementation/refuse! "A loose extension exceeds 1 MiB." {:entry entry}))
        {:path (str path)
         :source-dir (.getPath directory)
         :entry entry
         :bytes source
         :digest (util/sha256-hex source)}))))

(defn snapshot!
  "Make a private package root that contains only the checked source bytes."
  ^File [{:keys [entry bytes]}]
  (let [directory
        (Files/createTempDirectory "vis-loose-" (make-array FileAttribute 0))

        file
        (.toFile directory)]

    (try (Files/write (.resolve directory ^String entry)
                      ^bytes bytes
                      ^"[Ljava.nio.file.OpenOption;"
                      (into-array java.nio.file.OpenOption
                                  [StandardOpenOption/CREATE_NEW StandardOpenOption/WRITE]))
         (.getCanonicalFile file)
         (catch Exception t (checkpoint/delete-tree! file) (throw t)))))

(defn delete-snapshot!
  "Remove a private package root after the worker stops."
  [^File root]
  (checkpoint/delete-tree! root))

(defn validate!
  "Check that a discovery reply describes only the source."
  [runtime-id entry contract]
  (declaration/validate! contract)
  (when-not (and (= runtime-id (get contract "runtime" runtime-id))
                 (= {runtime-id entry} (get contract "implementations")))
    (implementation/refuse! "A discovered declaration must select its own source file." {}))
  contract)

(defn confined-contract
  "Keep requests in the wire declaration, but do not grant them to a loose file."
  [contract]
  (dissoc contract "grants" "env" "executables"))
