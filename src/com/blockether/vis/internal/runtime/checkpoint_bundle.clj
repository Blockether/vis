(ns com.blockether.vis.internal.runtime.checkpoint-bundle
  "Stream package checkpoint archives between the socket and the revision store."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [com.blockether.vis.internal.util :as util])
  (:import (java.io InputStream OutputStream RandomAccessFile)
           (java.nio ByteBuffer ByteOrder)
           (java.nio.charset StandardCharsets)
           (java.nio.file Files LinkOption OpenOption)
           (java.util.zip ZipEntry ZipFile ZipInputStream ZipOutputStream)))

(set! *warn-on-reflection* true)

(defn limit
  "Read a byte limit for a checkpoint transfer."
  [definition]
  (long (get-in (document/schema-document "runtime-protocol") ["$defs" definition "maximum"])))

(defn with-file!
  "Run `f` with a private temporary file and remove it after use."
  [f]
  (let [dir (paths/create-private-dirs! (io/file (paths/temp-dir)
                                                 (str "vis-state-" (random-uuid))))]
    (try (f (io/file (.toFile dir) "state.zip"))
         (finally (checkpoint/delete-tree! (.toFile dir))))))

(defn- check!
  [definition value]
  (when-not (document/valid-json? "runtime-protocol" definition value)
    (throw (checkpoint/snapshot-fault :invalid-bundle)))
  value)

(defn- index-entries
  [{:strs [source values] :as manifest}]
  (check! "checkpoint_bundle" manifest)
  (when (> (reduce + 0 (map #(get % "size") (vals values))) (limit "checkpoint_total_bytes"))
    (throw (checkpoint/snapshot-fault :artifact-size)))
  (assoc (reduce (fn [by-file row]
                   (let [file (str (get row "digest") ".bin")]
                     (when (and (contains? by-file file) (not= row (get by-file file)))
                       (throw (checkpoint/snapshot-fault :invalid-bundle)))
                     (assoc by-file file row)))
                 {}
                 (vals values))
    (get source "path") source))

(defn- copy-artifact!
  "Copy the declared bytes, then check EOF and the digest without buffering the artifact."
  [^InputStream in ^OutputStream out {:strs [size digest]}]
  (let [buf
        (byte-array 65536)

        blake?
        (= 32 (count digest))

        blake
        (when blake? (org.bouncycastle.crypto.digests.Blake2bDigest. 128))

        sha
        (when-not blake? (util/sha256-digest))]

    (loop [left (long size)]
      (when (pos? left)
        (let [n (.read in buf 0 (int (min left (alength buf))))]
          (when (neg? n) (throw (checkpoint/snapshot-fault :artifact-size)))
          (.write out buf 0 n)
          (if blake? (.update blake buf (int 0) n) (.update sha buf 0 n))
          (recur (- left n)))))
    (when-not (= -1 (.read in)) (throw (checkpoint/snapshot-fault :artifact-size)))
    (let [hash (if blake?
                 (let [bytes (byte-array 16)]
                   (.doFinal blake bytes (int 0))
                   bytes)
                 (.digest sha))]
      (when-not (= digest (util/bytes->hex hash))
        (throw (checkpoint/snapshot-fault :artifact-digest))))))

(defn- read-bytes!
  [^InputStream in max-bytes]
  (let [raw (.readNBytes in (int (inc max-bytes)))]
    (when (> (alength raw) max-bytes) (throw (checkpoint/snapshot-fault :artifact-size)))
    raw))

(defn- utf8!
  [^bytes raw]
  (str (.decode (.newDecoder StandardCharsets/UTF_8) (ByteBuffer/wrap raw))))

(defn- require-entry!
  [^ZipInputStream zip expected]
  (when-not (= expected
               (some-> (.getNextEntry zip)
                       .getName))
    (throw (checkpoint/snapshot-fault :invalid-bundle))))

(defn- check-directory!
  "Bound the central directory before ZipFile loads it into memory."
  [archive]
  (with-open [file (RandomAccessFile. ^java.io.File archive "r")]
    (let [end (- (.length file) 22)
          raw (byte-array 22)
          buffer (doto (ByteBuffer/wrap raw) (.order ByteOrder/LITTLE_ENDIAN))]
      (when (neg? end) (throw (checkpoint/snapshot-fault :invalid-bundle)))
      (.seek file end)
      (.readFully file raw)
      (let [n (.getShort buffer 10)
            size (.getInt buffer 12)
            start (.getInt buffer 16)]
        (when-not (and (= 0x06054b50 (.getInt buffer 0))
                       (zero? (.getInt buffer 4))
                       (= n (.getShort buffer 8))
                       (<= 2 n (+ 2 (get-in (document/schema-document "runtime-protocol")
                                            ["$defs" "checkpoint_bundle" "properties" "values" "maxProperties"])))
                       (<= (* 46 n) size (limit "checkpoint_directory_bytes"))
                       (pos? start)
                       (= end (+ start size))
                       (zero? (.getShort buffer 20)))
          (throw (checkpoint/snapshot-fault :invalid-bundle)))))))

(defn stage!
  "Verify a sealed archive and stage its source and blobs without publishing them."
  [archive sid previous format]
  (check-directory! archive)
  (with-open [directory
              (ZipFile. ^java.io.File archive)

              zip
              (ZipInputStream. (io/input-stream archive))]

    (require-entry! zip "manifest.json")
    (let [{:strs [source] :as manifest}
          (json/read-json (utf8! (read-bytes! zip (limit "checkpoint_manifest_bytes"))))

          entries
          (index-entries manifest)

          file
          (get source "path")

          raw
          (do (require-entry! zip file) (read-bytes! zip (get source "size")))]

      (let [files (into #{"manifest.json"} (keys entries))]
        (when-not (and (= (count files) (.size directory))
                       (every? #(.getEntry directory ^String %) files))
          (throw (checkpoint/snapshot-fault :invalid-bundle))))
      (when-not (and (= (alength ^bytes raw) (get source "size"))
                     (= (get source "digest") (checkpoint/digest-bytes (get source "digest") raw)))
        (throw (checkpoint/snapshot-fault :artifact-digest)))
      (utf8! raw)
      (checkpoint/stage! sid
                         previous
                         format
                         file
                         (limit "checkpoint_source_bytes")
                         raw
                         (fn [dir _ _]
                           (loop [remaining (dissoc entries file)]
                             (if-let [entry (.getNextEntry zip)]
                               (let [file (.getName entry)
                                     {:strs [digest] :as row} (get remaining file)]

                                 (when-not row (throw (checkpoint/snapshot-fault :invalid-bundle)))
                                 (let [target (checkpoint/blob-file dir digest)]
                                   (paths/create-private-dirs! (.getParentFile target))
                                   (with-open [out (io/output-stream target)]
                                     (copy-artifact! zip out row)))
                                 (recur (dissoc remaining file)))
                               (when (seq remaining)
                                 (throw (checkpoint/snapshot-fault :invalid-bundle)))))
                           (select-keys manifest ["values" "inventory" "omissions"]))))))

(defn export-transfer!
  "Copy a verified opaque migration result from a pinned revision."
  [archive sid rev row]
  (let [{:strs [size digest]} row]
    (when-not (and (integer? size) (<= 1 size checkpoint/migration-limit))
      (throw (checkpoint/snapshot-fault :artifact-size)))
    (with-open [in (Files/newInputStream (.toPath (checkpoint/blob-file (checkpoint/revision-dir sid rev) digest))
                                        (into-array OpenOption [LinkOption/NOFOLLOW_LINKS]))
                out (io/output-stream archive)]
      (copy-artifact! in out row))
    {:bundle archive}))

(defn export-revision!
  "Write verified state from a pinned revision to `archive`. Return an opaque transfer marker."
  [archive sid rev format]
  (when rev
    (let [dir
          (checkpoint/revision-dir sid rev)

          manifest
          (checkpoint/read-manifest sid rev format)

          manifest
          (merge {"inventory" {} "omissions" {}}
                 (select-keys manifest ["source" "values" "inventory" "omissions"]))

          entries
          (index-entries manifest)

          source
          (get-in manifest ["source" "path"])

          raw
          (util/utf8 (util/json-str manifest))]

      (when (> (alength raw) (limit "checkpoint_manifest_bytes"))
        (throw (checkpoint/snapshot-fault :artifact-size)))
      (with-open [zip (ZipOutputStream. (io/output-stream archive))]
        (.putNextEntry zip (ZipEntry. "manifest.json"))
        (.write zip raw)
        (.closeEntry zip)
        (doseq [file (cons source (remove #{source} (keys entries)))]
          (.putNextEntry zip (ZipEntry. ^String file))
          (with-open [in (Files/newInputStream (.toPath (io/file dir file))
                                               (into-array OpenOption [LinkOption/NOFOLLOW_LINKS]))]
            (copy-artifact! in zip (get entries file)))
          (.closeEntry zip)))
      {:bundle archive})))
