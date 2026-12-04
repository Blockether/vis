(ns com.blockether.vis.internal.extension.approval
  "Store installer approval outside the scanned extension trees."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.util :as util])
  (:import [java.io DataOutputStream IOException InputStream OutputStream]
           [java.nio.charset StandardCharsets]
           [java.nio.file CopyOption Files LinkOption OpenOption Path StandardCopyOption]
           [java.nio.file.attribute BasicFileAttributes FileAttribute]
           [java.security DigestOutputStream MessageDigest]))

(set! *warn-on-reflection* true)

(def ^:private ^"[Ljava.nio.file.LinkOption;" no-follow
  (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))

(def ^:private ^"[Ljava.nio.file.OpenOption;" open-no-follow
  (into-array OpenOption [LinkOption/NOFOLLOW_LINKS]))

(def ^:private attributes (make-array FileAttribute 0))

(defn- invalid!
  []
  (throw (ex-info "The extension snapshot changed or exceeds its limits."
                  {:type ::invalid-snapshot :vis/user-error true})))

(defn- hash-file!
  [^DataOutputStream out ^Path file size ^bytes buffer]
  (with-open [in (Files/newInputStream file open-no-follow)]
    (loop [left (long size)]
      (let [n (.read in buffer)]
        (cond (and (neg? n) (zero? left)) nil
              (or (neg? n) (> n left)) (invalid!)
              :else (do (.write out buffer 0 n) (recur (- left n))))))))

(defn digest!
  "Hash the bounded snapshot, including its declaration and prepared files."
  [^Path root]
  (when-not (and (Files/isDirectory root no-follow)
                 (= root (.toRealPath root (make-array LinkOption 0))))
    (invalid!))
  (let [^MessageDigest digest
        (util/sha256-digest)

        buffer
        (byte-array 65536)]

    (with-open [entries
                (Files/walk root (make-array java.nio.file.FileVisitOption 0))

                out
                (DataOutputStream. (DigestOutputStream. (OutputStream/nullOutputStream) digest))]

      (let [files (->> (iterator-seq (.iterator entries))
                       (take 8195)
                       (sort-by str))]
        (when (> (count files) 8194) (invalid!))
        (reduce (fn [total ^Path file]
                  (let [^BasicFileAttributes attrs
                        (Files/readAttributes file BasicFileAttributes no-follow)
                        regular? (.isRegularFile attrs)
                        size (if regular? (.size attrs) 0)]

                    (when-not (and (or regular? (and (.isDirectory attrs) (not (.isOther attrs))))
                                   (<= size (- (* 321 1024 1024) (long total))))
                      (invalid!))
                    (.writeUTF out (str (.relativize root file)))
                    (.writeBoolean out regular?)
                    (.writeBoolean out (Files/isExecutable file))
                    (.writeLong out size)
                    (when regular? (hash-file! out file size buffer))
                    (+ (long total) size)))
                0
                files)))
    (util/bytes->hex (.digest digest))))

(defn- identity-data
  [id descriptor ^Path snapshot]
  {"path" (str snapshot)
   "runtime_id" id
   "runtime_version" (get descriptor "version")
   "runtime_digest" (:digest descriptor)})

(defn review!
  "Record the operator's explicit trust decision for the staged source."
  [id descriptor snapshot staged contract revision trust]
  (when-not (true? trust)
    (throw (ex-info "Review the source and pass --trust to install." {:vis/user-error true})))
  (assoc (identity-data id descriptor snapshot)
    "approved_by" (System/getProperty "user.name")
    "trust" true
    "bind_grants" "reviewed_code"
    "grants" (vec (get contract "grants"))
    "revision" revision
    "reviewed_digest" (digest! staged)))

(defn- file-path
  ^Path [^Path directory identity]
  (.resolve directory (str (util/sha256-hex (util/canonical-json identity)) ".json")))

(defn- catalog-path ^Path [] (.toPath (io/file (paths/extension-approvals-dir))))

(defn record!
  "Commit approval for a fully prepared snapshot. Return the new receipt path."
  ^Path [review digest]
  (let [directory
        (paths/ensure-extension-approvals-dir!)

        receipt
        (file-path directory
                   (select-keys review ["path" "runtime_id" "runtime_version" "runtime_digest"]))

        temporary
        (Files/createTempFile directory ".approval-" ".json" attributes)]

    (try (spit (.toFile temporary)
               (wire/json-str (assoc review "snapshot_digest" digest))
               :encoding
               "UTF-8")
         (Files/move temporary
                     receipt
                     (into-array CopyOption
                                 [StandardCopyOption/ATOMIC_MOVE
                                  StandardCopyOption/REPLACE_EXISTING]))
         (finally (Files/deleteIfExists temporary)))))

(defn receipt-path
  "Locate the catalog entry for this exact runtime and snapshot."
  ^Path [id descriptor snapshot]
  (file-path (catalog-path) (identity-data id descriptor snapshot)))

(defn- prepared-path
  ^Path [^Path path]
  (.resolveSibling path (str (.getFileName path) ".prepared")))

(defn- read-data
  [^Path path]
  (try (when (Files/isRegularFile path no-follow)
         (with-open [^InputStream in (Files/newInputStream path open-no-follow)]
           (let [bytes (.readNBytes in (inc (* 256 1024)))]
             (when (<= (alength bytes) (* 256 1024))
               (json/read-json (String. bytes StandardCharsets/UTF_8))))))
       (catch java.nio.file.NoSuchFileException _ nil)
       (catch RuntimeException _ nil)))

(defn- catalog?
  [^Path directory]
  (and (Files/isDirectory directory no-follow)
       (= directory (.toRealPath directory (make-array LinkOption 0)))))

(defn- move-record!
  [^Path from ^Path to]
  (Files/move from
              to
              (into-array CopyOption
                          [StandardCopyOption/ATOMIC_MOVE StandardCopyOption/REPLACE_EXISTING])))

(defn restore!
  "Restore the approvals removed by an aborted transaction."
  [receipts]
  (doseq [path receipts]
    (move-record! (prepared-path path) path)))

(defn retire!
  "Remove approval for every runtime release of this snapshot. Keep the frozen hashes."
  [id snapshot]
  (let [directory
        (catalog-path)

        retired
        (volatile! [])]

    (when (catalog? directory)
      (try (with-open [entries (Files/newDirectoryStream directory "*.json")]
             (doseq [^Path path entries
                     :let [data (read-data path)]
                     :when (and (= id (get data "runtime_id"))
                                (= (str snapshot) (get data "path"))
                                (= path
                                   (file-path directory
                                              (select-keys data
                                                           ["path" "runtime_id" "runtime_version"
                                                            "runtime_digest"]))))]

               (move-record! path (prepared-path path))
               (vswap! retired conj path)))
           (catch Throwable t
             (try (restore! @retired)
                  (catch Throwable rollback-error (.addSuppressed t rollback-error)))
             (throw t))))
    @retired))

(defn- read-record
  [id descriptor ^Path snapshot retired?]
  (try (let [directory
             (catalog-path)

             identity
             (identity-data id descriptor snapshot)

             receipt
             (file-path directory identity)]

         (when (and descriptor (catalog? directory))
           (let [data (read-data (if retired? (prepared-path receipt) receipt))]
             (when (and (true? (get data "trust"))
                        (= "reviewed_code" (get data "bind_grants"))
                        (util/non-blank-string? (get data "approved_by"))
                        (= identity (select-keys data (keys identity)))
                        (= (get data "snapshot_digest") (digest! snapshot)))
               data))))
       (catch IOException _ nil)
       (catch RuntimeException _ nil)))

(defn receipt
  "Return approval only for the active snapshot and its exact runtime and bytes."
  [id descriptor ^Path snapshot]
  (let [current
        (.resolve (.getParent snapshot) "current")

        active?
        #(and (Files/isSymbolicLink current)
              (= (.getFileName snapshot) (Files/readSymbolicLink current)))]

    (try (when (active?)
           (let [data (read-record id descriptor snapshot false)]
             (when (active?) data)))
         (catch IOException _ nil))))

(defn frozen-preparation
  "Return hashes for an inactive snapshot. This is not an approval to load it."
  [id descriptor snapshot]
  (read-record id descriptor snapshot true))
