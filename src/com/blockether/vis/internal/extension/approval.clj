(ns com.blockether.vis.internal.extension.approval
  "Store installer approval outside the scanned extension trees."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.util :as util])
  (:import [java.io DataOutputStream File IOException InputStream OutputStream]
           [java.nio.charset StandardCharsets]
           [java.nio.file CopyOption Files LinkOption OpenOption Path StandardCopyOption
            StandardOpenOption]
           [java.nio.file.attribute BasicFileAttributes FileAttribute]
           [java.security DigestOutputStream MessageDigest]
           [java.util.regex Pattern]))

(set! *warn-on-reflection* true)

(def ^:private ^"[Ljava.nio.file.LinkOption;" no-follow
  (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))

(def ^:private ^"[Ljava.nio.file.OpenOption;" open-no-follow
  (into-array OpenOption [LinkOption/NOFOLLOW_LINKS]))

(def ^:private ^"[Ljava.nio.file.LinkOption;" follow (make-array LinkOption 0))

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
  ([root] (digest! root nil))
  ([^Path root artifact]
   (when (and artifact (not (document/valid? "runtime-protocol" "prepared_artifact" artifact)))
     (invalid!))
   (when-not (and (Files/isDirectory root no-follow)
                  (= root (.toRealPath root (make-array LinkOption 0))))
     (invalid!))
   (let [^MessageDigest digest
         (util/sha256-digest)

         buffer
         (byte-array 65536)

         ;; Keep the old combined bound for receipts that predate artifact reports.
         max-entries
         (if artifact (+ 4100 (get artifact "entries")) 8194)

         max-bytes
         (if artifact (+ (* 65 1024 1024) (get artifact "bytes")) (* 321 1024 1024))]

     (with-open [entries
                 (Files/walk root (make-array java.nio.file.FileVisitOption 0))

                 out
                 (DataOutputStream. (DigestOutputStream. (OutputStream/nullOutputStream) digest))]

       (let [files (->> (iterator-seq (.iterator entries))
                        (take (inc max-entries))
                        (sort-by str))]
         (when (> (count files) max-entries) (invalid!))
         (reduce (fn [total ^Path file]
                   (let [^BasicFileAttributes attrs
                         (Files/readAttributes file BasicFileAttributes no-follow)
                         regular? (.isRegularFile attrs)
                         size (if regular? (.size attrs) 0)]

                     (when-not (and (or regular? (and (.isDirectory attrs) (not (.isOther attrs))))
                                    (<= size (- max-bytes (long total))))
                       (invalid!))
                     (.writeUTF out (str (.relativize root file)))
                     (.writeBoolean out regular?)
                     (.writeBoolean out (Files/isExecutable file))
                     (.writeLong out size)
                     (when regular? (hash-file! out file size buffer))
                     (+ (long total) size)))
                 0
                 files)))
     (util/bytes->hex (.digest digest)))))

(defn- identity-data
  [id descriptor ^Path snapshot]
  {"path" (str snapshot)
   "runtime_id" id
   "runtime_version" (get descriptor "version")
   "runtime_digest" (:digest descriptor)})

(defn host-path
  "The path used by the installer, not an extension or session environment."
  []
  (System/getenv "PATH"))

(defn- refuse-executable!
  [name message]
  (throw (ex-info (str "Executable " name ": " message)
                  {:type ::executable-refused :executable name :vis/user-error true})))

(defn- executable-path
  ^Path [^Path path]
  (try (when (.isAbsolute path)
         (let [real (.toRealPath path follow)]
           (when (and (Files/isRegularFile real no-follow) (Files/isExecutable real)) real)))
       (catch IOException _ nil)))

(defn- executable-digest!
  [name ^Path file]
  (try
    (let [^BasicFileAttributes before
          (Files/readAttributes file BasicFileAttributes ^"[Ljava.nio.file.LinkOption;" no-follow)

          digest
          (util/sha256-digest)]

      (when-not (and (.isRegularFile before) (<= (.size before) (* 256 1024 1024)))
        (refuse-executable! name "Use a regular file of at most 256 MiB."))
      (with-open [out (DataOutputStream. (DigestOutputStream. (OutputStream/nullOutputStream)
                                                              digest))]
        (hash-file! out file (.size before) (byte-array 65536)))
      (let [^BasicFileAttributes after (Files/readAttributes file
                                                             BasicFileAttributes
                                                             ^"[Ljava.nio.file.LinkOption;"
                                                             no-follow)]
        (when-not (and (= (.fileKey before) (.fileKey after))
                       (= (.lastModifiedTime before) (.lastModifiedTime after))
                       (= file (executable-path file)))
          (invalid!)))
      (util/bytes->hex (.digest digest)))
    (catch clojure.lang.ExceptionInfo error
      (if (= ::invalid-snapshot (:type (ex-data error)))
        (refuse-executable! name "The file changed during review. Install again with --trust.")
        (throw error)))
    (catch IOException _
      (refuse-executable! name "Cannot read the file. Install again with --trust."))))

(defn- resolve-executables!
  [declaration]
  (let [rows
        (get declaration "executables")

        directories
        (str/split (or (host-path) "") (re-pattern (Pattern/quote File/pathSeparator)))

        names
        (map #(get % "name") rows)]

    (when-let [duplicate (some (fn [[name n]]
                                 (when (> n 1) name))
                               (frequencies names))]
      (refuse-executable! duplicate "Declare each name only once."))
    (mapv (fn [{:strs [name] :as row}]
            (let [path (or (some #(when-not (str/blank? %)
                                    (executable-path (.toPath (io/file % name))))
                                 directories)
                           (refuse-executable! name "No executable file on the host PATH."))]
              (assoc row
                "path" (str path)
                "sha256" (executable-digest! name path))))
          rows)))

(defn workspace-grant?
  "True for the grant row that names the active session workspace."
  [grant]
  (= "${workspace}" (get grant "path")))

(defn workspace-request
  "Return the declaration's workspace request."
  [declaration]
  (some #(when (workspace-grant? %) %) (get declaration "grants")))

(defn review-grants!
  "Review launch grants without changing the approved snapshot digest."
  [approved declaration]
  (let [request (workspace-request declaration)]
    (cond-> approved
      request (assoc "workspace_grant" request)
      (seq (get declaration "executables"))
      (assoc "executables" (resolve-executables! declaration)))))

(defn review!
  "Record the operator's explicit trust decision for the staged source."
  [id descriptor snapshot staged contract revision trust]
  (when-not (true? trust)
    (throw (ex-info "Review the source and pass --trust to install." {:vis/user-error true})))
  (review-grants! (assoc (identity-data id descriptor snapshot)
                    "approved_by" (System/getProperty "user.name")
                    "trust" true
                    "bind_grants" "reviewed_code"
                    "grants" (vec (get contract "grants"))
                    "revision" revision
                    "reviewed_digest" (digest! staged))
                  contract))

(defn- file-path
  ^Path [^Path directory identity]
  (.resolve directory (str (util/sha256-hex (util/canonical-json identity)) ".json")))

(defn- catalog-path ^Path [] (.toPath (io/file (paths/extension-approvals-dir))))

(defn- write-data!
  [^Path directory ^Path receipt data]
  (let [temporary (Files/createTempFile directory ".approval-" ".json" attributes)]
    (try (spit (.toFile temporary) (wire/json-str data) :encoding "UTF-8")
         (Files/move temporary
                     receipt
                     (into-array CopyOption
                                 [StandardCopyOption/ATOMIC_MOVE
                                  StandardCopyOption/REPLACE_EXISTING]))
         (finally (Files/deleteIfExists temporary)))))

(defn record!
  "Commit approval for a fully prepared snapshot. Return the new receipt path."
  ^Path [review digest]
  (let [directory
        (paths/ensure-extension-approvals-dir!)

        receipt
        (file-path directory
                   (select-keys review ["path" "runtime_id" "runtime_version" "runtime_digest"]))]

    (write-data! directory receipt (assoc review "snapshot_digest" digest))))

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
           (let [bytes (.readNBytes in (inc (* 2 1024 1024)))]
             (when (<= (alength bytes) (* 2 1024 1024))
               (json/read-json (String. bytes StandardCharsets/UTF_8))))))
       (catch java.nio.file.NoSuchFileException _ nil)
       (catch RuntimeException _ nil)))

(def ^:private loose-lock (Object.))

(defn loose-receipts
  "Read loose review records without creating the approval directory."
  []
  (let [directory (catalog-path)]
    (when (Files/isDirectory directory no-follow)
      (with-open [records (Files/newDirectoryStream directory "loose-*.json")]
        (into [] (keep read-data) records)))))

(defn- loose-path
  ^Path [^Path directory key]
  (.resolve directory (str "loose-" (util/sha256-hex (util/canonical-json key)) ".json")))

(defn loose-receipt
  "Read the record for a loose source and runtime."
  [key]
  (read-data (loose-path (catalog-path) key)))

(defn update-loose!
  "Serially update one loose review. A failed operation does not change it."
  [key f]
  (locking loose-lock
    (let [directory
          (paths/ensure-extension-approvals-dir!)

          target
          (loose-path directory key)

          lock-path
          (.resolve directory ".loose.lock")]

      (with-open [channel
                  (java.nio.channels.FileChannel/open lock-path
                                                      (into-array java.nio.file.OpenOption
                                                                  [StandardOpenOption/CREATE
                                                                   StandardOpenOption/WRITE
                                                                   LinkOption/NOFOLLOW_LINKS]))

                  _lock
                  (.lock channel)]

        (let [prior
              (read-data target)

              result
              (f prior)]

          (when (and result (not= prior result)) (write-data! directory target result))
          result)))))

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
                        (= (get data "snapshot_digest")
                           (digest! snapshot (get data "prepared_artifact"))))
               data))))
       (catch IOException _ nil)
       (catch RuntimeException _ nil)))

(defn active-snapshot?
  "True when the package's current pointer names the exact snapshot."
  [^Path snapshot]
  (let [current (.resolve (.getParent snapshot) "current")]
    (try (= (.getFileName snapshot) (Files/readSymbolicLink current))
         (catch IOException _ false))))

(defn receipt
  "Return approval only for the active snapshot and its exact runtime and bytes."
  [id descriptor ^Path snapshot]
  (when (active-snapshot? snapshot)
    (let [data (read-record id descriptor snapshot false)]
      (when (active-snapshot? snapshot) data))))

(defn approved-workspace-mode
  "Return the reviewed workspace mode for this exact installed declaration."
  [descriptor snapshot declaration]
  (when-let [request (workspace-request declaration)]
    (let [approved (receipt (get descriptor "id") descriptor snapshot)]
      (when (= request (get approved "workspace_grant")) (get request "mode")))))

(defn frozen-preparation
  "Return hashes for an inactive snapshot. This is not an approval to load it."
  [id descriptor snapshot]
  (read-record id descriptor snapshot true))

(defn verified-executables!
  "Return verified executable paths from a reviewed receipt and a declaration."
  [approved declaration]
  (when-let [rows (seq (get declaration "executables"))]
    (let [by-name (into {} (map (juxt #(get % "name") identity)) (get approved "executables"))]
      (into {}
            (map (fn [{:strs [name reason]}]
                   (let [{:strs [path sha256] :as row} (get by-name name)]
                     (when-not (and (string? path) (= reason (get row "reason")))
                       (refuse-executable! name
                                           "No installer approval. Install again with --trust."))
                     (let [file (.toPath (io/file path))]
                       (when-not (and (= file (executable-path file))
                                      (= sha256 (executable-digest! name file)))
                         (refuse-executable!
                           name
                           "The approved file changed or is missing. Install again with --trust."))
                       [name path]))))
            rows))))

(defn executable-paths!
  "Return a worker's verified executable paths. The declaration grants nothing."
  [descriptor ^Path snapshot declaration]
  (when (seq (get declaration "executables"))
    (verified-executables! (receipt (get descriptor "id") descriptor snapshot) declaration)))
