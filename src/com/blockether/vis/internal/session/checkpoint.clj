(ns com.blockether.vis.internal.session.checkpoint
  "Host storage for committed runtime revisions. A single atomic catalog owns
   every live and turn reference; a session pin protects the revision files."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.util :as util]
            [taoensso.telemere :as tel]))

(defonce ^:private ^java.util.concurrent.ConcurrentHashMap defs-locks
  (java.util.concurrent.ConcurrentHashMap.))

(defn ^:no-doc defs-lock
  "The one lock of `session-id`'s snapshot files. Persist, checkpoint, fork and delete
   hold it, so a fork never reads a snapshot that a block writes."
  ^java.util.concurrent.locks.ReentrantLock [session-id]
  (.computeIfAbsent defs-locks
                    (str session-id)
                    (reify
                      java.util.function.Function
                        (apply [_ _] (java.util.concurrent.locks.ReentrantLock.)))))

(defmacro with-defs-lock
  "Run `body` while this process holds the [[defs-lock]] of `session-id`."
  [session-id & body]
  `(let [lock# (defs-lock ~session-id)]
     (.lock lock#)
     (try ~@body (finally (.unlock lock#)))))

(defn snapshot-dir [sid]
  (io/file (str (paths/sandbox-defs-file (str sid)) ".snapshot")))

(defn snapshot-catalog-file ^java.io.File [sid]
  (io/file (snapshot-dir sid) "catalog.json"))

(defmacro with-snapshot-lock
  "The OS lock pins files against collection in other gateway processes. Its file
   must survive session deletion so waiters always lock the same inode."
  [sid & body]
  `(with-defs-lock ~sid
     (let [dir# ^java.io.File (snapshot-dir ~sid)]
       (paths/create-private-dirs! dir#)
       (with-open [channel# (paths/open-private-lock! (.toPath (io/file dir# "lock")))
                   pin# (.lock ^java.nio.channels.FileChannel channel#)]
         ~@body))))

(defn snapshot-fault [reason]
  (ex-info "Runtime snapshot is not usable" {:snapshot-error reason}))

(defn read-catalog [sid]
  (let [f (snapshot-catalog-file sid)]
    (if (.isFile f)
      (let [body (json/read-json (slurp f :encoding "UTF-8"))]
        (if (= 1 (get body "schema")) body (throw (snapshot-fault :incompatible-catalog))))
      {"schema" 1 "epoch" 0})))

(defn write-catalog! [sid catalog]
  (paths/spit-private! (snapshot-catalog-file sid) (util/json-str catalog)
                       :fsync? false :atomic? true))

(defn revision-dir [sid rev]
  (when-not (and (string? rev) (re-matches #"[0-9a-f-]{36}" rev))
    (throw (snapshot-fault :invalid-revision)))
  (io/file (snapshot-dir sid) "revisions" rev))

(defn blob-file ^java.io.File [dir digest]
  (when-not (and (string? digest) (re-matches #"[0-9a-f]{32}|[0-9a-f]{64}" digest))
    (throw (snapshot-fault :invalid-digest)))
  (io/file dir (str digest ".bin")))

(defn digest-bytes [digest ^bytes raw]
  (if (= 32 (count digest))
    (let [hash (org.bouncycastle.crypto.digests.Blake2bDigest. 128)
          out (byte-array 16)]
      (.update hash raw (int 0) (alength raw))
      (.doFinal hash out (int 0))
      (util/bytes->hex out))
    (util/sha256-hex raw)))

(defn read-artifact ^bytes [file size limit digest]
  (when-not (and (integer? size) (<= 0 size limit))
    (throw (snapshot-fault :artifact-size)))
  (with-open [^java.io.InputStream stream (io/input-stream file)]
    (let [raw (.readNBytes stream (int (inc (long size))))]
      (when-not (and (= size (alength raw)) (= digest (digest-bytes digest raw)))
        (throw (snapshot-fault :artifact-digest)))
      raw)))

(defn link-file!
  "Make `target` the same file as `source` with an atomic replace. A hard link shares
   the data. A filesystem without hard links gets a copy, and one without atomic moves
   a plain replace, like [[paths/spit-private!]]."
  [^java.io.File source ^java.io.File target]
  (let [src
        (.toPath source)

        dst
        (.toPath target)]

    (when-not (and (.exists target) (java.nio.file.Files/isSameFile src dst))
      (paths/create-private-dirs! (.getParentFile target))
      (let [tmp
            ;; A link keeps the mtime of its source, so the name holds the age by which
            ;; housekeeping judges a leftover.
            (.resolveSibling dst
                             (str "." (.getFileName dst)
                                  ".tmp-" (System/currentTimeMillis)
                                  "-" (java.util.UUID/randomUUID)))

            ^"[Ljava.nio.file.CopyOption;" keep-mode
            (into-array java.nio.file.CopyOption [java.nio.file.StandardCopyOption/COPY_ATTRIBUTES])

            copy!
            #(java.nio.file.Files/copy src tmp keep-mode)

            move!
            (fn [^java.nio.file.CopyOption option]
              (java.nio.file.Files/move tmp dst (into-array java.nio.file.CopyOption [option])))]

        (try (try (java.nio.file.Files/createLink tmp src)
                  (catch UnsupportedOperationException _ (copy!))
                  (catch java.io.IOException _ (copy!)))
             (try (move! java.nio.file.StandardCopyOption/ATOMIC_MOVE)
                  (catch java.nio.file.AtomicMoveNotSupportedException _
                    (move! java.nio.file.StandardCopyOption/REPLACE_EXISTING)))
             (finally (java.nio.file.Files/deleteIfExists tmp)))))))

(defn stage-blob! [dir prior cap ^bytes raw]
  (when (> (alength raw) (long cap)) (throw (snapshot-fault :artifact-size)))
  (let [digest (util/sha256-hex raw)
        file (blob-file dir digest)]
    (when-not (.isFile file)
      (if-let [old (when prior (blob-file prior digest))]
        (if (.isFile old)
          (do (read-artifact old (alength raw) cap digest) (link-file! old file))
          (paths/spit-private! file raw :fsync? false))
        (paths/spit-private! file raw :fsync? false)))
    {"digest" digest "size" (alength raw)}))

(defn delete-tree!
  "Delete `f` and everything under it."
  [^java.io.File f]
  (doseq [^java.io.File e (reverse (file-seq f))]
    (io/delete-file e true)))

(defn collect-revisions! [sid catalog]
  (let [kept (into #{(get catalog "live")}
                   (concat (vals (get catalog "turns"))
                           (map #(get % "revision") (get catalog "receipts"))
                           (get catalog "migration_backups")))]
    (doseq [f (.listFiles (io/file (snapshot-dir sid) "revisions"))
            :when (not (contains? kept (.getName ^java.io.File f)))]
      (delete-tree! f))))

(defn begin-snapshot!
  "Admit this invocation before its block runs. A later admission replaces authority,
   even in the same worker. `turn-run` is the run identity, not its stored turn ID."
  [sid turn-run generation]
  (when (and sid generation)
    (try
      (with-snapshot-lock sid
        (let [catalog (read-catalog sid)
              owner {"session_id" (str sid) "turn_run" (str turn-run)
                     "invocation_id" (str (random-uuid))
                     "worker_generation" generation
                     "epoch" (get catalog "epoch") "expected_revision" (get catalog "live")}]
          (when-not (get catalog "deleted")
            (write-catalog! sid (assoc catalog "owner" owner))
            owner)))
      (catch Exception e
        (tel/log! {:level :warn :id ::snapshot-admission-failed
                   :data {:session-id (str sid)
                          :cause (or (:snapshot-error (ex-data e)) (.getSimpleName (class e)))}})
        nil))))

(defn snapshot-receipt
  "Return a retained receipt, or `:unavailable` once its query window ends."
  [sid owner]
  (try
    (with-snapshot-lock sid
      (let [catalog (read-catalog sid)]
        (or (some #(when (= (get % "invocation_id") (get owner "invocation_id")) %)
                  (get catalog "receipts"))
            {"status" "unavailable" "revision" (get catalog "live")})))
    (catch Exception _ {"status" "unavailable" "revision" nil})))

(defn fence-session-defs!
  "Close snapshot admission for a deleted session. The tombstone survives file cleanup."
  [sid]
  (with-snapshot-lock sid
    (let [catalog (read-catalog sid)]
      (when-not (get catalog "deleted")
        (write-catalog! sid {"schema" 1 "epoch" (inc (get catalog "epoch")) "deleted" true})))))

(defn delete-session-state!
  "Fence new publications and remove the saved bytes for a deleted session."
  [sid]
  (when sid
    (fence-session-defs! sid)
    (with-snapshot-lock sid
      (io/delete-file (io/file (paths/sandbox-defs-file (str sid))) true)
      (run! delete-tree! [(io/file (paths/sandbox-spill-dir (str sid)))
                           (io/file (paths/sandbox-turns-dir (str sid)))
                           (io/file (snapshot-dir sid) "revisions")]))))

(defn checkpoint-receipt [status revision turn-id first-turn? omitted owner]
  {:status status :revision revision :first-turn? first-turn?
   :omissions omitted :turn-id turn-id :invocation-id (get owner "invocation_id")})

(defn publish-receipt! [sid catalog receipt]
  (let [wire (into {} (map (fn [[k v]] [(str/replace (name k) "-" "_")
                                        (if (keyword? v) (name v) v)])) receipt)
        catalog (update catalog "receipts" #(vec (take-last 16 (conj (vec %) wire))))]
    (write-catalog! sid (dissoc catalog "owner"))
    receipt))

(defn- log-publication-failure! [sid receipt reason]
  (tel/log! {:level :warn :id ::snapshot-publication-failed
             :data {:session-id (str sid) :status (:status receipt) :cause reason}})
  receipt)

(defn- snapshot-cause [e phase]
  ;; Guest exception text can include session data. Log only the reason code or class.
  (or (:snapshot-error (ex-data e)) (str phase ": " (.getSimpleName (class e)))))

(defn publish!
  "Stage `capture!` under the session pin. Publish only for this invocation and
   while the host's terminal-state gate permits it. The adapter returns a staged
   manifest or nil; `committed!` may update its capture cache after publication.
   Use `:partial` for a settled block error, `true` for normal publication, or
   `false` to refuse publication."
  [sid turn-id generation owner while-current! publish-mode live? capture! committed!]
  (if-not owner
    {:status :unavailable :revision nil}
    (try
      (with-snapshot-lock sid
        (let [catalog (read-catalog sid)
              previous (get catalog "live")
              stale? (or (not= owner (get catalog "owner"))
                         (not= previous (get owner "expected_revision"))
                         (not= (get catalog "epoch") (get owner "epoch"))
                         (not= (str sid) (get owner "session_id"))
                         (not= generation (get owner "worker_generation"))
                         (get catalog "deleted"))
              receipt #(checkpoint-receipt % previous turn-id false {} owner)]
          (cond
            stale? (if publish-mode
                     (log-publication-failure! sid (receipt :unavailable) :stale-invocation)
                     (receipt :unavailable))
            (not publish-mode) (publish-receipt! sid catalog (receipt :refused))
            (not (live?)) (log-publication-failure! sid (receipt :unavailable) :worker-retired)
            :else
            (let [[status candidate] (try (if-let [manifest (capture! previous)]
                                            [:staged manifest]
                                            [:refused :capture-unavailable])
                                          (catch Exception e [:failed (snapshot-cause e "Capture")]))]
              (if-not (= status :staged)
                (log-publication-failure! sid (publish-receipt! sid catalog (receipt status)) candidate)
                (let [rev (get candidate "revision")
                      omissions (get candidate "omissions")
                      turn (some-> turn-id str not-empty)
                      first-turn? (and turn (not (contains? (get catalog "turns") turn)))
                      selected (cond-> (assoc catalog "live" rev)
                                 turn (assoc-in ["turns" turn] rev))
                      status (cond
                               (or (= :partial publish-mode) (seq omissions)) :partial
                               (= rev previous) :unchanged
                               :else :committed)
                      result (checkpoint-receipt status rev turn-id (boolean first-turn?) omissions owner)]
                  (if (while-current!
                        (fn []
                          (when (live?) (publish-receipt! sid selected result))))
                    (do (committed!)
                        (try (collect-revisions! sid (read-catalog sid)) (catch Exception _ nil))
                        result)
                    (do (when (not= previous rev) (delete-tree! (revision-dir sid rev)))
                        (log-publication-failure! sid (publish-receipt! sid catalog (receipt :refused))
                                                  :publication-gate-closed)))))))))
      (catch Exception e
        (log-publication-failure! sid {:status :failed :revision (get owner "expected_revision")}
                                  (snapshot-cause e "Publication"))))))

(defn- load-manifest [sid rev]
  (json/read-json (slurp (io/file (revision-dir sid rev) "manifest.json") :encoding "UTF-8")))

(defn- manifest-matches? [manifest rev format]
  (= (assoc format "revision" rev) (select-keys manifest (conj (vec (keys format)) "revision"))))

(defn read-manifest
  "Require the saved revision to match the adapter's format exactly."
  [sid rev format]
  (let [manifest (load-manifest sid rev)]
    (when-not (manifest-matches? manifest rev format)
      (throw (snapshot-fault :incompatible-manifest)))
    manifest))

(defn stage!
  "Stage one revision. Capture writes value blobs through `stage-blob!` and
   returns their inventory; the host writes native helper source and metadata."
  [sid previous format source-file source-limit ^bytes raw capture!]
  (when-not (and (re-matches #"helpers\.[a-z0-9]+" source-file)
                 (<= (alength raw) (long source-limit)))
    (throw (snapshot-fault :incompatible-source)))
  (let [rev (str (random-uuid))
        dir (revision-dir sid rev)
        prior (when previous (revision-dir sid previous))
        old (when previous (read-manifest sid previous format))
        digest (util/sha256-hex raw)
        source {"path" source-file "encoding" "utf-8" "size" (alength raw) "digest" digest}]
    (try
      (let [manifest (merge (capture! dir prior old) format {"revision" rev "source" source})]
        (if (= (dissoc manifest "revision") (dissoc old "revision"))
          (do (delete-tree! dir) old)
          (do (if (= source (get old "source"))
                (let [old-file (io/file prior source-file)]
                  (read-artifact old-file (alength raw) source-limit digest)
                  (link-file! old-file (io/file dir source-file)))
                (paths/spit-private! (io/file dir source-file) raw :fsync? false))
              (paths/spit-private! (io/file dir "manifest.json") (util/json-str manifest) :fsync? false)
              manifest)))
      (catch Throwable e (delete-tree! dir) (throw e)))))

(defn read-live
  "Read one pinned catalog and materialize its bytes before releasing the pin."
  [sid read!]
  (with-snapshot-lock sid
    (let [catalog (read-catalog sid)]
      (when (get catalog "deleted") (throw (snapshot-fault :deleted)))
      [(get catalog "epoch") (read! (get catalog "live"))])))

(defn read-source
  "Read and verify a single native source file in a pinned revision."
  [dir manifest source-file limit]
  (let [{size "size" digest "digest" file "path" encoding "encoding"} (get manifest "source")]
    (when-not (= [source-file "utf-8"] [file encoding])
      (throw (snapshot-fault :incompatible-source)))
    (String. (read-artifact (io/file dir file) size limit digest)
             java.nio.charset.StandardCharsets/UTF_8)))

(def migration-limit (* 256 1024 1024))

(defn- read-transfer
  [dir {digest "digest" size "size"}]
  (read-artifact (blob-file dir digest) size migration-limit digest))

(defn- read-values
  [dir manifest]
  (into {}
        (map (fn [[nm {digest "digest" size "size"}]]
               [nm (read-artifact (blob-file dir digest) size (* 16 1024 1024) digest)]))
        (get manifest "values")))

(defn read-revision-state
  "Read verified data from an exact, pinned revision."
  [sid rev format]
  (when rev
    (let [dir
          (revision-dir sid rev)

          manifest
          (read-manifest sid rev format)]

      (if-let [transfer (get manifest "transfer")]
        {:transfer (read-transfer dir transfer) :manifest manifest}
        (let [source-file (get-in manifest ["source" "path"])]
          (when-not (and (string? source-file) (re-matches #"helpers\.[a-z0-9]+" source-file))
            (throw (snapshot-fault :incompatible-source)))
          {:source (read-source dir manifest source-file (* 4 1024 1024))
           :values (read-values dir manifest)
           :manifest manifest})))))

(defn read-state
  "Read verified native source and opaque value blobs from one live manifest."
  [sid format source-file]
  (second (read-live sid
                     (fn [rev]
                       (when-let [state (read-revision-state sid rev format)]
                         (when-not (= source-file (get-in state [:manifest "source" "path"]))
                           (throw (snapshot-fault :incompatible-source)))
                         state)))))

(defn fork!
  "Copy the selected committed revisions while pinning both sessions. Call inside
   the destination DB transaction, before making the destination visible."
  [source-id target-id turn-ids whole? format]
  (let [[a b] (sort [(str source-id) (str target-id)])]
    (when (= a b) (throw (snapshot-fault :same-session)))
    (with-snapshot-lock a
      (with-snapshot-lock b
        (let [source (read-catalog source-id)
              target (read-catalog target-id)
              refs (get source "turns")
              pruned (set (get source "pruned"))
              prefix (keep (fn [[from to]]
                             (when-let [rev (get refs (str from))] [from (str to) rev])) turn-ids)
              [from _ live] (last prefix)
              after (if from (next (drop-while #(not= from (first %)) turn-ids)) turn-ids)
              live (or live (when (and whole? (empty? refs) (empty? pruned)) (get source "live")))]
          (when (or (get source "deleted") (get target "deleted")) (throw (snapshot-fault :deleted)))
          (when (some (comp pruned str first) after) (throw (snapshot-fault :checkpoint-pruned)))
          (try (doseq [rev (distinct (keep identity (cons live (map last prefix))))]
                 (let [dir (revision-dir source-id rev)
                       dst (revision-dir target-id rev)
                       manifest (read-manifest source-id rev format)
                       {file "path"} (get manifest "source")]

                   (when-not (and (string? file) (re-matches #"helpers\.[a-z0-9]+" file))
                     (throw (snapshot-fault :incompatible-source)))
                   (read-source dir manifest file (* 4 1024 1024))
                   (doseq [[_ {size "size" digest "digest"}] (get manifest "values")]
                     (let [blob (blob-file dir digest)]
                       (read-artifact blob size (* 16 1024 1024) digest)
                       (link-file! blob (blob-file dst digest))))
                   (when-let [{digest "digest" :as transfer} (get manifest "transfer")]
                     (read-transfer dir transfer)
                     (link-file! (blob-file dir digest) (blob-file dst digest)))
                   (link-file! (io/file dir file) (io/file dst file))
                   (link-file! (io/file dir "manifest.json") (io/file dst "manifest.json"))))
               (let [catalog (-> target
                                 (dissoc "owner")
                                 (assoc "live" live
                                        "turns" (into {} (map #(subvec % 1)) prefix)))]
                 (write-catalog! target-id catalog)
                 (try (collect-revisions! target-id catalog) (catch Exception _ nil))
                 true)
               (catch Exception e
                 (try (collect-revisions! target-id target) (catch Exception _ nil))
                 (throw e))))))))

(defn prune-turns!
  "Remove older turn references and collect revisions that no retained reference pins."
  [sid ordered-turns keep-count]
  (with-snapshot-lock sid
    (let [catalog (read-catalog sid)
          refs (get catalog "turns")
          drops (remove (set (take-last keep-count (distinct ordered-turns))) (keys refs))]
      (when (seq drops)
        (let [updated (-> catalog
                          (update "turns" #(apply dissoc % drops))
                          (update "pruned" #(vec (into (set %) drops))))]
          (write-catalog! sid updated)
          (collect-revisions! sid updated))))))
