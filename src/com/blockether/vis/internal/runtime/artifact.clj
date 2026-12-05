(ns com.blockether.vis.internal.runtime.artifact
  "The content store for first-party guest runtime packages."
  (:require [clojure.java.io :as io]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.util :as util])
  (:import [java.io File InputStream OutputStream]
           [java.nio.file CopyOption Files LinkOption Path StandardCopyOption]
           [java.nio.file.attribute FileAttribute]
           [java.security DigestInputStream MessageDigest]))

(set! *warn-on-reflection* true)

(defn root ^File [] (io/file (paths/vis-home) "runtime-artifacts"))

(defonce ^:private claim-users (atom {}))

(defn verify!
  [^File archive id digest]
  (when-not (Files/isRegularFile (.toPath archive)
                                 (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
    (throw (ex-info "Selected runtime package is missing" {:runtime-id id})))
  (let [^MessageDigest sha (util/sha256-digest)]
    (with-open [^InputStream in (DigestInputStream. (io/input-stream archive) sha)]
      (.transferTo in (OutputStream/nullOutputStream)))
    (when-not (= digest (util/bytes->hex (.digest sha)))
      (throw (ex-info "Selected runtime package digest does not match" {:runtime-id id}))))
  archive)

(defn- artifact-dir
  ^File [store id digest]
  (when-not (and (string? id)
                 (re-matches #"[a-z][a-z0-9-]*" id)
                 (string? digest)
                 (re-matches #"[0-9a-f]{64}" digest))
    (throw (ex-info "Invalid runtime artifact ref" {:runtime-id id})))
  (io/file store (str id "." digest)))

(defn verify-if-present!
  "Verify an old archive if it exists. Migration does not load it."
  [store id digest]
  (let [archive (io/file (artifact-dir store id digest) "package.tar.gz")]
    (when-not (Files/notExists (.toPath archive) (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
      (verify! archive id digest))))

(defn- directory?
  [^File dir]
  (Files/isDirectory (.toPath dir) (into-array LinkOption [LinkOption/NOFOLLOW_LINKS])))

(defn- delete-tree!
  [^File dir]
  (when (directory? dir)
    (doseq [^File file (.listFiles dir)]
      (if (directory? file) (delete-tree! file) (Files/deleteIfExists (.toPath file))))
    (Files/deleteIfExists (.toPath dir))))

(defn claim!
  "Resolve and claim an exact ref in one store transaction. If supplied, source
   is from the installer's immutable release view. Copy and verify before publish."
  [^File store id digest source]
  (let [store (.getCanonicalFile store)]
    (paths/with-claim-lock
      store
      (fn []
        (let [dir (artifact-dir store id digest)
              archive (io/file dir "package.tar.gz")
              claim-id (random-uuid)]

          (if (directory? dir)
            (verify! archive id digest)
            (let [stage (.toFile (Files/createTempDirectory (.toPath (io/file store))
                                                            ".stage."
                                                            (make-array FileAttribute 0)))
                  staged (io/file stage "package.tar.gz")]

              (try (when-not (and source (.isFile ^File source))
                     (throw (ex-info "Selected runtime package is missing" {:runtime-id id})))
                   (io/copy source staged)
                   (verify! staged id digest)
                   (Files/move (.toPath stage)
                               (.toPath dir)
                               (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE]))
                   (finally (delete-tree! stage)))))
          (paths/claim-dir-required! dir)
          (swap! claim-users update dir (fnil conj #{}) claim-id)
          {:runtime-id id :digest digest :archive archive :claim-id claim-id})))))

(defn release!
  "Release one user's claim. The OS claim stays until the last user stops."
  [^File store {:keys [runtime-id digest claim-id]}]
  (let [store (.getCanonicalFile store)]
    (paths/with-claim-lock store
                           (fn []
                             (let [dir (artifact-dir store runtime-id digest)
                                   users (get @claim-users dir)]

                               (when (contains? users claim-id)
                                 (if (= 1 (count users))
                                   (do (paths/release-dir-claim! dir)
                                       (swap! claim-users dissoc dir))
                                   (swap! claim-users update dir disj claim-id))))))))

(defn pin!
  "Keep a ref for durable session rows. Keep this marker even after session
   deletion: session stores can be offline, copied or restored from backup."
  [^File store {:keys [runtime-id digest claim-id]}]
  (let [store (.getCanonicalFile store)]
    (paths/with-claim-lock store
                           (fn []
                             (let [dir (artifact-dir store runtime-id digest)]
                               (when-not (contains? (get @claim-users dir) claim-id)
                                 (throw (ex-info "A session requires a claimed runtime artifact"
                                                 {:runtime-id runtime-id})))
                               (.createNewFile (io/file dir "session-pin")))))))

(defn collect!
  "Reclaim unpinned cache copies after their last process dies. Release copies
   referenced by selection and rollback live outside this cache. Hold the lock
   through deletion; rename first so recovery never resolves a half-deleted ref."
  [^File store]
  (let [store (.getCanonicalFile store)]
    (when (directory? store)
      (paths/with-claim-lock
        store
        (fn []
          (reduce (fn [counts ^File dir]
                    (let [name (.getName dir)]
                      (cond (and (directory? dir) (re-matches #"\.(stage|trash)\..+" name))
                            (do (delete-tree! dir) counts)
                            (and (directory? dir)
                                 (re-matches #"[a-z][a-z0-9-]*\.[0-9a-f]{64}" name)
                                 (not (.exists (io/file dir "session-pin")))
                                 (not= :held (paths/claim-state dir)))
                            (let [trash (.toFile (Files/createTempDirectory
                                                   (.toPath store)
                                                   ".trash."
                                                   (make-array FileAttribute 0)))
                                  ^Path target (.toPath (io/file trash "artifact"))
                                  bytes (.length (io/file dir "package.tar.gz"))]

                              (Files/move (.toPath dir)
                                          target
                                          (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE]))
                              (delete-tree! trash)
                              (-> counts
                                  (update :deleted inc)
                                  (update :bytes + bytes)))
                            :else counts)))
                  {:deleted 0 :bytes 0}
                  (.listFiles store)))))))
