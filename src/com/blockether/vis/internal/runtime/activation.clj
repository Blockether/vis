(ns com.blockether.vis.internal.runtime.activation
  "Bind the runtime packages discovered at process start."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.runtime.artifact :as artifact]
            [com.blockether.vis.internal.runtime.babashka :as legacy]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.internal.runtime.process :as process]
            [com.blockether.vis.internal.session.runtime :as runtime])
  (:import [java.io File]))

(def ^:dynamic *boot-view*
  "Process view. A delayed production boot resolves it only once."
  (atom nil))

(defn- package-ref
  [package-dir]
  (let [catalog (some-> package-dir
                        (io/file "catalog"))]
    (when (and catalog (.isFile ^File catalog))
      ;; The longest row has 40 ID bytes, a space, 64 digest bytes and CRLF.
      (when (> (.length ^File catalog) 107)
        (throw (ex-info "Runtime package catalog is too large" {})))
      (if-let [[_ id digest] (re-matches #"([a-z][a-z0-9-]{0,39}) ([0-9a-f]{64})"
                                         (str/trim (slurp catalog :encoding "UTF-8")))]
        {:runtime-id id :digest digest :source (io/file package-dir (str id ".tar.gz"))}
        (throw (ex-info "Invalid runtime package catalog" {}))))))

(defn- artifact-adapter
  [compiled {:keys [runtime-id] :as ref}]
  (let [variant (runtime/new-variant compiled ref)]
    (when-not (and (not (identical? variant compiled))
                   (= runtime-id (:id (runtime/descriptor variant))))
      (throw (ex-info "Invalid runtime variant" {:runtime-id runtime-id})))
    variant))

(defn- make-package-adapter
  [descriptor]
  ;; Remove this bridge when the session worker uses the common protocol.
  (or (legacy/package-adapter descriptor) (process/make-adapter descriptor)))

(defn- package-binding
  [{:keys [digest] :as descriptor} adapter]
  {:package descriptor :adapter (or adapter (make-package-adapter descriptor)) :digest digest})

(defn- register-package-adapter!
  [compiled id]
  (when-let [descriptor (packages/descriptor id)]
    (when (and (some #{"session"} (get descriptor "roles"))
               (not (packages/operation-unavailable? descriptor :session))
               (not (contains? compiled id)))
      (locking runtime/*adapters*
        (let [current (get @runtime/*adapters* id)
              previous (::package (meta current))]

          (cond (= previous descriptor) (package-binding descriptor current)
                (or previous (nil? current))
                (let [fresh (with-meta (make-package-adapter (packages/verify! descriptor))
                              {::package descriptor})]
                  (if previous (swap! runtime/*adapters* assoc id fresh) (runtime/register! fresh))
                  (package-binding descriptor fresh))))))))

(defn activate!
  "Verify the next boot catalog and register approved session packages.
   Start with a fresh process view to observe a different installer selection."
  ([package-dir adapters] (activate! package-dir adapters (artifact/root)))
  ([package-dir adapters store]
   (locking *boot-view*
     (or @*boot-view*
         (let [{:keys [runtime-id digest source]}
               (package-ref package-dir)

               candidate
               (when runtime-id
                 ;; An unsupported catalog must neither publish nor claim anything.
                 (artifact/verify! source runtime-id digest)
                 (let [compiled (get adapters runtime-id)]
                   (when-not (and compiled (= runtime-id (:id (runtime/descriptor compiled))))
                     (throw (ex-info "This build has no adapter for the selected runtime"
                                     {:runtime-id runtime-id})))
                   (let [ref (artifact/claim! store runtime-id digest source)]
                     (try (let [adapter (if (satisfies? runtime/ArtifactVariants compiled)
                                          (artifact-adapter compiled ref)
                                          compiled)]
                            (runtime/install! adapter ref)
                            (runtime/register! adapter)
                            (assoc ref :adapter adapter))
                          (catch Throwable t
                            (try (artifact/release! store ref)
                                 (catch Throwable release (.addSuppressed t release)))
                            (throw t))))))]

           (doseq [descriptor (packages/descriptors)]
             (register-package-adapter! adapters (get descriptor "id")))
           (reset! *boot-view* {:active (if candidate {runtime-id candidate} {})
                                :store store
                                :compiled adapters
                                :variants {}}))))))

(defn- restore-variant!
  [id digest]
  (locking *boot-view*
    (let [{:keys [store compiled active variants]} @*boot-view*
          adapter (or (get compiled id) (runtime/adapter {:runtime-id id}))]
      (or (when (= digest (get-in active [id :digest])) (get active id))
          (get variants [id digest])
          (when (satisfies? runtime/ArtifactVariants adapter)
            (let [ref (artifact/claim! store id digest nil)]
              (try
                (let [variant (artifact-adapter adapter ref)]
                  (runtime/install! variant ref)
                  (let [ready (assoc ref :adapter variant)]
                    (swap! *boot-view* assoc-in [:variants [id digest]] ready)
                    ready))
                (catch Throwable t
                  (try (artifact/release! store ref)
                       (catch Throwable release (.addSuppressed t release)))
                   (throw t)))))))))

(defn package-pin
  "Return the version and digest of a stored package pin, or nil."
  [pin]
  (when (string? pin)
    (when-let [[_ version digest] (re-matches #"(?s)(.{1,80})/([0-9a-f]{64})" pin)]
      [version digest])))

(defn- pinned-package!
  [id version digest]
  (if-let [descriptor (packages/descriptor id version digest)]
    (do (packages/require-operation! descriptor :session)
        (packages/verify! descriptor))
    (packages/unavailable! id digest)))

(declare reviewed-migration-binding!)

(defn- distribution-runtime? [id]
  (= id (get (config/distribution-config) "runtime")))

(defn- distribution-migration!
  [id pin]
  (let [target (get-in (config/distribution-config) ["runtime_migrations" id pin])]
    (reviewed-migration-binding! id pin target)))

(defn check-session-pin!
  "Check that a stored package pin still resolves before accepting new work."
  [id pin]
  (if-let [[version digest] (package-pin pin)]
    (pinned-package! id version digest)
    (when (and pin (distribution-runtime? id))
      (distribution-migration! id pin))))

(defn session-binding!
  "Resolve the exact saved runtime pin, or select a binding for a new session.
   Package pins store `version/digest`; legacy artifact pins store only the digest."
  [id pin]
  (if-let [[version digest] (package-pin pin)]
    (package-binding (pinned-package! id version digest) nil)
    (if pin
      (if (distribution-runtime? id)
        (distribution-migration! id pin)
        (or (when (and (string? pin) (re-matches #"[0-9a-f]{64}" pin)) (restore-variant! id pin))
            (throw (ex-info "The pinned session runtime is not available in this build"
                            {:status 409 :type :runtime-unavailable :runtime-id id}))))
      (or (register-package-adapter! (:compiled @*boot-view*) id)
          (do (runtime/require-available! id)
              (or (get-in @*boot-view* [:active id])
                  (let [adapter (runtime/adapter {:runtime-id id})]
                    (when-let [previous (::package (meta adapter))]
                      (packages/unavailable! id (:digest previous)))
                    {:adapter adapter})))))))

(defn reviewed-migration-binding!
  "Resolve an exact approved target without changing the saved pin. The caller
   supplies the reviewed mapping, and only publishes it after state migration."
  [id old-digest target-pin]
  (let [[version digest] (package-pin target-pin)]
    (when-not version (packages/unavailable! id old-digest))
    (when-not (and (string? old-digest) (re-matches #"[0-9a-f]{64}" old-digest))
      (packages/unavailable! id old-digest))
    (let [store (or (:store @*boot-view*) (artifact/root))
          ref (try (artifact/claim! store id old-digest nil)
                   (catch Exception _ (packages/unavailable! id old-digest)))]

      (try (package-binding (pinned-package! id version digest) nil)
           (finally (artifact/release! store ref))))))

(defn stored-package-pin
  "Return the form of a package binding that the session store records."
  [{:keys [digest package]}]
  (when package (str (get package "version") "/" digest)))

(defn pin-session!
  "Retain the selected bytes before publishing the stored session row. Return the storage pin."
  [{:keys [digest package] :as ref}]
  (cond package (do (packages/pin! package) (stored-package-pin ref))
        digest (do (artifact/pin! (:store @*boot-view*) ref) digest)))

(defn- load-boot-catalog!
  []
  (locking *boot-view*
    (or @*boot-view*
        (let [root
              (io/file (paths/vis-home) "runtimes")

              descriptors
              (when (.exists root) (packages/discover! root))]

          (doseq [descriptor descriptors]
            (if (some #{"session"} (get descriptor "roles"))
              (register-package-adapter! nil (get descriptor "id"))
              ;; Keep the compiled session until the package declares the session role.
              (when-let [adapter (legacy/package-adapter descriptor)]
                (runtime/register! adapter))))
          (reset! *boot-view* {:store (artifact/root) :variants {}})))))

(def ^:private boot-catalog (delay (load-boot-catalog!)))

(defn activate-boot-catalog! [] @boot-catalog)
