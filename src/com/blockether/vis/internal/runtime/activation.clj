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

(defn- package-binding
  [{:keys [digest] :as descriptor} adapter]
  {:package descriptor :adapter (or adapter (process/make-adapter descriptor)) :digest digest})

(defn- register-package-adapter!
  [id]
  (when-let [descriptor (packages/descriptor id)]
    (when (and (some #{"session"} (get descriptor "roles"))
               (not (packages/operation-unavailable? descriptor :session)))
      (locking runtime/*adapters*
        (let [current (get @runtime/*adapters* id)
              previous (::package (meta current))]

          (cond (= previous descriptor) (package-binding descriptor current)
                (or previous (nil? current))
                (let [fresh (with-meta (process/make-adapter (packages/verify! descriptor))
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
             (register-package-adapter! (get descriptor "id")))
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
            (let [ref (try (artifact/claim! store id digest nil)
                            (catch Exception _ (packages/unavailable! id digest)))]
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

(defn reviewed-migration-binding!
  "Verify the saved pin and resolve the exact reviewed target. Do not change the saved pin."
  [id old-pin target-pin]
  (let [[version digest] (package-pin target-pin)]
    (when-not version (packages/unavailable! id target-pin))
    (if-let [[old-version old-digest] (package-pin old-pin)]
      (pinned-package! id old-version old-digest)
      (do (when-not (and (string? old-pin) (re-matches #"[0-9a-f]{64}" old-pin))
            (packages/unavailable! id old-pin))
          (try (artifact/verify-if-present! (or (:store @*boot-view*) (artifact/root)) id old-pin)
               (catch Exception _ (packages/unavailable! id old-pin)))))
    (let [target (pinned-package! id version digest)]
      (when-not (get-in target ["session" "state" "format_id"])
        (throw (ex-info "The approved runtime cannot save migrated session state."
                        {:type :runtime-state-migration :status 409 :runtime-id id})))
      (package-binding target nil))))

(defn- migration-target
  [id pin]
  (when pin
    (or (get-in (config/distribution-config) ["runtime_migrations" id pin])
        (get-in @*boot-view* [:migrations id pin]))))

(defn check-session-pin!
  "Check a stored pin before accepting new work. Return a binding only for a reviewed migration."
  [id pin]
  (if-let [target (migration-target id pin)]
    (reviewed-migration-binding! id pin target)
    (when pin
      (if-let [[version digest] (package-pin pin)]
        (do (pinned-package! id version digest) nil)
        (packages/unavailable! id pin)))))

(defn session-binding!
  "Resolve the exact saved runtime pin, or select a binding for a new session.
   Package pins store `version/digest`; legacy artifact pins store only the digest."
  [id pin]
  (if-let [[version digest] (package-pin pin)]
    (package-binding (pinned-package! id version digest) nil)
    (if pin
      (or (when (and (string? pin) (re-matches #"[0-9a-f]{64}" pin)) (restore-variant! id pin))
          (packages/unavailable! id pin))
      (or (register-package-adapter! id)
          (do (runtime/require-available! id)
              (or (get-in @*boot-view* [:active id])
                  (let [adapter (runtime/adapter {:runtime-id id})]
                    (when-let [previous (::package (meta adapter))]
                      (packages/unavailable! id (:digest previous)))
                    {:adapter adapter})))))))

(defn open-session-binding!
  "Select the reviewed target only when Vis can restore state before it saves the new pin."
  [id pin]
  (if-let [target (migration-target id pin)]
    (reviewed-migration-binding! id pin target)
    (if (or (nil? pin) (package-pin pin))
      (session-binding! id pin)
      (packages/unavailable! id pin))))

(defn stored-package-pin
  "Return the form of a package binding that the session store records."
  [{:keys [digest package]}]
  (when package (str (get package "version") "/" digest)))

(defn pin-session!
  "Retain the selected bytes before publishing the stored session row. Return the storage pin."
  [{:keys [digest package] :as ref}]
  (cond package (do (packages/pin! package) (stored-package-pin ref))
        digest (do (artifact/pin! (:store @*boot-view*) ref) digest)))

(defn- declared-migrations
  [descriptors]
  (into {}
        (keep (fn [{:strs [id version] :keys [digest] :as descriptor}]
                (when-let [pins (seq (packages/migration-sources descriptor))]
                  [id (zipmap pins (repeat (str version "/" digest)))])))
        descriptors))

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
              (register-package-adapter! (get descriptor "id"))
              ;; Keep the compiled session until the package declares the session role.
              (when-let [adapter (legacy/package-adapter descriptor)]
                (runtime/register! adapter))))
          (reset! *boot-view* {:store (artifact/root)
                               :migrations (declared-migrations descriptors)
                               :compiled {(:id (runtime/descriptor legacy/adapter)) legacy/adapter}
                               :variants {}})))))

(def ^:private boot-catalog (delay (load-boot-catalog!)))

(defn activate-boot-catalog! [] @boot-catalog)
