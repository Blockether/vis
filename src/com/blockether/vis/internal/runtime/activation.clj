(ns com.blockether.vis.internal.runtime.activation
  "Bind the runtime packages discovered at process start."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.runtime.artifact :as artifact]
            [com.blockether.vis.internal.runtime.babashka :as babashka]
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

(defn- register-package-adapter!
  [compiled id]
  (when-let [descriptor (packages/descriptor id)]
    (when (and (some #{"session"} (get descriptor "roles")) (not (contains? compiled id)))
      (locking runtime/*adapters*
        (when-not (some #(= id (:id %)) (runtime/descriptors))
          (runtime/register! (process/make-adapter descriptor)))))))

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

(defn session-binding!
  "Resolve the pin of an existing session or select a binding for a new session.
   Digests do not cross the public API."
  [id digest]
  (if digest
    (or (restore-variant! id digest)
        (throw (ex-info "The pinned session runtime is not available in this build"
                        {:status 409 :type :runtime-unavailable :runtime-id id})))
    (do (register-package-adapter! (:compiled @*boot-view*) id)
        (runtime/require-available! id)
        (or (get-in @*boot-view* [:active id]) {:adapter (runtime/adapter {:runtime-id id})}))))

(defn pin-session!
  "Retain the selected bytes before publishing the durable session row."
  [{:keys [digest] :as ref}]
  (when digest (artifact/pin! (:store @*boot-view*) ref))
  digest)

(defn- load-boot-catalog! []
  (locking *boot-view*
    (or @*boot-view*
        (let [root (io/file (paths/vis-home) "runtimes")
              descriptors (when (.exists root) (packages/discover! root))]
          (doseq [descriptor descriptors]
            ;; Remove this bridge when the session worker uses the common protocol.
            (if-let [adapter (babashka/package-adapter descriptor)]
              (runtime/register! adapter)
              (register-package-adapter! nil (get descriptor "id"))))
          (reset! *boot-view* {:store (artifact/root) :variants {}})))))
(def ^:private boot-catalog (delay (load-boot-catalog!)))

(defn activate-boot-catalog! [] @boot-catalog)
