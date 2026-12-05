(ns com.blockether.vis.internal.runtime.activation
  "Bind the runtime packages discovered at process start."
  (:require [clojure.java.io :as io]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.runtime.artifact :as artifact]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.internal.runtime.process :as process]
            [com.blockether.vis.internal.session.runtime :as runtime]))

(def ^:dynamic *boot-view*
  "Process view. A delayed production boot resolves it only once."
  (atom nil))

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
          (try (artifact/verify-if-present! (artifact/root) id old-pin)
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
      (packages/unavailable! id pin)
      (or (register-package-adapter! id)
          (do (runtime/require-available! id)
              (let [adapter (runtime/adapter {:runtime-id id})]
                (when-let [previous (::package (meta adapter))]
                  (packages/unavailable! id (:digest previous)))
                {:adapter adapter}))))))

(defn open-session-binding!
  "Select the reviewed target only when Vis can restore state before it saves the new pin."
  [id pin]
  (if-let [target (migration-target id pin)]
    (reviewed-migration-binding! id pin target)
    (session-binding! id pin)))

(defn stored-package-pin
  "Return the form of a package binding that the session store records."
  [{:keys [digest package]}]
  (when package (str (get package "version") "/" digest)))

(defn pin-session!
  "Retain the selected bytes before publishing the stored session row. Return the storage pin."
  [{:keys [package] :as ref}]
  (when package
    (packages/pin! package)
    (stored-package-pin ref)))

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
            (register-package-adapter! (get descriptor "id")))
          (reset! *boot-view* {:migrations (declared-migrations descriptors)})))))

(def ^:private boot-catalog (delay (load-boot-catalog!)))

(defn activate-boot-catalog! [] @boot-catalog)
