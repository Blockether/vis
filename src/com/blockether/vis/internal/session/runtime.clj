(ns com.blockether.vis.internal.session.runtime
  "Session runtime adapters and the boot catalog. An environment pins its adapter."
  (:require [com.blockether.vis.contract.config :as contract-config]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.runtime.maintenance :as maintenance]
            [com.blockether.vis.internal.runtime.packages :as packages]))

(def python-id
  "The runtime ID for state saved before the gateway stored runtime IDs."
  (get-in (config/distribution-config) ["legacy_runtime_settings" "group"]))

(defprotocol SessionRuntime
  (descriptor [adapter] "Public description of the installed runtime.")
  (install! [adapter artifact] "Verify and prepare a first-party artifact before use.")
  (start! [adapter request] "Start a guest using host-owned resources.")
  (probe [adapter environment] "Check whether the session guest is enterable without starting it.")
  (close! [adapter environment] "Release the guest without building it.")
  (bind-tools! [adapter context bindings removals] "Refresh the enabled host capabilities.")
  (bind-data! [adapter context name value] "Bind one host value.")
  (eval-block! [adapter environment source options] "Execute one block and return a block result.")
  (cancel! [adapter context stop-awaited?] "Cancel the active guest block.")
  (check-source [adapter environment source] "Return nil or a source validation error.")
  (format-source [adapter source] "Format source for display without changing stored source.")
  (snapshot [adapter] "Return the checkpoint format or an explicit ephemeral reason.")
  (capture [adapter context] "Capture native helper source, a complete inventory and opaque values.")
  (restore! [adapter context sid] "Restore one committed checkpoint.")
  (core-section [adapter interactive?] "System rules for the runtime.")
  (prompt-section [adapter environment active-extensions] "Runtime capability text for this turn.")
  (provider-tool [adapter] "Provider tool schema, including the block source argument."))

(defprotocol SessionPresentation
  (presentation [adapter] "Optional model-facing presentation from the pinned runtime."))

(defprotocol SessionSourceFormatting
  (format-block-source [adapter environment source]
    "Format a display copy on the active session worker, if supported."))

(defprotocol DirectBlockExecution
  (prepare-direct-environment [adapter environment request]
    "Add a lazy guest for a compatibility adapter that owns its own block lifecycle.")
  (run-direct-block! [adapter environment source options]
    "Run a compatibility adapter that owns its own block lifecycle.")
  (detach-direct-guest! [adapter environment]
    "Stop the compatibility guest while an abandoned turn can still hold its lock.")
  (direct-context [adapter environment build?]
    "Return the guest, starting it only when requested.")
  (unowned-direct-bindings [adapter context symbols]
    "Keep only names that can be removed from a compatibility guest.")
  (direct-retired-error [adapter environment]
    "Return the terminal error of a retired compatibility guest."))

(defprotocol StagedCheckpoint
  (stage-checkpoint! [adapter context sid previous legacy!]
    "Stage state while holding the revision pin, or call the bounded inline fallback."))

(defprotocol WorkerLifecycle
  (retire-worker! [adapter context] "Retire a worker between blocks without cancelling its work."))

(def ^:dynamic *adapters*
  "Process boot catalog. Only the engine supplies adapters; package data cannot register code."
  (atom {}))

(defn register!
  "Add a verified adapter to the boot catalog. An installed binding cannot be replaced."
  [adapter]
  (let [{:keys [id tool-name persistence available]} (descriptor adapter)
        capability (snapshot adapter)]
    (when-not (and (document/valid-json? "runtime" "runtime_id" id)
                   available (string? tool-name) (= tool-name (:name (provider-tool adapter)))
                   (case persistence
                     "persistent" (and (= id (get capability "runtime_id"))
                                       (string? (get capability "format_id"))
                                       (pos-int? (get capability "format_version")))
                     "ephemeral" (some? (:reason capability))
                     false))
      (throw (ex-info "Invalid runtime adapter" {:runtime-id id})))
    (swap! *adapters* (fn [adapters]
                        (when-let [existing (get adapters id)]
                          (when-not (identical? existing adapter)
                            (throw (ex-info "Runtime is already registered" {:runtime-id id}))))
                        (assoc adapters id adapter)))
    adapter))

(defn descriptors
  "Public descriptors for the runtimes this gateway knows about."
  []
  (->> (map descriptor (vals @*adapters*))
       (remove #(packages/operation-unavailable? (packages/descriptor (:id %)) :session))
       (sort-by :id) vec))

(defn require-available!
  "Refuse a runtime ID that cannot start a session."
  [id]
  (contract-config/assert-runtime-id! id)
  (packages/require-operation! (packages/descriptor id) :session)
  (let [runtime (some #(when (= id (:id %)) %) (descriptors))]
    (cond (nil? runtime)
          (throw (ex-info (str "Unknown session runtime: " (wire/json-str id))
                          {:status 400 :type :unknown-runtime :runtime-id id}))
          (not (:available runtime))
          (throw (ex-info (str "Session runtime is not available: " (wire/json-str id))
                          {:status 400 :type :runtime-unavailable :runtime-id id})))))

(defn session-runtime-id
  "The session runtime ID, with the distribution default for rows that lack a pin."
  [environment]
  (or (:runtime-id environment) (get (config/distribution-config) "runtime")))

(defn adapter
  "Return the adapter pinned by the environment, or the default in a bare test environment."
  [environment]
  (or (:runtime/adapter environment) (get @*adapters* (session-runtime-id environment))))

(defn direct-block? [environment]
  (satisfies? DirectBlockExecution (adapter environment)))

(defn display-source
  "Format a display copy without starting a session worker."
  [environment source]
  (let [guest (adapter environment)]
    (cond (satisfies? SessionSourceFormatting guest) (format-block-source guest environment source)
          (satisfies? DirectBlockExecution guest) (format-source guest source))))

(defn detach-guest!
  "Stop the guest of an abandoned turn without disposing its environment."
  [environment]
  (let [guest (adapter environment)]
    (if (satisfies? DirectBlockExecution guest)
      (detach-direct-guest! guest environment)
      (close! guest environment))))

(defn python-session? [environment]
  (if-let [id (:runtime-id environment)] (= python-id id) true))

(defn session-presentation
  "Return presentation data without starting the guest."
  [environment]
  (let [guest (adapter environment)]
    (when (satisfies? SessionPresentation guest)
      (presentation guest))))

(defn legacy-session-presentation?
  "True when the session uses the legacy prompt and host binding dialect."
  [environment]
  (boolean (maintenance/invoke-if-installed! :legacy-runtime? (session-runtime-id environment))))

(defn session-guide
  "Return a runtime guide or the fallback for its prompt dialect."
  [environment guide legacy generic]
  (or (get-in (session-presentation environment) ["guides" guide])
      (if (legacy-session-presentation? environment) legacy generic)))

(defn session-context-intro
  "Return the introduction for a JSON snapshot, or nil for the legacy binding format."
  [environment]
  (or (get (session-presentation environment) "context_intro")
      (when-not (legacy-session-presentation? environment) "Read-only session snapshot:")))

(defn session-fold-template
  "Return the fold example, or nil for the legacy binding format."
  [environment]
  (or (get (session-presentation environment) "fold_call")
      (when-not (legacy-session-presentation? environment) "fold_session call with scope {scope}")))

(defn session-descriptor
  [environment]
  (some-> (adapter environment)
          descriptor))

(defn session-provider-tool
  [environment]
  (some-> (adapter environment)
          provider-tool))

(defn session-core-section
  [environment interactive?]
  (when-let [runtime (adapter environment)]
    (core-section runtime interactive?)))

(defn session-prompt-section
  [environment extensions]
  (when-let [runtime (adapter environment)]
    (prompt-section runtime environment extensions)))

(defn session-retired-error [environment]
  (let [guest (adapter environment)]
    (when (satisfies? DirectBlockExecution guest)
      (direct-retired-error guest environment))))

(defn context-if-built [environment]
  (if-let [guest (:runtime/guest environment)]
    @guest
    (let [runtime (adapter environment)]
      (when (satisfies? DirectBlockExecution runtime)
        (direct-context runtime environment false)))))

(defn context [environment]
  (if-let [guest (:runtime/guest environment)]
    (locking guest
      (when @(:runtime/retired? environment)
        (throw (ex-info "Session runtime is not enterable" {:runtime-id (:runtime-id environment)})))
      (or @guest (reset! guest ((:runtime/guest-factory environment)))))
    (let [runtime (adapter environment)]
      (when (satisfies? DirectBlockExecution runtime)
        (direct-context runtime environment true)))))

(defn- drop-worker!
  [environment expected stop!]
  (when-let [guest (:runtime/guest environment)]
    (locking guest
      (when-let [context @guest]
        (when (or (nil? expected) (identical? expected context))
          (reset! guest nil)
          (stop! context))))))

(defn replace-worker!
  "Discard a built guest. If `expected` is set, do not discard a newer guest."
  ([adapter environment] (replace-worker! adapter environment nil))
  ([adapter environment expected]
   (drop-worker! environment expected #(cancel! adapter % false))))

(defn roll-worker!
  "Retire the expected worker after a block. The next block restores its checkpoint."
  [adapter environment expected]
  (drop-worker! environment expected
    #(if (satisfies? WorkerLifecycle adapter)
       (retire-worker! adapter %)
       (cancel! adapter % false))))

(defn enterable? [environment]
  (and (not (some-> (:runtime/retired? environment) deref))
       (probe (adapter environment) environment)))
