(ns com.blockether.vis.internal.extension.contributions
  "Build host contributions for the callbacks exported by a runtime package."
  (:require [com.blockether.vis.contract.extension-ids :as declaration]
            [com.blockether.vis.internal.extension.callbacks :as callbacks]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.extension.provider-callbacks :as provider-callbacks]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [taoensso.telemere :as tel]))

(defn- public-environment
  [env]
  (let [session-root
        (workspace/workspace-root env)

        root
        (or session-root (workspace/cwd-root))]

    (callbacks/slim-environment env root root (when (:session-id env) session-root))))

(defn- log-failure!
  [ext-name id t]
  (tel/log! {:level :warn
             :id ::callback-failed
             :data {:extension ext-name :callback id :error (extension/callback-error t)}}))

(defn- environment-adapter
  [ext-name id invoke coerce fallback]
  (fn [env]
    (try (coerce (invoke env id (public-environment env)))
         (catch Throwable t (log-failure! ext-name id t) fallback))))

(defn- slash-adapter
  [ext-name id invoke]
  (fn [sctx]
    (let [env (callbacks/slash-environment sctx)]
      (callbacks/slash-result
        ext-name
        (invoke env id (callbacks/slash-payload sctx (public-environment env)))))))

(defn- keybinding-spec
  [name invoke row]
  (cond-> (callbacks/command-keybinding row)
    (contains? row "handler")
    (assoc :run true
           :run-fn (fn [{:keys [key group channel]}]
                     (let [env extension/*current-environment*
                           payload (assoc (public-environment env)
                                     "key" (str key) "group" (some-> group str) "channel" (some-> channel clojure.core/name))
                           result (invoke env (declaration/callback-id "keybindings" (get row "key")) payload)
                           {:slash/keys [status title body]} (if (nil? result) {:slash/status :ok}
                                                               (callbacks/slash-result name result))]
                       (cond-> {"status" (clojure.core/name status)}
                         title (assoc "title" title)
                         body (assoc "body" body)))))))

(defn- lifecycle-hook
  [phase id doc invoke]
  {:phase (keyword phase)
   :id (keyword id)
   :doc doc
   :fn (fn [{:keys [environment provider] :as ctx}]
         (let [payload
               (case phase
                 "turn.answer/validate"
                 (into {"phase" phase "environment" (public-environment environment)}
                       (keep (fn [[field key]]
                               (when (contains? ctx key)
                                 [field (callbacks/stringify-deep (get ctx key))])))
                       [["answer" :answer] ["iteration" :iteration] ["blocks" :blocks]
                        ["user_request" :user-request] ["previous_blocks" :previous-blocks]
                        ["code_entries" :code-entries]])

                 "session_provider_kickoff"
                 {"phase" phase
                  "environment" (public-environment environment)
                  "provider" {"id" (some-> (:id provider)
                                           str)}})

               reply
               (invoke environment payload)]

           ;; Keep the header names as strings. Do not keywordize user data.
           (if (map? reply)
             (case phase
               "turn.answer/validate"
               (select-keys
                 (update-keys reply #(get {"reject" :reject "message" :message "hint" :hint} % %))
                 [:reject :message :hint])

               "session_provider_kickoff"
               (update-keys reply #(if (= "llm_headers" %) :llm-headers %)))
             reply)))})

(defn- observe
  [ext-name id invoke enqueue! env op args result after? async?]
  (let [env
        (or (not-empty env) extension/*current-environment*)

        coordinates
        (callbacks/op-hook-coordinates env extension/*op-hook-context*)

        run
        (bound-fn []
                  (try (let [event (if after?
                                     (callbacks/op-hook-payload op args (:result result))
                                     (callbacks/op-hook-payload op args))]
                         (invoke env (merge event coordinates)))
                       (catch Throwable t (log-failure! ext-name id t))))]

    (if async? (enqueue! run) (run))))

(defn- operation-hooks
  [ext-name id {:strs [ops phase is_async]} invoke enqueue!]
  (let [after?
        (= "after" phase)

        observe!
        (partial observe ext-name id invoke enqueue!)

        on-error
        (fn [_ t]
          (log-failure! ext-name id t))]

    (mapv (fn [op]
            (if-let [gate (extension/gate-op op)]
              {:op gate :phase :gate :fn (callbacks/gate-adapter ext-name invoke on-error)}
              (merge
                {:op (keyword op)}
                (cond after? {:phase :after
                              :fn (fn [env op args result]
                                    (observe! env op args result true is_async)
                                    result)}
                      is_async {:phase :before
                                :fn (fn [env op args]
                                      (observe! env op args nil false true)
                                      args)}
                      :else
                      {:phase :around
                       :fn
                       (callbacks/guard-adapter ext-name "runtime" invoke on-error)}))))
          ops)))

(def ^:dynamic *provider-printer*
  "The provider CLI printer available only during an auth callback."
  nil)

(defn setting-callbacks
  "Build storage and change hooks for a setting that names local handlers."
  [invoke {:strs [id read on_change]}]
  (let [call #(invoke extension/*current-environment*
                      (declaration/callback-id (declaration/callback-id "settings" id) %1)
                      %2)]
    (cond-> {}
      read
      (assoc :persist?
        false :read-fn
        #(call "read" {"root" (str %)}) :write-fn
        #(call "write" {"root" (str %1) "value" %2}))

      on_change
      (assoc :on-change-fn
        (fn [change]
          (call "on_change" change)
          nil)))))

(defn app-metadata
  "Return app shortcuts from a descriptor; discovering them does not load a worker."
  [{:strs [apps]}]
  (into {}
        (map (fn [{:strs [placement key title icon surfaces roles]}]
               [(if (= "global" placement) :ext/global-app :ext/session-app)
                (cond-> {:key key :title title :hook (declaration/callback-id "apps" key)}
                  icon
                  (assoc :icon icon)

                  surfaces
                  (assoc :surfaces (update-keys surfaces keyword))

                  roles
                  (assoc :roles roles))]))
        apps))

(defn automation-metadata
  "Build the scheduler rows without starting the worker."
  [contract run]
  (mapv (fn [{:strs [key] :as row}]
          (callbacks/automation-spec row #(run key %1 %2)))
        (get contract "automations")))

(defn- provider
  [name invoke {:strs [id callbacks] :as row}]
  (provider-callbacks/provider-entry
    name
    row
    (fn [slot]
      (when (contains? callbacks slot)
        (fn [args]
          (let [auth? (= "auth_fn" slot)]
            (binding [*provider-printer* (when auth? (first args))]
              (invoke extension/*current-environment*
                      (declaration/callback-id (declaration/callback-id "providers" id) slot)
                      {"args" (if auth? [] args)}))))))
    {:runtime "runtime"}))

(defn provider-contributions
  "Build descriptors with the common provider coercions, without starting a worker."
  [{:strs [name providers]} invoke]
  (mapv #(provider name invoke %) providers))

(defn- declared-contributions
  [{:strs [name apps] :as contract} network-ids invoke]
  (merge (app-metadata contract)
         {:ext/automations (automation-metadata contract
                                                (fn [key env payload]
                                                  (invoke
                                                    env
                                                    (declaration/callback-id "automations" key)
                                                    (merge (public-environment env) payload))))
          :ext/providers (provider-contributions contract invoke)
          :ext/network-filters (mapv (fn [id]
                                       (callbacks/network-filter
                                         name
                                         #(invoke extension/*current-environment*
                                                  id
                                                  %)))
                                     network-ids)}
         (when (seq apps)
           (let [ids (into #{} (map #(declaration/callback-id "apps" (get % "key"))) apps)]
             {:ext/app-hook-fn (fn [env {:keys [hook key view-id]}]
                                 (when-not (contains? ids hook)
                                   (throw (ex-info "Unknown extension app hook." {})))
                                 (invoke env
                                         hook
                                         (assoc (public-environment env)
                                           "key" key
                                           "view_id" (str view-id)))
                                 nil)}))))

(defn contributions
  "Build the engine descriptor from validated data and a worker invocation function."
  [{:strs [name hooks slash_commands keybindings activation context prompt] :as contract}
   network-ids invoke enqueue!]
  (cond-> (merge
            (declared-contributions contract network-ids invoke)
            {:ext/slash-commands (mapv (fn [row]
                                         (callbacks/slash-spec
                                           row
                                           (slash-adapter name
                                                          (declaration/callback-id "slash_commands"
                                                                                   (get row "name"))
                                                          invoke)))
                                       slash_commands)
             :ext/keybindings (mapv (partial keybinding-spec name invoke) keybindings)
             :ext/op-hooks (into []
                                 (mapcat (fn [{:strs [id] :as row}]
                                           (let [rpc (declaration/callback-id "hooks" id)]
                                             (operation-hooks name
                                                              id
                                                              row
                                                              (fn [env payload]
                                                                (invoke env rpc payload))
                                                              enqueue!))))
                                 (filter #(contains? % "ops") hooks))
             :ext/hooks
             (into []
                   (keep (fn [{:strs [id phase doc] :as row}]
                           (when-not (contains? row "ops")
                             (lifecycle-hook
                               phase
                               id
                               doc
                               (fn [env payload]
                                 (invoke env (declaration/callback-id "hooks" id) payload))))))
                   hooks)})
    activation
    (assoc :ext/activation-fn (environment-adapter name "activation" invoke boolean false))

    context
    (assoc :ext/ctx-fn (environment-adapter name "context" invoke #(if (map? %) % {}) {}))

    (string? prompt)
    (assoc (extension/prompt-key (get contract "prompt_audience")) prompt)

    (and prompt (not (string? prompt)))
    (assoc (extension/prompt-key (when (map? prompt) (get prompt "audience")))
      (environment-adapter name "prompt" invoke #(when (string? %) %) nil))))
