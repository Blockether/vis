(ns com.blockether.vis.test-direct-runtime
  "A direct guest used to test compatibility with the earlier session path."
  (:require [com.blockether.vis.internal.context.prompt :as prompt]
            [com.blockether.vis.internal.foundation.workspace-ctx :as workspace-ctx]
            [com.blockether.vis.internal.loop.environment :as loop-env]
            [com.blockether.vis.test-direct-checkpoint :as checkpoint]
            [com.blockether.vis.test-direct-execution :as exec]
            [com.blockether.vis.internal.python.env :as env]
            [com.blockether.vis.internal.python.extensions :as extensions]
            [com.blockether.vis.compat.legacy-display :as fmt]
            [com.blockether.vis.internal.python.runtime :as package]
            [com.blockether.vis.direct-surface :as surface]
            [com.blockether.vis.internal.sandbox.jail :as jail]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.workspace.core :as workspace]))

(defn- prepare-environment
  [adapter {:keys [session-id security-policy workspace-atom] :as environment}
   {:keys [environment-fn bindings-fn roots-fn]}]
  (let [jail-config
        (:process-jail security-policy)

        opts
        (merge (select-keys (:network security-policy)
                            [:allowed-domains :denied-domains :exclude-domains :allow-private
                             :rules])
               {:worker? true
                :enabled? true
                :jail-enabled? (not (:disabled? jail-config))
                :worker-policy-fn (:jail-policy-fn environment)
                :filesystem-policy-fn #(jail/runtime-policy
                                         (assoc (jail/live-jail session-id jail-config)
                                           :session/scratch (:session/scratch environment)
                                           :roots-fn roots-fn))
                :write-limited? (boolean (:write-limited? jail-config))
                :write-rules (:write-rules jail-config)})

        make-guest
        (fn []
          (delay
            (binding [workspace/*workspace-root* (or (:root @workspace-atom)
                                                     workspace/*workspace-root*)]
              (let [built (runtime/start! adapter
                                          {:bindings (bindings-fn)
                                           :roots roots-fn
                                           :options (assoc opts :session-id session-id)})
                    context (:python-context built)]

                (try (when-let [env (environment-fn)]
                       (extensions/prewarm-session-contexts! context env @(:active-extensions env)))
                     (env/bind-ctx! context
                                    {"workspace" (workspace-ctx/render-block
                                                   {:workspace {:root (workspace/cwd)}
                                                    :project-paths (:project-paths security-policy)
                                                    :policy security-policy})})
                     (runtime/restore! adapter context session-id)
                     (when-let [base (environment-fn)]
                       (let [env (or (:env @(:extension-sync base)) base)]
                         (loop-env/sync-extension-symbols-into! context
                                                                env
                                                                (prompt/active-extensions env))))
                     built
                     (catch Throwable t
                       (try (env/dispose-python-context! context) (catch Throwable _ nil))
                       (throw t)))))))]

    (assoc environment
      :python-sandbox (atom (make-guest))
      :python-sandbox-factory make-guest
      :python-context-retired-atom (atom false)
      :sandbox-caps {:network opts})))

(def adapter
  (reify
    runtime/SessionRuntime
      (descriptor [_] surface/descriptor)
      (install! [_ _] (package/ensure-library!))
      (start! [_ {:keys [bindings roots options]}]
        (env/create-python-context bindings roots options nil))
      (probe [_ environment] (env/context-enterable? environment))
      (close! [_ environment]
         (checkpoint/forget-session-defs! (:session-id environment))
         (env/dispose-sandbox! environment))
      (bind-tools! [_ context bindings removals]
        (env/set-python-bindings! context bindings)
        (env/remove-python-bindings! context removals))
      (bind-data! [_ context name value] (env/set-python-binding! context name value))
      (eval-block! [this environment source options]
        (runtime/run-direct-block! this environment source options))
      (cancel! [_ context stop-awaited?] (env/interrupt-guest! context stop-awaited?))
      (check-source [this environment source]
        (exec/literal-code-block-error (runtime/direct-context this environment true) source))
      (format-source [_ source] (fmt/format-source source))
      (snapshot [_] env/snapshot-format)
      (capture [_ context] (checkpoint/capture-snapshot context nil))
      (restore! [_ context sid] (checkpoint/restore-session-defs! context sid))
      (core-section [_ interactive?] (surface/core-section interactive?))
      (prompt-section [_ _ extensions] (surface/sandbox-section extensions))
      (provider-tool [_] (surface/provider-tool))
    runtime/DirectBlockExecution
      (direct-context [_ environment build?]
        ((if build? env/python-context env/python-context-if-built) environment))
      (unowned-direct-bindings [_ context symbols] (env/unowned-bindings context symbols))
      (direct-retired-error [_ environment] (env/retired-context-error environment))
      (detach-direct-guest! [this environment]
        (exec/retire-python-context-once! (runtime/direct-context this environment false)
                                         environment :environment-detached nil))
      (prepare-direct-environment [this environment request]
        (prepare-environment this environment request))
      (run-direct-block! [_ environment source options]
        (if (seq options)
          (exec/execute-code environment
                             source
                             :tool-event-fn (:tool-event-fn options)
                             :timeout-ms (:timeout-ms options))
          (exec/execute-code environment source)))))
