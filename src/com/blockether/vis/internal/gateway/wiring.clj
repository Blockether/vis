(ns com.blockether.vis.internal.gateway.wiring
  "The composition root: fills every lower-layer slot that calls a higher layer.

   A lower layer that needs a higher layer's function exposes a slot
   (`install-*!`, `set-*-fn!`, `set-*-hook!`) instead of requiring upward or
   resolving at runtime. Only this namespace fills those slots, once per process:
   the binary entry, the gateway server and the stdio engine call `install!`
   before they serve. Tests that exercise a wired path call it too.

   Slots receive Vars, so reloading a namespace during development keeps the
   wiring live."
  (:require [com.blockether.vis.internal.config.scoped :as scoped]
            [com.blockether.vis.internal.council.core :as council]
            [com.blockether.vis.internal.extension.package-catalog :as package-catalog]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.foundation.housekeeping :as housekeeping]
            [com.blockether.vis.internal.foundation.introspection :as introspection]
            [com.blockether.vis.internal.foundation.mcp.sampling :as sampling]
            [com.blockether.vis.internal.automation.core :as automation]
            [com.blockether.vis.internal.automation.runner :as automation-runner]
            [com.blockether.vis.internal.gateway.journal :as journal]
            [com.blockether.vis.internal.gateway.push :as push]
            [com.blockether.vis.internal.gateway.state :as state]
            [com.blockether.vis.internal.gateway.view :as gateway-view]
            [com.blockether.vis.internal.loop :as lp]
            [com.blockether.vis.internal.loop.environment :as loop-env]
            [com.blockether.vis.internal.runtime.block-execution :as block-execution]
            [com.blockether.vis.internal.loop.router :as router]
            [com.blockether.vis.internal.persistance.core :as persistance]
            [com.blockether.vis.internal.provider.service :as providers]
            [com.blockether.vis.internal.python.env :as python-env]
            [com.blockether.vis.internal.python.extensions :as python-extensions]
            [com.blockether.vis.internal.python.host :as python-host]
            [com.blockether.vis.internal.python.test-runner :as test-runner]
            [com.blockether.vis.internal.runtime.guest :as guest]
            [com.blockether.vis.internal.session.agents :as agents]
            [com.blockether.vis.internal.task :as task]
            [com.blockether.vis.internal.session.model :as smodel]
            [com.blockether.vis.internal.util :as util]
            [com.blockether.vis.internal.view.core :as view]
            [taoensso.telemere :as tel]))

(defn- sync-extension-automations!
  "Store the automations that an extension load declares, and delete those of removed
   extensions."
  [{:keys [project-root extensions removed complete?]}]
  (try (let [babashka
             (package-catalog/sync-host-catalog! project-root)

             python-names
             (into #{} (map :ext/name) extensions)

             babashka
             (remove #(python-names (:ext/name %)) babashka)

             babashka-names
             (into #{} (map :ext/name) babashka)]

         (automation/sync-extensions! (lp/db-info)
                                      project-root
                                      (concat extensions babashka)
                                      (util/now-ms)
                                      {:removed (remove babashka-names removed)
                                       :complete? complete?}))
       (catch Throwable t
         (tel/log! {:level :warn
                    :id ::extension-automations-sync-failed
                    :data {:root project-root :error (ex-message t)}}))))

(defn sync-host-extensions!
  "Publish installed Babashka contributions in `root` with the current Python catalog."
  [root]
  (sync-extension-automations! {:project-root root
                                :complete? (empty? (python-extensions/load-failures root))
                                :extensions (filter #(= (if root "project" "global")
                                                        (:ext/source-scope %))
                                                    (extension/registered-extensions root))}))

(defn- may-ask?
  "The ask gate: nobody answers in the session of an extension automation run, so that
   session never asks, and neither does a subagent whose form would show there."
  [sid]
  (not-any? automation-runner/refuse-ask! (distinct [(str sid) (gateway-view/input-home sid)])))

(defn- reserve-task!
  [sid minimum row-for]
  (when-let [db (lp/db-info)]
    (when-let [number (persistance/db-task-reserve! db sid (journal/process-stamp) minimum row-for)]
      {:number number
       :stage-end! #(persistance/db-task-stage-end! db sid %)
       :published! #(persistance/db-task-published! db sid %1 %2)})))

(defonce ^:private installed
  (delay
    ;; Council reads presence from the gateway registry and wakes idle targets
    ;; through the gateway's turn submission.
    (council/install-runtime! #'state/council-runtime)
    (council/install-waker! #'state/council-wake-eligible? #'state/dispatch-council-wake!)
    (agents/install-runtime! state/agent-runtime)
    ;; Automations start turns through the gateway and alert through Push. Their
    ;; own alert replaces the ordinary turn alert.
    (automation-runner/install-runtime!
      {:submit! #'state/submit-turn-sync!
       :create-session! #'state/create-session!
       :delete-session! #'state/close-session!
       :session? (fn [sid]
                   (some? (lp/by-id sid)))
       :find-session (fn [external-id]
                       (persistance/db-find-session-by-external (lp/db-info) :api external-id))
       :run-extension! #'state/submit-turn-sync!
       :extension-runtime #'package-catalog/automation-runtime
       :notify! #'push/notify-automation-run!})
    ;; A successful extension load stores the automations that the extension declares.
    (python-extensions/add-change-listener! ::extension-automations #'sync-extension-automations!)
    (push/set-quiet-filter! #'automation-runner/quiet-turn?)
    ;; A live View a human stops after its block returned has no collector left;
    ;; the gateway owns the database, so it files the late artifact.
    (view/set-late-artifact-filer! #'state/append-iteration-attachment!)
    ;; Nobody answers in the session of an extension automation run.
    (view/set-ask-gate! #'may-ask?)
    ;; Provider and default-model changes rebuild the shared router and reseed
    ;; every cached session environment, not only `/reload`.
    (providers/set-router-rebuild-hook! #'loop-env/reload-router!)
    ;; Session settings take the thinking default of the provider that the session's
    ;; model choice names, also before the debounced write saves that choice.
    (scoped/set-session-model-fn! #'smodel/model-of)
    (python-env/install-extension-hooks! {:net-probe-report #'python-extensions/net-probe-report
                                          :close-session-contexts!
                                          #'python-extensions/close-session-contexts!})
    (python-host/install-page-handlers! #'guest/python-page-result #'guest/python-page-call)
    (python-extensions/install-test-slash! #'test-runner/test-slash)
    ;; Events tailed from sibling processes reach this registry, and the tailer
    ;; drains only the journals of sessions this process tracks.
    (journal/set-deliver-fn! #'state/ingest-mirrored-event!)
    ;; The hang diagnosis of `read_session` skips a turn whose block still runs.
    (introspection/install-block-clock! #'journal/block-started-ms)
    ;; A session row names the model that the session uses now. Without a model pick, that
    ;; is the default pair of the session's project.
    (introspection/install-default-route! #'state/session-default-model)
    ;; A sampling request of an MCP server gets its answer from the router of the loop.
    (sampling/install-model! #'router/llm-text!)
    (journal/set-relevant-sid-fn! #'state/session-known?)
    (block-execution/set-history-owner-fn! #'journal/process-stamp)
    ;; Housekeeping keeps the files of a session whose turn runs in any process.
    (housekeeping/set-live-turn-id-fn! #'journal/live-turn-id)
    (journal/set-relevant-sids-fn! #'state/tracked-session-ids)
    ;; Task events go to the session journal in every process that owns the database,
    ;; also a persisted CLI run without the HTTP server.
    (task/set-publisher! #'state/publish-task!)
    (task/set-durable-reserver! #'reserve-task!)
    ;; A native image starts the tailer on its first publish instead; see `journal/publish!`.
    (when-not (System/getProperty "org.graalvm.nativeimage.imagecode") (journal/start!))
    true))

(defn install! "Fill every slot once. Idempotent; returns nil." [] @installed nil)
