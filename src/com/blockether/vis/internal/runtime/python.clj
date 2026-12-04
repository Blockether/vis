(ns com.blockether.vis.internal.runtime.python
  "The bundled CPython guest adapter. Trusted extension Python stays separate."
  (:require [com.blockether.vis.internal.loop.python-exec :as exec]
          [com.blockether.vis.internal.python.env :as env]
          [com.blockether.vis.internal.python.format :as fmt]
          [com.blockether.vis.internal.python.runtime :as package]
          [com.blockether.vis.internal.runtime.python-surface :as surface]
          [com.blockether.vis.internal.session.runtime :as runtime]))

(def adapter
  (reify runtime/SessionRuntime
    (descriptor [_] surface/descriptor)
    (install! [_ _] (package/ensure-library!))
    (start! [_ {:keys [bindings roots options]}]
      (env/create-python-context bindings roots options nil))
    (probe [_ environment] (env/context-enterable? environment))
    (close! [_ environment] (env/dispose-sandbox! environment))
    (bind-tools! [_ context bindings removals]
      (env/set-python-bindings! context bindings)
      (env/remove-python-bindings! context removals))
    (bind-data! [_ context name value] (env/set-python-binding! context name value))
    (eval-block! [this environment source options]
      (runtime/run-direct-block! this environment source options))
    (cancel! [_ context stop-awaited?] (env/interrupt-guest! context stop-awaited?))
    (check-source [_ environment source]
      (exec/literal-code-block-error (env/python-context environment) source))
    (format-source [_ source] (fmt/beautify-python source))
    (snapshot [_] env/snapshot-format)
    (capture [_ context] (env/capture-snapshot context nil))
    (restore! [_ context sid] (env/restore-session-defs! context sid))
    (core-section [_ interactive?] (surface/core-section interactive?))
    (prompt-section [_ _ extensions] (surface/sandbox-section extensions))
    (provider-tool [_] (surface/provider-tool))
    runtime/DirectBlockExecution
    (run-direct-block! [_ environment source options]
      (if (seq options)
        (exec/execute-code environment source :tool-event-fn (:tool-event-fn options) :timeout-ms (:timeout-ms options))
        (exec/execute-code environment source)))))
