(ns com.blockether.vis.internal.runtime.session-shell
  "Session shell services. Only the host resolves a process capability."
  (:require [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.config.runtime-settings :as settings]
            [com.blockether.vis.internal.extension.callbacks :as callbacks]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.foundation.shell :as shell]
            [com.blockether.vis.internal.runtime.guest-display :as display]
            [com.blockether.vis.internal.runtime.guest-wait :as wait]
            [com.blockether.vis.internal.runtime.session-tasks :as tasks]))

(defn- fail! [message] (throw (ex-info message {:file/error-type "ValueError"})))

(defn- capability!
  [{:strs [id token]}]
  (let [cap (when (string? id) (tasks/shell-capability (:session tasks/*block*) id))]
    (when-not (and cap (string? token) (= token (:token cap)))
      (fail! "The bash handle does not belong to this session or has expired."))
    cap))

(defn- display-snapshot
  [snapshot]
  (let [snapshot (wire/->wire snapshot)]
    {"snapshot" snapshot "display" (display/shell-text snapshot)}))

(defn- start!
  [start {:strs [options]}]
  (when-not (and (map? options) (not (contains? options "wait")))
    (fail! "Supply shell options. Use the wait service to wait for exit."))
  (let [result (apply start (callbacks/call-args [] options))]
    (if-let [row (get result "__vis_shell_task__")]
      (merge (select-keys row ["id" "name" "token"]) (display-snapshot (get row "snapshot")))
      result)))

(defn- operate!
  [call {:strs [handle operation options]}]
  (let [cap (capability! handle)]
    (case operation
      "logs"
      (call "logs" {"__vis_shell_task__" handle} options)

      "snapshot"
      (display-snapshot (shell/sdk-task-op cap operation {}))

      "cancel"
      (shell/sdk-task-op cap operation {})

      "send"
      (do (shell/sdk-task-op cap operation (select-keys options ["text" "is_enter"])) nil)

      (fail! "Unknown bash handle operation."))))

(defn- await!
  [{:strs [handles timeout]}]
  (when-not (and (vector? handles) (<= 1 (count handles) 64))
    (fail! "Give one to 64 bash handles."))
  (doseq [handle handles]
    (capability! handle))
  (settings/park-blocking-wall #(update (wait/wait-seconds tasks/*block*
                                                           (mapv (fn [handle]
                                                                   {"__vis_shell_task__" handle})
                                                                 handles)
                                                           timeout)
                                        "finished"
                                        (fn [finished]
                                          (mapv (comp display-snapshot
                                                      (fn [row]
                                                        (get row "snapshot")))
                                                finished)))))

(defn bindings
  "Bind shell start, handle operations and waits when the model shell is enabled."
  [service env! call]
  (when (shell/shell-enabled? (env!))
    (when-let [start (get (extension/builtin-sandbox-bindings env!) 'bash)]
      [(service "bash"
                "Start a confined shell process or attach to a live alias."
                ["options"]
                []
                (partial start! start))
       (service "shell_operation"
                "Operate on the shell process named by a handle."
                ["handle" "operation" "options"]
                []
                (partial operate! call))
       (assoc (service "shell_wait"
                       "Wait for the first shell to exit. Do not stop pending shells."
                       ["handles" "timeout"]
                       []
                       await!)
         :parallel? true)])))
