(ns com.blockether.vis.internal.runtime.session-tasks
  "Host task ownership for session runtimes."
  (:require [com.blockether.vis.internal.task :as task]))

(def ^:dynamic *block* "The session and block admitted by the host connection." nil)

(def ^:dynamic *origin* "Provenance of work started in this block." nil)

(defonce ^:private task-owners (atom {}))

(defn own-tasks!
  [context session]
  (swap! task-owners assoc
    context
    {:session (str (or session context)) :admission (atom true) :prior-shells (atom nil)})
  nil)

(defn task-session [context] (get-in @task-owners [context :session] context))

(defn task-admission [context] (get-in @task-owners [context :admission]))

(defn prior-shells
  [context]
  (some-> (get-in @task-owners [context :prior-shells])
          deref))

(defn note-prior-shells!
  "Record the shell Tasks that a failed block must not stop."
  [context]
  (when-let [slot (get-in @task-owners [context :prior-shells])]
    (reset! slot (task/running-shell-ids (task-session context)))))

(defn shell-capability
  "Resolve a model shell task in its session."
  [session id]
  (task/shell-capability session id "tool"))

(defn forget-owner! [context] (swap! task-owners dissoc context) nil)

(defn task-reply
  "Encode the outcome shared by guest waits and the SDK shell door."
  [result]
  (cond-> {"state" (name (:state result))}
    (contains? result :value)
    (assoc "value" (:value result))

    (and (:snapshot result) (not (contains? result :value)))
    (assoc "snapshot" (:snapshot result))

    (:message result)
    (assoc "message" (:message result))

    (:cancelling result)
    (assoc "cancelling" (:cancelling result))

    (:error result)
    (assoc "error" (:error result))

    (:error-data result)
    (assoc "error_data" (:error-data result))))
