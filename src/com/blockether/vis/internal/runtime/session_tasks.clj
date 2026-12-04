(ns com.blockether.vis.internal.runtime.session-tasks
  "Host task ownership for session runtimes."
  (:require [com.blockether.vis.internal.config.runtime-settings :as settings]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.task :as task]))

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

(defn check-cancel!
  "Stop a pending observation when its block or worker closes."
  [{:keys [cancel-token closed?]}]
  (when (or (cancellation/cancelled? cancel-token)
            (some-> closed?
                    deref))
    (throw (ex-info "The block was cancelled." {:file/error-type "RuntimeError"}))))

(defn await-task!
  "Wait for an admitted Task in the foreground, preserving detach and result data."
  [{:keys [session call] :as ctx} id millis]
  (let [started
        (System/nanoTime)

        opts
        {:block call :token [call (Object.)] :park settings/*blocking-wall-park*}]

    (try (loop []

           (check-cancel! ctx)
           (let [elapsed
                 (quot (- (System/nanoTime) started) 1000000)

                 left
                 (if (some? millis) (max 0 (- (long millis) elapsed)) 250)

                 result
                 (task/await! session id (assoc opts :timeout-ms (min 250 left)))]

             (if (and (= :running (:state result)) (pos? left))
               (recur)
               (or result {:state :missing}))))
         (finally (task/await! session id (assoc opts :leave? true))))))

(defn start-readiness-task!
  "Expose a host readiness observation as a sandbox Task. Cancellation ends only the observation."
  [sid origin {:keys [on-ready! cancel! end-result validation-events]}]
  (try (let [{:keys [row complete!]}
             (task/start-manual! sid
                                 {:name (if validation-events "View validation" "view.changed()")
                                  :origin origin
                                  :guest-data (if validation-events
                                                {:readiness :validation}
                                                {:readiness :view :cancel-on-await false})
                                  :listed? (not validation-events)
                                  :detachable? false
                                  :external-settlement? true}
                                 (fn [_]
                                   (cancel!)))]
         (on-ready! (fn [ready]
                      (complete! #(if (= "cancelled" ready)
                                    {:state :cancelled}
                                    {:state :done
                                     :value
                                     (if validation-events
                                       (when (= "validation" ready) (validation-events))
                                       (cond-> {:readiness ready}
                                         (and (= "closed" ready) end-result (realized? end-result))
                                         (assoc :result @end-result)))}))))
         (task/guest-task sid (:id row)))
       (catch Throwable e (cancel!) (throw e))))

(defn observe-first!
  "Wait for the first admitted Task to settle without registering a foreground wait."
  [{:keys [session poll-ms] :or {poll-ms 250} :as ctx} ids millis]
  (let [started (System/nanoTime)]
    (loop []

      (check-cancel! ctx)
      (let [left (if (some? millis)
                   (max 0 (- (long millis) (quot (- (System/nanoTime) started) 1000000)))
                   poll-ms)
            result (task/await-first! session ids (min poll-ms left) settings/*blocking-wall-park*)]

        (if (and (empty? (:done result)) (seq (:pending result)) (pos? left)) (recur) result)))))
