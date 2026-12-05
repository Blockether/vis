(ns com.blockether.vis.internal.runtime.session-tasks
  "Host task ownership for session runtimes."
  (:require [com.blockether.vis.internal.config.runtime-settings :as settings]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.task :as task]
            [taoensso.telemere :as tel]))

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

(defn- council-task
  [session id]
  (when (string? id)
    (let [row (task/guest-task session id)]
      (when (or (= :subagent (:kind row)) (= :council (:readiness row))) row))))

(defn- owned-council-task
  [handle]
  (when (map? handle)
    (let [{:strs [id token]} handle]
      (when (string? token)
        (let [row (council-task (:session *block*) id)]
          (when (= token (:restore-key row)) row))))))

(defn child-specs
  "Resolve owned attempt references before starting Council children."
  [specs]
  (letfn [(child [ref]
            (if (and (map? ref) (contains? ref "__vis_handle__"))
              (or (:child-session-id (owned-council-task (get ref "__vis_handle__")))
                  (throw (ex-info "The subagent task does not belong to this session."
                                  {:file/error-type "LookupError"})))
              ref))
          (spec [row]
            (cond-> row
              (and (map? row) (contains? row "child"))
              (update "child" child)

              (and (map? row) (vector? (get row "after")))
              (update "after" #(mapv child %))))]
    (cond (vector? specs) (mapv spec specs)
          (map? specs) (spec specs)
          :else specs)))

(defn- poll-council-task
  [session block id {:strs [token leave observation read]}]
  (if-let [result (when id
                    (task/await! session
                                 id
                                 {:block block
                                  :token (when (integer? token) [block token])
                                  :timeout-ms 0
                                  :leave? (true? leave)
                                  :observation? (true? observation)
                                  :hold settings/*blocking-wall-hold*}))]
    (do (task/observed! session id)
        (if (true? read) (task-reply result) {"state" (name (:state result))}))
    {"state" "missing"}))

(defn- operate-council-task
  [operation {:strs [handle argument]}]
  (let [{:keys [session call]}
        *block*

        row
        (owned-council-task handle)

        id
        (:id row)]

    (case operation
      "restore"
      row

      "await"
      (poll-council-task session call id argument)

      "cancel"
      (boolean (and id (task/cancel! session id :agent :cancel argument)))

      "record"
      (when (= :subagent (:kind row)) (:record (task/status session id)))

      "ack"
      (when id (task/acknowledge! session id))

      "cancelling"
      (if id (task/cancelling session id) 0)

      "uncancel"
      (when id (task/uncancel! session id))

      "rename"
      (when id (task/rename! session id (str argument))))))

(defn- wait-phrase
  "The ticker phrase for a wait on Council tasks: subagents first, else the Council watch."
  [rows]
  (let [n (count (filter #(= :subagent (:kind %)) rows))]
    (cond (= 1 n) "waiting for a subagent"
          (pos? n) (str "waiting for " n " subagents")
          :else "waiting for Council messages")))

(defn- note-wait!
  "Tell the ticker that the block waits in the foreground for Council tasks, or that the wait
   ended. A poll that leaves a wait or only observes a task changes nothing."
  [requests replies]
  (when-let [show! (:on-task-wait *block*)]
    (let [waits (keep (fn [[{:strs [handle argument]} reply]]
                        (let [{:strs [token leave observation]} (when (map? argument) argument)]
                          (when (and (integer? token) (not (true? leave)) (not (true? observation)))
                            [(owned-council-task handle) (get reply "state")])))
                      (map vector requests replies))]
      (when (seq waits)
        (try (show! (when (every? #(= "running" (second %)) waits)
                      (wait-phrase (keep first waits))))
             (catch Exception e
               (tel/log! {:level :warn :id ::wait-ticker-failed :error e}
                         "Could not show the Council wait on the ticker.")))))))

(def ^:private council-operations
  #{"restore" "await" "cancel" "record" "ack" "cancelling" "uncancel" "rename"})

(defn operate-council!
  "Run Council Task operations for the session bound to the connection."
  [{:strs [operation requests]}]
  (check-cancel! *block*)
  (when-not (and *block* (vector? requests) (<= (count requests) 256) (every? map? requests))
    (throw (ex-info "Supply at most 256 Task requests from an admitted block."
                    {:file/error-type "ValueError"})))
  (cond (and (= "list" operation) (empty? requests))
        (let [session (:session *block*)]
          (into [] (keep #(council-task session (:id %))) (task/tasks session)))
        (= "await" operation) (let [replies (mapv #(operate-council-task operation %) requests)]
                                (note-wait! requests replies)
                                replies)
        (council-operations operation) (mapv #(operate-council-task operation %) requests)
        :else (throw (ex-info "Unknown Council Task operation." {:file/error-type "ValueError"}))))
