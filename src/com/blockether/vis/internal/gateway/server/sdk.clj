(ns com.blockether.vis.internal.gateway.server.sdk
  "The named SDK caller and its gateway routes."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.gateway :as gateway-contract]
            [com.blockether.vis.contract.view :as view-spec]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.bus :as bus]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.foundation.shell :as shell]
            [com.blockether.vis.internal.gateway.server.http :as http]
            [com.blockether.vis.internal.gateway.server.instance :as instance]
            [com.blockether.vis.internal.gateway.state :as state]
            [com.blockether.vis.internal.loop :as lp]
            [com.blockether.vis.internal.persistance.core :as db]
            [com.blockether.vis.internal.extension.services :as services]
            [com.blockether.vis.internal.task :as task]
            [com.blockether.vis.internal.view.core :as view]
            [com.blockether.vis.internal.workspace.core :as workspace])
  (:import [charred JSONReader$ObjReader]
           [java.io IOException]
           [java.nio.file Path]
           [java.util ArrayDeque LinkedHashMap Map]
           [java.util.concurrent ScheduledThreadPoolExecutor ThreadFactory TimeUnit]))

(defn principal
  "The extension identity from the host exchange, or the owner of a live named lease."
  [request]
  (if-let [owner (:vis.host/owner request)]
    {:owner owner :identity [:extension owner] :store-owner owner :session (:vis.host/session request)
     :worker-scratch (:vis.host/worker-scratch request)}
    (let [id (get-in request [:headers "x-vis-client-id"])
          owner (get-in @instance/server-state [:clients id :name])]
      (when (and owner (instance/live-client? id))
        {:owner owner :identity [:client id] :store-owner (str "sdk:" owner)}))))

(defn refuse!
  ([status code] (refuse! status code nil))
  ([status code message]
   (throw (ex-info (or message "SDK request refused")
                   {::status status ::code code ::public-message message}))))

(defn- shell-argument-message [code]
  (when code
    (get-in (document/schema-document "gateway")
            ["$defs" "error_response" "x-vis-bash-argument-errors" (name code)])))

(defn- request-error
  [schema body]
  (when-let [problems (and schema (document/explain "gateway" schema body))]
    (or (when (and (= schema "sdk_view_update") (vector? (get body "ops")))
          ;; The outer union cannot pick an op shape. Use the same path report
          ;; that the view host gives for an invalid patch.
          (view-spec/live-patch-error {"view_id" "view" "seq" 0 "ops" (get body "ops")}))
        (document/explain-text problems body)
        "The request body must be valid JSON.")))

(defn with-caller
  "Run a new SDK route only with a known caller. Validate its JSON body when specified."
  ([schema f] (with-caller schema http/body-json f))
  ([schema read-body f]
   (fn [request]
    (if-let [caller (principal request)]
      (try
        (let [body (when schema (read-body request))]
          (when-let [message (request-error schema body)]
            (refuse! 400 :invalid-request message))
          (f request caller body))
        (catch clojure.lang.ExceptionInfo e
          (let [{::keys [status code public-message] :keys [type reason]} (ex-data e)
                view-error? (contains? #{:vis/view-invalid-patch :vis/view-invalid-live-view} type)
                message (or public-message
                            (when view-error? reason)
                            (shell-argument-message code)
                            (case code
                              :invalid-request "Check the SDK request arguments."
                              :permission-denied "The SDK caller does not have permission for this operation."
                              :session-not-found "No such session."
                              :view-not-found "No such view for this caller."
                              :subscription-not-found "No such subscription for this caller."
                              :bash-not-found "No such Bash process for this caller."
                              :bash-start-failed "Bash could not start. Check the command and working directory."
                              nil))
                status (or status 400)
                code (or code :invalid-request)]
            (if message
              (http/public-error-response status code message)
              (http/error-response status code "SDK request refused"))))
        (catch IllegalArgumentException _
          (http/error-response 400 :invalid-request "SDK request refused")))
      (http/public-error-response 403 :permission-denied "A live named SDK client lease is required")))))

(defn session
  "Resolve the live session named by an SDK route or body."
  [sid]
  (when sid
    (let [id (parse-uuid sid)]
      (when-not (and id (state/soul id)) (refuse! 404 :session-not-found))
      id)))

(defn- state-handler
  [op schema]
  (with-caller schema
    (fn [request {:keys [owner store-owner]} body]
      (let [{path-owner :owner k :key} (:path-params request)]
        (when-not (= path-owner owner) (refuse! 403 :permission-denied))
        (let [conn (lp/db-info)
              query (cond-> {:extension-id store-owner :kind "py-state"} k (assoc :aggregate-key k))
              put! (fn [key value]
                     (db/db-put-extension-aggregate! conn (assoc query :aggregate-key key :content value)))
              read! #(db/db-get-extension-aggregate conn query)
              delete! #(db/db-delete-extension-aggregates! conn query)]
          (http/json-response
            (if (= :get op)
              (let [row (read!)] {:found (some? row) :value (:content row)})
              {:value (case op
                        :list (into (sorted-map)
                                    (map (juxt :aggregate-key :content))
                                    (db/db-list-extension-aggregates conn query))
                        :set (do (put! k (get body "value")) nil)
                        (:delete :clear) (do (delete!) nil)
                        :update (do (doseq [[key value] (get body "values")] (put! key value)) nil)
                        :pop (let [query (assoc query :aggregate-key (get body "key"))
                                   row (db/db-get-extension-aggregate conn query)]
                               (db/db-delete-extension-aggregates! conn query)
                               (if row (:content row) (get body "default"))))})))))))

(defn- secret-handler
  [op]
  (with-caller (when (= op :reveal) "empty_object")
    (fn [request _ _]
      (let [handle (get-in request [:path-params :name])]
        (-> (http/json-response
              {:value (case op :reveal (view/reveal-secret handle) :forget (view/forget-secret! handle))})
            (assoc-in [:headers "Cache-Control"] "no-store"))))))

(defn- caller-session
  [caller sid]
  (let [bound (:session caller)]
    (when (and sid (= :extension (first (:identity caller))) (not= sid bound))
      (refuse! 403 :permission-denied))
    (session (or sid bound))))

(defn- notify-handler
  []
  (with-caller "sdk_notification_request"
    (fn [_ {:keys [owner] :as caller} body]
      (let [sid (caller-session caller (get body "session"))]
        (services/dispatch! "notify" body {:owner owner :session-id (some-> sid str)})
        (http/json-response {})))))

(defn bus-caller
  "The signal identity keeps scripts and extensions separate."
  [caller sid]
  {:owner (if (= :extension (first (:identity caller))) (:owner caller) (:identity caller))
   :session (some-> (caller-session caller sid) str)})

(def ^:private ordered-objects
  (reify JSONReader$ObjReader
    (newObj [_] (LinkedHashMap.))
    (onKV [_ obj k v]
      (.put ^Map obj k v)
      obj)))

(defn- event-body [request]
  (http/body-json request
    (fn [text]
      (try
        (let [value (json/read-json text :obj-iface ordered-objects)]
          (when (instance? Map value) (into {} value)))
        (catch Exception _ nil)))))

(defn- publish-handler
  []
  (with-caller "sdk_event_request" event-body
    (fn [_ caller {:strs [topic data scope session]}]
      (when (= "vis" (first (str/split topic #"\."))) (refuse! 403 :permission-denied))
      (http/json-response {:delivered (bus/publish-json! (bus-caller caller session) topic
                                                         (wire/canonical-json-str data) scope)}))))

(defn signal-json
  "Encode a signal without changing the JSON data of the publisher."
  [signal]
  (let [body (wire/json-str (dissoc signal "data"))]
    (str (subs body 0 (dec (count body))) ",\"data\":" (bus/data-json signal) "}")))

(defn wait-ms
  "The bounded wait for one gateway request."
  [request]
  (let [value (http/query-long request "wait_ms")]
    (when (and (get-in request [:query-params "wait_ms"]) (not (and value (<= 0 value))))
      (refuse! 400 :invalid-request))
    (min 30000 (long (or value 0)))))

(defonce ^:private subscriptions (atom {}))
(def ^:private subscription-idle-ms 120000)
(def ^:private subscription-limit (:backlog gateway-contract/bus-limits))

(defn- close-subscription!
  [id {:keys [^ArrayDeque queue state source bus-id] :as row} idle-before]
  (locking queue
    (when (and (identical? row (get @subscriptions id))
               (or (nil? idle-before) (<= (long (:seen @state)) (long idle-before))))
      (swap! subscriptions dissoc id)
      (swap! state assoc :closed? true)
      (.clear queue)
      (.notifyAll queue)
      (bus/unsubscribe! (:owner source) bus-id))))

(defonce ^:private subscription-reaper
  (delay
    (let [executor (ScheduledThreadPoolExecutor.
                     1 (reify ThreadFactory
                         (newThread [_ run]
                           (doto (Thread. run "vis-sdk-subscriptions") (.setDaemon true)))))]
      (.scheduleWithFixedDelay executor
                               ^Runnable (fn []
                                           (let [cutoff (- (System/currentTimeMillis) subscription-idle-ms)]
                                             (doseq [[id row] @subscriptions]
                                               (close-subscription! id row cutoff))))
                               30 30 TimeUnit/SECONDS)
      executor)))

(defn- open-subscription!
  [caller {:strs [topic scope session_id]}]
  (let [source (assoc (bus-caller caller session_id) :scope scope)
        id (str (random-uuid))
        queue (ArrayDeque.)
        state (atom {:seen (System/currentTimeMillis) :dropped 0})
        deliver! (fn [signal]
                   (locking queue
                     (when-not (:closed? @state)
                       (if (< (.size queue) subscription-limit)
                         (.addLast queue signal)
                         (swap! state update :dropped inc))
                       (.notifyAll queue))))
        bus-id (bus/subscribe! source topic deliver!)
        row {:queue queue :state state :source source :bus-id bus-id :identity (:identity caller)}]
    @subscription-reaper
    (swap! subscriptions assoc id row)
    (when (and (= :client (first (:identity caller))) (not (instance/live-client? (second (:identity caller)))))
      (close-subscription! id row nil)
      (refuse! 403 :permission-denied))
    id))

(defn- pull-subscription!
  [{:keys [^ArrayDeque queue state]} ms]
  (let [deadline (+ (System/nanoTime) (* (long ms) 1000000))]
    (locking queue
      (swap! state assoc :seen (System/currentTimeMillis))
      (loop []
        (let [left (quot (- deadline (System/nanoTime)) 1000000)]
          (cond (:closed? @state) (refuse! 404 :subscription-not-found)
                (and (.isEmpty queue) (pos? left)) (do (.wait queue (long left)) (recur))
                :else (let [result {:events (vec queue) :dropped (:dropped @state)}]
                        (.clear queue)
                        (swap! state assoc :seen (System/currentTimeMillis) :dropped 0)
                        result)))))))

(defn- subscription-handler [op]
  (with-caller (when (= :open op) "sdk_subscription_request")
    (fn [request caller body]
      (if (= :open op)
        (http/json-response 201 {:subscription-id (open-subscription! caller body)})
        (let [id (get-in request [:path-params :subscription-id])
              row (get @subscriptions id)]
          (when-not (= (:identity caller) (:identity row)) (refuse! 404 :subscription-not-found))
          (if (= :read op)
            (let [{:keys [events dropped]} (pull-subscription! row (wait-ms request))]
              {:status 200 :headers {"Content-Type" "application/json"}
               :body (str "{\"events\":[" (str/join "," (map signal-json events)) "],\"dropped\":" dropped "}")})
            (do (close-subscription! id row nil) (http/json-response {}))))))))

(defonce ^:private input-receipts (atom {}))

(defn release-client!
  "End the subscriptions and input forms of a client whose lease ended."
  [id]
  (let [identity [:client id]
        [old _] (swap-vals! input-receipts #(into {} (remove (fn [[[owner _ _] _]] (= identity owner))) %))]
    (doseq [[[owner _ _] receipt] old :when (= owner identity)]
      (view/stop-input! receipt))
    (doseq [[subscription row] @subscriptions :when (= identity (:identity row))]
      (close-subscription! subscription row nil))))

(defn- input-handler [op]
  (with-caller (when (= :open op) "sdk_input_request")
    (fn [request caller body]
      (let [sid (str (session (get-in request [:path-params :sid])))
            owner (:identity caller)
            id (get-in request [:path-params :view-id])
            key [owner sid id]]
        (case op
          :open (let [id (str (random-uuid))
                      receipt (view/start-input! (assoc body "id" id "session_id" sid))
                      cutoff (- (System/currentTimeMillis) 300000)]
                  (swap! input-receipts
                         (fn [rows]
                           (assoc (into {} (remove (fn [[_ row]]
                                                     (and (realized? (:promise row))
                                                          (< (long (:at row)) cutoff)))) rows)
                             [owner sid id] (assoc receipt :at (System/currentTimeMillis)))))
                  (http/json-response 201 {:request-id id}))
          :read (if-let [receipt (get @input-receipts key)]
                  (let [answer (deref (:promise receipt) (wait-ms request) nil)]
                    (http/json-response {:answer (some-> answer view/answer->wire)}))
                  (refuse! 404 :view-not-found))
          :cancel (if-let [receipt (get @input-receipts key)]
                    (do (view/stop-input! receipt) (http/json-response {}))
                    (refuse! 404 :view-not-found)))))))

(defn- shell-origin [caller]
  (wire/json-str (into ["sdk-shell"] (:identity caller))))

(defn- shell-capability [sid caller id]
  (task/shell-capability sid id (shell-origin caller)))

(defn- shell-by-name [sid caller name]
  (some (fn [row]
          (let [cap (shell-capability sid caller (:id row))]
            (when (= name (:id cap)) cap)))
        (rseq (task/tasks sid))))

(defn- shell-grants [caller env]
  (when (= :extension (first (:identity caller)))
    (some #(when (= (:owner caller) (:ext/name %)) (:ext/grants %))
          (extension/registered-extensions (workspace/workspace-root env)))))

(defn- canonical-absolute-path ^Path [path]
  (try
    (let [file (io/file path)]
      (when (.isAbsolute file) (.toPath (.getCanonicalFile file))))
    (catch IOException _ nil)))

(defn- shell-write-paths [caller env jailed? declared paths]
  (when (seq paths)
    (when-not (and jailed? (= :extension (first (:identity caller))))
      (refuse! 403 :permission-denied))
    (let [roots (into [] (keep canonical-absolute-path)
                      (concat (when-let [scratch (:session/scratch env)] [scratch])
                               (when-let [scratch (and (= (:session caller) (str (:session-id env)))
                                                      (:worker-scratch caller))]
                                 [scratch])
                              (keep #(when (= :read-write (:mode %)) (:path %)) declared)))]
      (mapv (fn [path]
              (let [child (canonical-absolute-path path)]
                (when-not (and child (some #(.startsWith child ^Path %) roots))
                  (refuse! 403 :permission-denied))
                (str child)))
            paths))))

(defn- shell-answer [capability]
  (let [snapshot (try (shell/sdk-task-op capability "snapshot" nil)
                      (catch clojure.lang.ExceptionInfo e
                        ;; A sweep can remove the Task while the caller waits for it.
                        (if (= :bash-not-found (:sdk-error (ex-data e)))
                          (refuse! 404 :bash-not-found)
                          (throw e))))]
    (assoc snapshot
      "id" (:task-id capability) "name" (:id capability) "session_id" (str (:session capability)))))

(defn- await-shell!
  "Wait up to `ms` for the shell Task to end. An interrupt cancels only the wait: a
   host call that the Python worker releases interrupts the thread that serves it.
   Keep the interrupt for the caller and answer the current state."
  [sid capability ms]
  (when (pos? (long ms))
    (try (task/await! sid (:task-id capability) {:timeout-ms ms :observation? true})
         (catch InterruptedException _
           (.interrupt (Thread/currentThread))))))

(defn- shell-handler [op schema]
  (with-caller schema
    (fn [request caller body]
      (let [sid (caller-session caller (get-in request [:path-params :sid]))
            id (get-in request [:path-params :bash-id])
            cap (when id (or (shell-capability sid caller id)
                             (when (= :read op) (shell-by-name sid caller id))))]
        (when (and id (nil? cap)) (refuse! 404 :bash-not-found))
        (http/json-response
          (case op
            :start (let [env (assoc (lp/env-for sid) :session-id sid :shell-origin (shell-origin caller))
                         jailed? (get body "is_jailed")
                         declared (shell-grants caller env)
                         paths (shell-write-paths caller env jailed? declared (get body "allow_read_write"))
                         opts (cond-> (select-keys body ["command" "cwd" "env" "stdin" "timeout" "id"])
                                (seq paths) (assoc "allow_read_write" paths))
                         start! (if jailed? shell/jailed-shell shell/trusted-extension-shell)
                         answer (try (shell/task-result (start! (assoc env :shell/extension-grants declared) opts))
                                     (catch clojure.lang.ExceptionInfo e
                                       (let [code (:sdk-error (ex-data e))]
                                         (if (shell-argument-message code)
                                           (refuse! 400 code)
                                           (throw e)))))
                         id (get-in answer [:result "__vis_shell_task__" "id"])]
                     (if-let [cap (when id (shell-capability sid caller id))]
                       (shell-answer cap)
                       (refuse! 400 :bash-start-failed)))
            :list {:bash (into [] (comp (keep #(shell-capability sid caller (:id %)))
                                          (map shell-answer)) (task/tasks sid))}
            :read (do (await-shell! sid cap (wait-ms request))
                      (shell-answer cap))
            :logs (let [options (reduce (fn [opts [query-key name]]
                                          (if (contains? (:query-params request) query-key)
                                            (if-let [value (http/query-long request query-key)]
                                              (if (and (= name "limit") (neg? value))
                                                (refuse! 400 :invalid-request)
                                                (assoc opts name value))
                                              (refuse! 400 :invalid-request))
                                            opts))
                                        {} [["start" "offset"] ["lines" "lines"] ["limit" "limit"]])
                        options (if (contains? (:query-params request) "max_pages")
                                  (let [raw (http/query-str request "max_pages")
                                        count (when (and raw (re-matches #"[0-9]+" raw)) (bigint raw))]
                                    (cond (= "all" raw) (assoc options "max_pages" nil)
                                          (and count (pos? count)) (assoc options "max_pages" count)
                                          :else (refuse! 400 :invalid-request)))
                                  options)]
                    (assoc (shell/sdk-task-op cap "logs" options) "id" id))
            :input (assoc (shell/sdk-task-op cap "send" {"text" (get body "text")}) "id" id)
            :stop (do (shell/sdk-task-op cap "cancel" nil) (shell-answer cap))))))))

(def handlers
  {[:post "/v1/sessions/:sid/views/input"] (input-handler :open)
   [:get "/v1/sessions/:sid/views/input/:view-id"] (input-handler :read)
   [:delete "/v1/sessions/:sid/views/input/:view-id"] (input-handler :cancel)
   [:post "/v1/sessions/:sid/bash"] (shell-handler :start "sdk_bash_request")
   [:get "/v1/sessions/:sid/bash"] (shell-handler :list nil)
   [:get "/v1/sessions/:sid/bash/:bash-id"] (shell-handler :read nil)
   [:get "/v1/sessions/:sid/bash/:bash-id/log"] (shell-handler :logs nil)
   [:post "/v1/sessions/:sid/bash/:bash-id/input"] (shell-handler :input "sdk_bash_input")
   [:post "/v1/sessions/:sid/bash/:bash-id/stop"] (shell-handler :stop "empty_object")
   [:get "/v1/state/:owner"] (state-handler :list nil)
   [:get "/v1/state/:owner/:key"] (state-handler :get nil)
   [:put "/v1/state/:owner/:key"] (state-handler :set "sdk_value")
   [:delete "/v1/state/:owner/:key"] (state-handler :delete nil)
   [:post "/v1/state/:owner/actions/clear"] (state-handler :clear "empty_object")
   [:post "/v1/state/:owner/actions/update"] (state-handler :update "sdk_state_update")
   [:post "/v1/state/:owner/actions/pop"] (state-handler :pop "sdk_state_pop")
   [:post "/v1/secrets/:name/reveal"] (secret-handler :reveal)
   [:delete "/v1/secrets/:name/cache"] (secret-handler :forget)
   [:post "/v1/notifications"] (notify-handler)
   [:post "/v1/events"] (publish-handler)
   [:post "/v1/events/subscriptions"] (subscription-handler :open)
   [:get "/v1/events/subscriptions/:subscription-id"] (subscription-handler :read)
   [:delete "/v1/events/subscriptions/:subscription-id"] (subscription-handler :close)})
