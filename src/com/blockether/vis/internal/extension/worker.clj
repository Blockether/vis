(ns com.blockether.vis.internal.extension.worker
  "Load a contract into a trusted worker owned by one extension scope."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.extension-ids :as declaration]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.config.runtime-settings :as settings]
            [com.blockether.vis.internal.extension.approval :as approval]
            [com.blockether.vis.internal.extension.contributions :as contributions]
            [com.blockether.vis.internal.extension.callbacks :as callbacks]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.extension.declaration :as registration]
            [com.blockether.vis.internal.extension.implementation :as implementation]
            [com.blockether.vis.internal.extension.loose-source :as loose]
            [com.blockether.vis.internal.extension.loose-access :as access]
            [com.blockether.vis.internal.extension.result :as result-schema]
            [com.blockether.vis.internal.extension.services :as services]
            [com.blockether.vis.internal.foundation.mpl-capture :as capture]
            [com.blockether.vis.internal.foundation.shell :as shell]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.internal.runtime.worker-settings :as worker-settings]
            [com.blockether.vis.internal.extension.worker-transport :as transport]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.util :as util]
            [com.blockether.vis.internal.view.core :as view]
            [taoensso.telemere :as tel])
  (:import [java.io File]
           [java.nio.charset StandardCharsets]
           [java.security MessageDigest]
           [java.util Base64 HexFormat UUID]
           [java.util.concurrent CancellationException RejectedExecutionException ThreadPoolExecutor
            TimeUnit]
           [java.util.concurrent.locks ReentrantLock]))

(set! *warn-on-reflection* true)

(def ^:private host-document "extension-host")

;; The Linux jail mounts system libraries before the worker can connect.
(def ^:private startup-ms 30000)

(def ^:private service-table
  (delay (get (document/schema-document host-document) "x-vis-services")))

(defn- check-service-data!
  [op spec phase data]
  (let [definition (subs (get-in spec [phase "$ref"]) (count "#/$defs/"))]
    (when-not (document/valid? host-document definition data)
      (throw (ex-info (str "Invalid " phase " for Vis extension service " op ".") {})))))

(defn- service-reply
  [service {:strs [id call] op "service" payload "payload"} expected-call]
  (try (let [spec (get @service-table op)]
         (when-not (and spec (not= op "grant"))
           (throw (ex-info "Unknown Vis extension service." {})))
         (when-not (and service (= call expected-call))
           (throw (ex-info "The service is not available in this call." {})))
         (check-service-data! op spec "payload" payload)
         (let [result (wire/->wire (service op payload))]
           (check-service-data! op spec "result" result)
           {:id id :value result}))
       (catch InterruptedException t (throw t))
       (catch Exception t
         {:id id
          :error {:code (if (= :vis/unsupported (:type (ex-data t))) "unsupported" "service-error")
                  :message (or (ex-message t) "The extension service failed.")}})))

(def ^:private discovery-reply-bytes
  (delay (get-in (document/schema-document "runtime-protocol")
                 ["$defs" "discover_result" "x-vis-max-bytes"])))

(defn- exchange-lines!
  [{:keys [in out ids]} request service]
  (let [id
        (swap! ids inc)

        frame
        (assoc request :id id)]

    (when-not (document/valid? "runtime-protocol" (str (:op request) "_request") frame)
      (throw (ex-info "Invalid extension request." {:type ::protocol})))
    (transport/write-frame! out frame)
    (loop []

      (let [reply
            (transport/read-frame! in (when (= "discover" (:op request)) @discovery-reply-bytes))]
        (cond (and (not= "discover" (:op request))
                   (document/valid? "runtime-protocol" "host_call_request" reply))
              (do (transport/write-frame! out (service-reply service reply (:call request)))
                  (recur))
              (and (= id (get reply "id")) (document/valid? "runtime-protocol" "reply" reply))
              {:value (get reply "value")}
              (and (= id (get reply "id")) (document/valid? "runtime-protocol" "error" reply))
              {:error (get-in reply ["error" "message"])
               :error-type (get-in reply ["error" "code"])}
              :else (throw (ex-info "Invalid extension reply." {:type ::protocol})))))))

(defn- stop-process!
  [{:keys [out ids active subscriptions inputs] :as process}]
  (when (and out ids (nil? @active))
    (let [stop (future
                 (try (transport/write-frame! (:out process) {:id (swap! (:ids process) inc) :op "stop"})
                      (catch Exception _ nil)))]
      (try (deref stop 50 nil)
           (finally (future-cancel stop)))))
  (transport/stop! process)
  (locking active
    (when-let [job (first (reset-vals! active services/closed))]
      (when-not (= job services/closed) (future-cancel job))))
  (services/end-subscriptions! subscriptions (constantly true))
  (services/end-inputs! inputs (constantly true)))

(def ^:private ^:dynamic *exchange-thread*
  "The only host thread that can send a nested request on paused worker connections."
  nil)

(defn- exchange!
  [{:keys [active] :as process} request service timeout-ms]
  (let [job (locking active
              (when (= services/closed @active)
                (throw (ex-info "The runtime extension is closed." {:type ::closed})))
              (reset! active
                      (future
                        (binding [*exchange-thread* (Thread/currentThread)]
                          (try (exchange-lines! process request service)
                               (catch Exception t t))))))]
    (try (let [reply (if timeout-ms (deref job timeout-ms ::timeout) @job)]
           (cond (= ::timeout reply) (throw (ex-info "The runtime extension worker timed out."
                                                     {:type ::timeout}))
                 (instance? Exception reply) (throw reply)
                 :else reply))
         (catch CancellationException _
           (throw (ex-info "The runtime extension is closed." {:type ::closed})))
         (finally (future-cancel job) (compare-and-set! active job nil)))))

(defn- kebab [id] (str/replace id "_" "-"))

(defn- compile-tool
  [defs {:strs [parameters result] :as tool}]
  (let [required
        (filterv #(get % "required") parameters)

        optional
        (filterv #(not (get % "required")) parameters)]

    {:tool tool
     :required required
     :optional optional
     :validator (result-schema/compile-result defs result)}))

(defn- resolve-options
  [id parameters options]
  (let [options
        (wire/->wire options)

        pairs
        (mapcat (fn [{:strs [name aliases]}]
                  (map #(vector % name) (cons name aliases)))
                parameters)

        names
        (into {} pairs)

        parsed
        (reduce-kv (fn [m k v]
                     (let [canonical (get names k)]
                       (cond (nil? canonical) (throw (ex-info
                                                       (str "Unknown option " k " for " id ".")
                                                       {:type ::arguments}))
                             (contains? m canonical)
                             (throw (ex-info (str "Duplicate option " canonical " for " id ".")
                                             {:type ::arguments}))
                             :else (assoc m canonical v))))
                   {}
                   options)]

    (into {}
          (keep (fn [{:strs [name default] :as param}]
                  (cond (contains? parsed name) [name (get parsed name)]
                        (contains? param "default") [name default])))
          parameters)))

(defn- positional-arguments
  [{:keys [required optional]} id args]
  (let [n
        (count required)

        args
        (vec args)

        options
        (get args n)]

    (when-not (or (= n (count args)) (and (seq optional) (= (inc n) (count args)) (map? options)))
      (throw (ex-info (str "Invalid arguments for "
                           id
                           ": give "
                           n
                           " positional arguments"
                           (when (seq optional) " and an optional map")
                           ".")
                      {:type ::arguments})))
    (merge (zipmap (map #(get % "name") required) (subvec args 0 n))
           (resolve-options id optional (or options {})))))

(defn- canonical-arguments
  [{:keys [required optional]} id arguments]
  (let [names (into #{} (map #(get % "name")) (concat required optional))]
    (when-not (and (map? arguments)
                   (every? names (keys arguments))
                   (every? #(contains? arguments (get % "name")) required))
      (throw (ex-info (str "Give an object of declared parameter names for " id ".")
                      {:type ::arguments})))
    arguments))

(defn- call-request
  [id arguments]
  {:op "call"
   :kind "tool"
   :target id
   :call (str (UUID/randomUUID))
   :context {}
   :arguments (walk/postwalk (fn [value]
                               (if (bytes? value)
                                 {"__vis_bytes__" (.encodeToString (Base64/getEncoder)
                                                                   ^bytes value)}
                                 value))
                             arguments)})

(defn- state-directory
  [runtime-id scope name]
  (let [digest
        (MessageDigest/getInstance "SHA-256")

        hash
        (.formatHex (HexFormat/of) (.digest digest (.getBytes (wire/json-str scope) "UTF-8")))]

    (io/file (paths/vis-home) "extension-state" runtime-id hash name)))

(declare invoke-callback!)

(defn- request-access!
  [{:keys [loose-identity view-owner declaration]} payload]
  (when-not loose-identity
    (throw (ex-info "Access requests are only for a bound loose extension." {})))
  (access/request! loose-identity
                   (:loose-access view-owner)
                   (:access-rate view-owner)
                   (set (get declaration "env"))
                   payload))

(defn- require-access!
  [entry kind name]
  (when-not (:is_approved (request-access! entry {"kind" kind "name" name}))
    (throw (ex-info (access/message (:loose-identity entry) kind name) {}))))

(def ^:private loose-command-pattern
  (let [word
        "(?:[A-Za-z0-9_./,:=+@%~-]++|'[^']*+')++"

        prefix
        "([A-Za-z_][A-Za-z0-9_]*=[A-Za-z0-9_.-]+[ \t]+)*+"

        program
        "([A-Za-z0-9_][A-Za-z0-9_.+-]{0,127})"

        suffix
        (str "((?:[ \t]+" word ")*+(?:[ \t]+>[ \t]+" word "(?:[ \t]+2>&1)?)?)")]

    (re-pattern (str "[ \t]*" prefix program suffix "[ \t]*"))))

(defn- shell-program!
  [entry command]
  (when-not (and (string? command)
                 (<= 1 (count command) 4096)
                 (not (re-find #"[\r\n\x00]" command)))
    (throw (ex-info "Give a short, single shell command for the loose extension." {})))
  (let [[_ _ program suffix] (re-matches loose-command-pattern command)]
    (when-not program
      (throw (ex-info
               "Use one literal program and optional output redirection in a loose extension shell."
               {})))
    (require-access! entry "exec" program)
    [program suffix]))

(defn- shell-command!
  [entry command]
  (let [[program suffix] (shell-program! entry command)
        path (get-in entry [:view-owner :loose-access :programs program])
        ;; Preserve only the literal assignments checked by the command pattern.
        prefix (second (re-find #"^[ \t]*((?:[A-Za-z_][A-Za-z0-9_]*=[A-Za-z0-9_.-]+[ \t]+)*)"
                                  command))]

    (str prefix "exec '" (str/replace path "'" "'\"'\"'") "'" suffix)))

(defn- dispatch-service
  [entry environment call dir secrets op payload]
  (extension/with-context {:env environment :ext (:spec entry)}
                          (services/dispatch!
                            op
                            (if (= "notify" op) (wire/->wire payload) payload)
                            {:entry entry
                             :environment environment
                             :call call
                             :dir dir
                             :secrets secrets
                             :invoke (partial invoke-callback!
                                              (assoc entry :callback-process (:view-owner entry)))
                             :printer contributions/*provider-printer*
                             :shell-tool-refusal "Use the shell service to start a shell."})))

(defn- run-service
  [entry environment call dir secrets op payload]
  (let [loose? (= :discovered (:origin entry))
        shell-route (when (and loose? (= "gateway-request" op))
                      (services/confined-shell-route payload))]
    (cond (= "access-request" op) (request-access! entry payload)
          (and loose? (#{"env" "host-env"} op))
          (when (some #{payload} (get-in entry [:declaration "env"]))
            (require-access! entry "env" payload)
            (get-in entry [:view-owner :loose-access :environment payload]))
          (and loose? (= "shell" op))
          (let [[command opts] payload
                command (shell-command! entry command)
                process (:view-owner entry)]

            (when (some #(seq (get opts %)) ["cwd" "read_write" "read_only" "env"])
              (throw (ex-info "A loose extension shell uses only the worker's approved grants."
                              {})))
            (dispatch-service (assoc entry :confined-shell-policy (:launch-policy process))
                              environment
                              call
                              dir
                              secrets
                              op
                              [command opts]))
          (and loose? (= "process" op))
          (let [[[cmd & args] opts] payload
                program (.getName (io/file cmd))
                process (:view-owner entry)]

            (require-access! entry "exec" program)
            (when (some #(seq (get opts %)) ["dir" "env"])
              (throw (ex-info "A loose extension process uses only the worker's approved grants."
                              {})))
            (shell/confined-extension-process
              environment
              (into [(get-in process [:loose-access :programs program])] args)
              opts
              (:launch-policy process)
              (:worker-scratch entry)))
          shell-route
          (services/confined-shell-request! (assoc entry :confined-shell-policy
                                                   (get-in entry [:view-owner :launch-policy]))
                                            environment call shell-route payload
                                            (partial shell-command! entry))
          (and loose? (= "tool-call" op) (= "bash" (first payload)))
          (let [[_ args kwargs] payload
                command (or (get kwargs "command")
                            (if (map? (first args))
                              (get (first args) "command")
                              (first args)))]
            (when command (shell-program! entry command))
            (throw (ex-info "Use the shell service to start a shell." {})))
          :else (dispatch-service entry environment call dir secrets op payload))))

(def ^:private ^:dynamic *active-workers*
  "Processes paused in synchronous host services, indexed by worker atom."
  {})

(def ^:private ^:dynamic *call-depth* 0)

(defn- stop-entry!
  [{:keys [worker closed? hook-worker origin root] :as entry}]
  (when-let [process (locking worker (reset! closed? true) (first (reset-vals! worker nil)))]
    (stop-process! process)
    (view/close-owned-by! process))
  (.shutdownNow ^ThreadPoolExecutor hook-worker)
  (services/cancel-shells! entry (constantly true))
  (when (= :discovered origin) (loose/delete-snapshot! root)))

(defn- discard-worker!
  [{:keys [worker]} process]
  (when (locking worker (compare-and-set! worker process nil))
    (stop-process! process)
    (view/close-owned-by! process)))

(defn- expect-value!
  [op {:keys [value error]}]
  (when (or error (not (document/valid? "runtime-protocol" (str op "_result") value)))
    (throw (ex-info (or error (str "Invalid " op " reply from the extension worker."))
                    {:type ::protocol})))
  value)

(defn discover!
  "Run discovery in a disposable, confined worker with no host services."
  [descriptor source]
  (let [root (loose/snapshot! source)]
    (try (let [process (transport/start!
                         {:descriptor descriptor :root root :source-dir (:source-dir source)
                          :startup-timeout-ms startup-ms})]
           (try
             (let [{:strs [capabilities]}
                   (expect-value! "hello"
                                  (exchange! process
                                             {:op "hello"
                                              :role "extension"
                                              :protocol-version 1
                                              :limits (worker-settings/hello-limits {} descriptor)}
                                             nil
                                             startup-ms))]
               (when-not (some #{"discover"} capabilities)
                 (throw (ex-info "The extension runtime does not support discovery." {})))
               (let [reply (expect-value! "discover"
                                          (exchange! process
                                                     (cond-> {:op "discover" :package-dir (str root)
                                                              :entry (:entry source)}
                                                       (:source-dir source) (assoc :source-dir (:source-dir source)))
                                                     nil
                                                     startup-ms))]
                 (loose/validate! (get descriptor "id") (:entry source) (get reply "declaration"))))
             (finally (stop-process! process))))
         (finally (loose/delete-snapshot! root)))))

(defn- ensure-worker!
  [{:keys [worker closed? implementation prepared startup-timeout-ms root binding origin source-dir]
    :as entry}]
  (locking worker
    (when @closed? (throw (ex-info "The extension scope is closed." {:type ::closed})))
    (let [contract
          (:declaration entry)

          access
          (transport/workspace-access entry)

          receipt
          (when-let [identity (:loose-identity entry)]
            (access/receipt identity))

          access-id
          (when (get receipt "approval") (get receipt "id"))

          prior
          @worker

          ^Process process
          (:process prior)]

      (if (and process
               (.isAlive process)
               (= access (:workspace-access prior))
               (= access-id (get-in prior [:loose-access :id])))
        prior
        (do
          (when-let [old (first (reset-vals! worker nil))]
            (stop-process! old)
            (view/close-owned-by! old))
          (let [extra
                (when access-id (access/launch-access (:loose-identity entry) receipt))

                rate
                (atom nil)

                bound?
                (atom false)

                launch
                (cond-> (assoc entry
                          :workspace-access access
                          :loose-access extra)
                  (= :discovered origin)
                  (-> (update :declaration loose/confined-contract)
                      (assoc :destination-policy-fn (partial access/proxy-destination-policy
                                                             (:loose-identity entry)
                                                             extra
                                                             rate
                                                             bound?))))

                process
                (assoc (transport/start! launch)
                  :workspace-access access
                  :loose-access extra
                  :access-rate rate)]

            (try
              (let [{:strs [capabilities]}
                    (expect-value! "hello"
                                   (exchange!
                                     process
                                     {:op "hello"
                                      :role "extension"
                                      :protocol-version 1
                                      :limits (worker-settings/hello-limits {} (:descriptor entry))}
                                     nil
                                     startup-timeout-ms))

                    reply
                    (expect-value! "bind"
                                   (exchange! process
                                              (cond-> {:op "bind"
                                                       :package-dir (str root)
                                                       :declaration contract
                                                       :implementation implementation
                                                       :prepared prepared}
                                                (= :discovered origin)
                                                (assoc :origin
                                                  "discovered" :access_requests
                                                  true)

                                                source-dir
                                                (assoc :source-dir source-dir))
                                              nil
                                              startup-timeout-ms))]

                (registration/checked-bound! contract reply)
                (when (and @binding (not= @binding reply))
                  (throw (ex-info "The runtime binding changed after restart." {})))
                (vreset! binding reply)
                (reset! bound? true)
                (reset! worker (assoc process
                                 :call-owned-bus? (some #{"call_owned_bus"} capabilities)
                                 :call-owned-input? (some #{"call_owned_input"} capabilities)
                                  :input-validators? (some #{"input_validators"} capabilities)
                                  :view-events? (some #{"view_events"} capabilities)
                                  :inline-views (atom {}))))
              (catch Throwable t (stop-process! process) (throw t)))))))))

(defn- cancel-worker!
  [entry {:keys [out ids] :as process} call]
  ;; A worker can take cancel while waiting for a service. A worker that does not
  ;; process the frame still loses its jail process after this short grace period.
  (let [send (future
               (try (transport/write-frame! out {:id (swap! ids inc) :op "cancel" :call call})
                    (catch Exception _ nil)))]
    (try (deref send 50 nil)
         (finally
           (discard-worker! entry process)
           (future-cancel send)))))

(defn- invoke-worker!
  [{:keys [^ReentrantLock calls timeout-ms worker callback-process callback-current?] :as entry} environment request dir secrets]
  (when (>= (long *call-depth*) 16)
    (throw (ex-info "The runtime extension call depth limit was reached." {})))
  (let [context
        (cond-> {}
          (:session-id environment) (assoc :session_id (str (:session-id environment)))
          (or capture/*attachment-reader* capture/*attachment-sink*) (assoc :has_attachment_store true))

        request
        (update request :context merge context)

        paused (get *active-workers* worker)
        active (when (identical? *exchange-thread* (Thread/currentThread)) paused)]
    (when (and paused (not active))
      (throw (ex-info "A nested worker call must run on its exchange thread." {})))
    (when-not active
      (cond (or extension/*nested-tool-call?* (seq *active-workers*))
            (when-not (.tryLock calls)
              (throw (ex-info "The runtime extension is busy; the nested tool call cannot wait."
                              {})))
            (and timeout-ms (= "callback" (:kind request)))
            (when-not (.tryLock calls (long timeout-ms) TimeUnit/MILLISECONDS)
              (throw (ex-info "The runtime extension callback timed out waiting for the worker."
                              {:type ::timeout})))
            :else (.lockInterruptibly calls)))
    (try (let [token (:cancel-token environment)]
           (when (cancellation/cancelled? token) (throw (InterruptedException.)))
           (when (and callback-current? (not (callback-current?)))
             (throw (ex-info "The view no longer owns this callback." {})))
           (let [process (cond callback-process
                                (if (and (identical? callback-process @worker)
                                         (.isAlive ^Process (:process callback-process)))
                                  callback-process
                                  (throw (ex-info "The extension view owner is no longer active." {})))

                                active active
                                :else (ensure-worker! entry))
                 call (atom true)
                 stop! (fn []
                         (reset! call false)
                         (try (discard-worker! entry process)
                              (finally (services/cancel-shells! entry #(identical? call (:call %))))))
                 dispose! (cancellation/on-cancel! token
                                                  #(try (cancel-worker! entry process (:call request))
                                                        (finally (stop!))))
                 service (partial run-service
                                  (assoc (merge entry
                                                (select-keys process [:subscriptions :inputs :active
                                                                       :call-owned-bus? :call-owned-input?
                                                                        :input-validators?]))
                                    :view-owner process :worker-scratch (str (:scratch process)))
                                  environment
                                  call
                                  dir
                                  secrets)]

             (try (let [reply (binding [*active-workers* (assoc *active-workers* worker process)
                                        *call-depth* (inc *call-depth*)]

                                ;; The guest is waiting for this host service. It can dispatch
                                ;; another call on the same connection before taking its reply.
                                (if active
                                  (exchange-lines! process request service)
                                  (exchange! process request service timeout-ms)))]
                    (when (cancellation/cancelled? token) (throw (InterruptedException.)))
                    reply)
                  (catch Throwable t
                    (if active
                      (services/cancel-shells! entry #(identical? call (:call %)))
                      (stop!))
                    (if (cancellation/cancelled? token) (throw (InterruptedException.)) (throw t)))
                  (finally (reset! call false)
                           (try (let [owned? #(identical? call (:call %))]
                                       (when (:call-owned-bus? process)
                                         (services/end-subscriptions! (:subscriptions process) owned?))
                                       (services/end-inputs! (:inputs process) owned?))
                                 (finally (when dispose! (dispose!))))))))
         (finally (when-not active (.unlock calls))))))

(defn- invoke-tool!
  [{:keys [tools] :as entry} environment id arguments adapt]
  (let [{:keys [validator] :as tool} (get tools id)]
    (when-not tool (throw (ex-info (str "Unknown runtime tool " id ".") {:type ::unknown-tool})))
    (let [request (call-request id (adapt tool id arguments))
          dir (atom nil)
          secrets (atom [])]

      (try (let [{:keys [error error-type value] :as reply}
                 (invoke-worker! entry environment request dir secrets)]
             (services/check-secret! secrets reply)
             (when error
               (throw (ex-info error
                               {:type
                                (if (= "unsupported" error-type) :vis/unsupported ::tool-error)
                                :tool id})))
             (result-schema/check! validator
                                   (str "runtime tool " id)
                                   value
                                   {:type ::invalid-result :tool id}))
           (finally (locking dir
                      (services/delete-temp! (first (reset-vals! dir services/closed)))))))))

(defn invoke-object!
  "Call a registered tool with canonical argument names. Keep omitted options absent."
  [entry environment id arguments]
  (invoke-tool! entry environment id arguments canonical-arguments))

(defn invoke!
  "Call a registered tool with required positions and a final options map.
   A call that loses its worker is not tried again."
  [entry environment id args]
  (invoke-tool! entry environment id args positional-arguments))

(defn setting-spec
  "Build a setting row for the host catalog or session from one declaration."
  [invoke {:strs [type] :as setting}]
  (let [fields {"is_secret" :secret?
                "is_settings" :settings?
                "is_persist" :persist?
                "is_experimental" :experimental?}]
    (merge (-> (dissoc setting "read" "write" "on_change")
               (update-keys #(get fields % (wire/engine-key %)))
               (assoc :type (keyword (or type "boolean")))
               (update :persist? #(if (nil? %) true %)))
           (contributions/setting-callbacks invoke setting))))

(defn- invoke-callback!
  ([entry environment id payload] (invoke-callback! entry environment id payload nil))
  ([entry environment id payload callback-current?]
   (let [dir
         (atom nil)

         secrets
         (atom [])

         request
         {:op "call"
          :kind "callback"
          :target id
          :call (str (UUID/randomUUID))
          :arguments (or payload {})
          :context {}}]

     (try (let [{:keys [error value] :as reply}
                (invoke-worker! (-> entry
                                    (assoc :spec @(:callback-spec entry)
                                           :callback-current? callback-current?)
                                    (update :timeout-ms #(or % settings/*eval-timeout-ms*)))
                                environment
                                request
                                dir
                                secrets)]
            (services/check-secret! secrets reply)
            (when error (throw (ex-info error {:type ::callback-error :callback id})))
            value)
          (finally (locking dir
                     (services/delete-temp! (first (reset-vals! dir services/closed)))))))))

(defn dispatch-callback!
  "Call a declared handler from a host contribution, with its callback context."
  [entry environment id payload]
  (invoke-callback! entry environment id payload))

(defn- enqueue-hook!
  [{:keys [worker closed? contract hook-worker]} run]
  (when-not (or @closed? (contains? *active-workers* worker))
    (try (.execute ^ThreadPoolExecutor hook-worker ^Runnable run)
         (catch RejectedExecutionException _
           (when-not @closed?
             (tel/log!
               {:level :warn :id ::hook-dropped :data {:extension (get contract "name")}}))))))

(defn- registry-spec
  [{:keys [contract] :as entry}]
  (let [{:strs [name alias category settings]}
        contract

        alias
        (kebab (or alias name))

        grouped?
        (seq (get contract "groups"))]

    (registration/registry-spec
      contract
      {:source-ns 'com.blockether.vis.internal.extension.worker
       :alias (symbol alias)
       :kind (or category
                 (when (and (= :discovered (:origin entry)) (seq (declaration/tools contract)))
                   "tools"))}
      (merge
        {:ext/toggles (mapv (partial setting-spec (partial invoke-callback! entry)) settings)
         :ext/engine {:ext.engine/exact-symbol-names? (or (boolean grouped?) (= :discovered (:origin entry)))
                      :ext.engine/symbols
                      (mapv
                        (fn [[group {:strs [id doc result activity tag] :as tool}]]
                          (let [rpc-id
                                (declaration/tool-id group id)

                                {:keys [required optional]}
                                (get-in entry [:tools rpc-id])

                                argv
                                (into ['env] (map #(symbol (kebab (get % "name")))) required)

                                sym
                                (if grouped?
                                  (symbol (if group (kebab group) alias) (kebab id))
                                  (symbol (kebab id)))]

                            (assoc (extension/symbol-entry
                                     {:symbol sym
                                      :doc doc
                                      :arglists [(cond-> argv
                                                   (seq optional)
                                                   (conj 'options))]
                                      :fn (fn [environment & args]
                                            (extension/success
                                              {:result (invoke! (assoc entry :spec @(:callback-spec entry)) environment rpc-id args)}))}
                                     (cond-> {:inject-env? true
                                              :tag (keyword (or tag "observation"))
                                              :description doc
                                              :result
                                              "Data that satisfies the declared result schema."
                                              :on-error-fn extension/tool-failure-on-error}
                                       (get tool "contract")
                                       (assoc :contract (get tool "contract"))

                                       activity
                                       (assoc :presenter
                                         (keyword (get activity "presenter")) :activity
                                         (cond-> {:show-start (get activity "show_start" true)}
                                           (get activity "label")
                                           (assoc :headline (get activity "label"))))

                                       (seq optional)
                                       (assoc :params
                                         (mapv (fn [{:strs [name doc]}]
                                                 (cond-> {:name name}
                                                   (seq doc)
                                                   (assoc :note doc)))
                                               optional))))
                              :extension/result-schema result
                              :extension/tool-contract tool)))
                        (declaration/tools contract))}}
        (contributions/contributions contract
                                     (:network-ids entry)
                                    (partial invoke-callback! entry)
                                    (partial enqueue-hook! entry))))))

(defn pool "Make the gateway-owned pool. Close it before gateway shutdown." [] (atom {}))

(defn- prepared-data
  [^File root]
  (let [file (io/file root "prepared.json")]
    (if-not (.exists file)
      {}
      (with-open [in (io/input-stream (implementation/regular-file! root "prepared.json" "Restore the prepared package."))]
        (let [data (.readNBytes ^java.io.InputStream in 65537)]
          (when (> (alength data) 65536) (throw (ex-info "Prepared data exceeds 64 KiB." {})))
          (let [value (json/read-json (str (.decode (.newDecoder StandardCharsets/UTF_8)
                                                   (java.nio.ByteBuffer/wrap data))))]
            (when-not (map? value) (throw (ex-info "Expected prepared package data." {})))
            value))))))

(defn in-parallel
  "Call `f` on each item of `items` at the same time. Return the results in item order.
   Each package worker start waits for a process, so a serial loop adds the waits."
  [f items]
  (let [calls (mapv (fn [item]
                      (let [result (promise)
                            call (bound-fn* #(f item))]
                        ;; A virtual thread, as for gateway requests: each call waits on a process.
                        (Thread/startVirtualThread
                          (fn [] (deliver result (try [(call)] (catch Throwable t [nil t])))))
                        result))
                    items)]
    (mapv (fn [result]
            (let [[value failure] @result]
              (if failure (throw failure) value)))
          calls)))

(defn- publish!
  "Publish a bound `entry` under `key` and return the entry that the pool keeps.
   Another call can publish the same install while this one binds: keep that entry."
  [pool key install entry]
  (let [[kept stopped]
        (locking pool
          (when (nil? @pool)
            (throw (ex-info "The extension pool is closed." {:type ::closed})))
          (let [current (get @pool key)]
            (if (= install (:install current))
              [current entry]
              (do (swap! pool assoc key entry)
                  [entry current]))))]
    (when stopped (stop-entry! stopped))
    kept))

(defn register!
  "Bind a package before publishing it. Keep the existing worker if binding fails."
  [pool
   {:keys [scope package-root runtime-id environment approved-install? executable-approval state-dir
           state-scope project-path startup-timeout-ms timeout-ms source declaration
           discovery-epoch]
    :or {startup-timeout-ms startup-ms}}]
  (let [root
        (when package-root (.getCanonicalFile (io/file package-root)))

        runtime-id
        (or runtime-id (:runtime-id environment))

        descriptor
        (or (packages/descriptor runtime-id)
            (throw (ex-info "Register the extension runtime first." {:runtime-id runtime-id})))

        _
        (packages/require-operation! descriptor :extension)

        {:keys [contract implementation]}
        (if source
          {:contract (loose/validate! runtime-id (:entry source) declaration)
           :implementation (:entry source)}
          (implementation/select! root runtime-id))

        name
        (get contract "name")

        loose-identity
        (when source (access/identity-for descriptor source contract))

        prepared
        (if source {} (prepared-data root))

        home
        (services/extension-setting-home-root environment)

        key
        [scope name]

        workspace-mode
        (when (and (not source) scope approved-install? (= scope (:extension/package-scope environment)))
          (approval/approved-workspace-mode descriptor (.toPath root) contract))

        workspace-env
        (when workspace-mode
          (select-keys environment [:workspace/root :workspace-atom :security-policy :session-id]))

        install
        [root contract descriptor implementation prepared home approved-install? executable-approval
         workspace-mode workspace-env project-path
         (when source [(:path source) (:digest source) discovery-epoch])]]

    (when-not (and scope (string? implementation) (some #{"extension"} (get descriptor "roles")))
      (throw (ex-info "Choose a registered implementation for this package."
                      {:runtime-id runtime-id})))
    ;; Start the worker outside the pool lock, so packages start in parallel. The pool
    ;; lock only reads the current entry and publishes the new one.
    (let [prior (locking pool
                  (when (nil? @pool) (throw (ex-info "The extension pool is closed." {:type ::closed})))
                  (get @pool key))]
      (if (= install (:install prior))
        prior
        (let [tools (into {}
                          (map (fn [[group tool]]
                                 [(declaration/tool-id group (get tool "id"))
                                  (compile-tool (get contract "$defs") tool)]))
                          (declaration/tools contract))
              root (if source (loose/snapshot! source) root)
              entry {:contract contract
                     :declaration contract
                     :install install
                     :descriptor descriptor
                     :implementation implementation
                     :root root
                     :prepared prepared
                     :setting-home-root home
                     :origin (when source :discovered)
                     :loose-identity loose-identity
                     :source-dir (:source-dir source)
                     :workspace-mode workspace-mode
                     :workspace-env workspace-env
                     :state-dir (or state-dir
                                    (state-directory runtime-id (or state-scope scope)
                                                     (if source (util/sha256-hex name) name)))
                     :worker (atom nil)
                     :binding (volatile! nil)
                     :callback-spec (volatile! nil)
                     :closed? (atom false)
                     :calls (ReentrantLock.)
                     :hook-worker (callbacks/hook-worker name (constantly nil))
                     :shell-origin (str "extension:" (UUID/randomUUID))
                     :shells (atom {})
                     :startup-timeout-ms startup-timeout-ms
                     :timeout-ms timeout-ms
                     :tools tools}]

          (try (ensure-worker! entry)
               (let [reply @(:binding entry)
                     prompt (get reply "prompt")
                     bound (registration/checked-bound! contract reply)
                     declared (cond-> (registration/bound-contract contract bound true)
                                source
                                loose/confined-contract

                                (not source)
                                (registration/with-bind-grants! reply approved-install?))
                     _ (when source
                         (access/seed! loose-identity
                                       (update contract "grants" into (get reply "grants"))))
                     _ (implementation/check-callback-coverage! contract
                                                                root
                                                                approved-install?
                                                                runtime-id
                                                                bound)
                     spec (registry-spec (assoc entry
                                           :contract declared
                                           :network-ids (registration/bound-network-ids contract
                                                                                        bound)))
                     prompt-key (extension/prompt-key (or (get contract "prompt_audience")
                                                          (get-in contract
                                                                  ["prompt" "audience"])))
                     entry (assoc entry
                             :contract declared
                             :spec (extension/build-extension (registration/with-bind-prompt
                                                                (cond-> spec
                                                                  (seq project-path)
                                                                  (assoc :ext/project-path
                                                                    project-path)

                                                                  source
                                                                  (assoc :ext/origin :discovered))
                                                                prompt-key
                                                                runtime-id
                                                                prompt)))]

                 (vreset! (:callback-spec entry) (:spec entry))
                 (publish! pool key install entry))
               (catch Throwable t (stop-entry! entry) (throw t))))))))

(defn prune-scope!
  "Stop and forget the workers in `scope` whose package names are not in `keep-names`."
  [pool scope keep-names]
  (locking pool
    (doseq [[[owner name :as key] entry]
            @pool

            :when (and (= owner scope) (not (contains? keep-names name)))]

      (swap! pool dissoc key)
      (stop-entry! entry)))
  nil)

(defn scope-owns-open-view?
  "Return true when a worker in `scope` owns an open view or app. Do not start workers."
  [pool scope]
  (boolean
    (some (fn [[[owner _] {:keys [worker]}]]
            (and (= owner scope) (some-> @worker view/owner-context-open?)))
          @pool)))

(defn stop-scope!
  "Stop and forget all workers owned by this scope. Call before session retirement."
  [pool scope]
  (prune-scope! pool scope #{}))

(defn close!
  "Stop all owned workers and refuse more registrations."
  [pool]
  (locking pool
    (doseq [entry (vals (first (reset-vals! pool nil)))]
      (stop-entry! entry)))
  nil)
