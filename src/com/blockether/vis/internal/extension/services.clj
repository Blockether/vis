(ns com.blockether.vis.internal.extension.services
  "Dispatch trusted extension requests after the adapter checks its wire frame."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.extension-ids :as declaration]
            [com.blockether.vis.contract.gateway :as gateway-contract]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.bus :as bus]
            [com.blockether.vis.internal.channel.notifications :as notifications]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.config.scoped :as scoped]
            [com.blockether.vis.internal.config.toggles :as toggles]
            [com.blockether.vis.internal.context.loop :as loop]
            [com.blockether.vis.internal.extension.aggregate :as aggregate]
            [com.blockether.vis.internal.extension.callbacks :as callbacks]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.foundation.shell :as shell]
            [com.blockether.vis.internal.foundation.shim-attach :as attach]
            [com.blockether.vis.internal.gateway.client :as gateway-client]
            [com.blockether.vis.internal.persistance.core :as persistance]
            [com.blockether.vis.internal.runtime.guest-ui :as guest-ui]
            [com.blockether.vis.internal.sandbox.policy :as security-policy]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.task :as task]
            [com.blockether.vis.internal.view.core :as view]
            [com.blockether.vis.internal.view.input-relay :as relay]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [taoensso.telemere :as tel])
  (:import [java.net URLEncoder]
           [java.nio.charset StandardCharsets]
           [java.nio.file FileVisitOption Files]
           [java.nio.file.attribute FileAttribute]
           [java.util Base64]
           [java.util.concurrent ArrayBlockingQueue TimeUnit]))

(set! *warn-on-reflection* true)

(def closed
  "A service scope or temporary directory that the adapter has closed."
  ::closed)

(defonce ^:private compatibility-services (atom {}))

(defn install-compatibility-services!
  "Register host implementations for legacy SDK service IDs."
  [services]
  (swap! compatibility-services merge services)
  nil)

;; Durable state (`vis.state`) — backed by the `extension_aggregate` table
;; (one row per key, kind "py-state", :global scope), NOT the filesystem.
;; State is owned by the extension NAME and survives `/reload` and restarts.
;; The live session env reaches this code as THE ONE context
;; (`extension/*current-environment*`, installed by `extension/with-context`);
;; a context without :db-info (outside a session, or a session whose env
;; carries none) falls back to the process-wide shared DB connection (the same
;; the session store uses) — all :global scope needs. The store writes values as JSON.

(def ^:private state-kind "py-state")

(defn- state-env
  "State handle for `vis.state`: the session's OWN env when the current context
   carries a DB, else the process-wide shared connection. Tests confine
   `vis.state` to an in-memory DB by binding `extension/*current-environment*`."
  []
  (if (:db-info extension/*current-environment*)
    extension/*current-environment*
    {:db-info (persistance/db-shared-connection! (config/resolve-db-spec))}))

(defn- state-get*
  [k]
  (some-> (aggregate/extension-aggregate-get (state-env)
                                             {:key (str k) :kind state-kind :scope :global})
          :content))

(defn- state-put!*
  [k v]
  (aggregate/extension-aggregate-put!
    (state-env)
    {:key (str k) :kind state-kind :scope :global :content v})
  nil)

(defn- state-del!*
  [k]
  (aggregate/extension-delete-aggregate! (state-env) {:key (str k) :kind state-kind :scope :global})
  nil)

(defn- state-keys*
  "Every key `vis.state` can hand back, sorted. A row whose content is nil reads
   as ABSENT through `state-get*` — JSON null and \"never written\" are one value at
   this boundary — so it is not a key the mapping has."
  []
  (->> (aggregate/extension-list-aggregates (state-env) {:kind state-kind :scope :global})
       (filter #(some? (:content %)))
       (keep :aggregate-key)
       (distinct)
       (sort)
       (vec)))

(defn- state!
  "Run a JSON KV operation for the current trusted extension."
  [op {:strs [key value values]}]
  (case op
    "state-get" (state-get* key)
    "state-set" (state-put!* key value)
    "state-delete" (state-del!* key)
    "state-keys" (state-keys*)
    "state-items" (mapv (fn [k] [k (state-get* k)]) (state-keys*))
    "state-update" (doseq [[k v] values] (state-put!* k v))
    "state-clear" (do (aggregate/extension-delete-aggregate! (state-env) {:kind state-kind :scope :global}) nil)
    "state-pop" (let [previous (state-get* key)]
                    (state-del!* key)
                    previous)))

(def ^:private log-levels {"trace" :trace "debug" :debug "info" :info "warn" :warn "error" :error})

(def ^:private notify-levels {"info" :info "success" :success "warn" :warn "error" :error})

(defn- char-count ^long [^String s] (.codePointCount s 0 (.length s)))

(defn- sdk-notice
  "The notice of one `vis.notify` call. An unknown level shows as info. A title, id
   or duration outside the `notification_payload` bounds throws, so the caller sees it."
  [text level title duration-ms notice-id]
  (let [{:keys [title-max-chars notice-id-max-chars] [low high] :duration-ms}
        gateway-contract/notification-limits

        title
        (some-> title
                str
                str/trim
                not-empty)

        notice-id
        (some-> notice-id
                str
                not-empty)]

    (when (and title (> (char-count title) (long title-max-chars)))
      (throw (ex-info (str "vis.notify: title is longer than " title-max-chars " characters")
                      {:error :notify-title :max title-max-chars})))
    (when (and notice-id (> (char-count notice-id) (long notice-id-max-chars)))
      (throw (ex-info
               (str "vis.notify: notice_id is longer than " notice-id-max-chars " characters")
               {:error :notify-notice-id :max notice-id-max-chars})))
    (when (and (some? duration-ms)
               (not (and (integer? duration-ms) (<= (long low) (long duration-ms) (long high)))))
      (throw (ex-info (str "vis.notify: duration_ms must be an integer from " low " to " high)
                      {:error :notify-duration :duration-ms duration-ms})))
    (cond-> {:text (str text) :level (get notify-levels (str level) :info)}
      title
      (assoc :title title)

      duration-ms
      (assoc :duration-ms (long duration-ms))

      notice-id
      (assoc :notice-id notice-id))))

(defn- notice-scope
  "The scope of one `vis.notify` call. Without a scope, a call with a session is a session
   notice and a call without one is global. A session scope without a session throws."
  [scope session-id]
  (let [scope (some-> scope
                      str
                      not-empty)]
    (cond
      (nil? scope) (if session-id "session" "global")
      (not (contains? gateway-contract/notification-scopes scope))
      (throw (ex-info (str "vis.notify: scope must be one of "
                           (str/join ", " (sort gateway-contract/notification-scopes)))
                      {:error :notify-scope :scope scope}))
      (and (= "session" scope) (nil? session-id))
      (throw
        (ex-info
          "vis.notify: scope=\"session\" needs a session; use scope=\"global\" outside a session"
          {:error :notify-scope :scope scope}))
      :else scope)))

;; Notification listeners — fired for each `vis.notify`. The gateway sends the notice to every
;; client of its session, or of every open session when no session is bound.
(defonce ^:private notification-listeners (atom {}))

(defn add-notification-listener!
  "Subscribe `f` to notifications. `f` receives `{:session-id :scope :text :level :extension}`
   and the optional `:title :duration-ms :notice-id`. `:scope` is \"session\" or \"global\";
   `:session-id` is nil for a global notice. Re-registering the same `listener-id` replaces
   the old listener."
  [listener-id f]
  (swap! notification-listeners assoc listener-id f)
  listener-id)

(defn- announce-notification!
  "Give one session notification to every listener. A failing listener is logged."
  [notice]
  (doseq [[id f] @notification-listeners]
    (try (f notice)
         (catch Throwable t
           (tel/log! {:level :warn
                      :id ::notification-listener-failed
                      :data {:listener id :error (ex-message t)}})))))

(defn- notify!
  "Publish the notification of an SDK caller."
  [owner session-id {:strs [text level title duration_ms notice_id scope]}]
  (let [notice (sdk-notice text level title duration_ms notice_id)
        scope (notice-scope scope session-id)]
    (notifications/notify! (:text notice) :level (:level notice))
    (announce-notification! (assoc notice :scope scope :extension owner
                                  :session-id (when (= "session" scope) session-id))))
  nil)

(def ^:dynamic *suspended-contexts*
  "Contexts that wait in a `vis.tools` call further up this call chain.

   A context serves one driver call at a time, and a suspended caller keeps its
   turn until the tool returns, so a call back into one of them would never start."
  #{})

(defn- tool-candidates
  "`[name ext entry]` for each callable symbol of the active extensions."
  [session-env]
  (let [active (set (map :ext/name
                         (some-> (:active-extensions session-env)
                                 deref)))]
    (for [ext (some-> (:extensions session-env)
                      deref)
          :when (contains? active (:ext/name ext))
          entry (extension/ext-symbols ext)
          :when (and (contains? entry :ext.symbol/fn)
                     (if-let [on? (:config/tool-on? session-env)]
                       (on? session-env ext (:ext.symbol/symbol entry))
                       true))]

      [(extension/sdk-tool-name (extension/symbol-binding ext (:ext.symbol/symbol entry))) ext entry])))

(defn- unknown-tool
  "The refusal for `tool`, naming active tools that share its first name segment."
  [tool names]
  (let [head
        (first (str/split tool #"[._]"))

        similar
        (->> names
             (filter #(str/starts-with? % head))
             sort
             (take 12))]

    (ex-info (str
               "vis.tools: no active tool is named `" tool
               "` in this session"
               (if (seq similar)
                 (str "; similar: " (str/join ", " similar))
                 "; pass the tool name, such as `alias_name` or `alias.method`"))
             {:error :unknown-tool :tool tool})))

(defn- call-tool!
  "Run a tool for a calling extension: a
   symbol by its name, or a handle of a sandbox shim through the
   `:ext.symbol/handles` of its door.

   The call runs in the bound session as the model's call would, with its own
   Activity, and answers deep-stringified data. `sess`, the calling context, is
   marked suspended until the tool returns, so a call back into it is refused."
  [sess tool args kwargs shell-tool-refusal]
  (let [session-env extension/*current-environment*]
    (when-not (some-> (:extensions session-env)
                      deref)
      (throw (ex-info "vis.tools needs a bound Vis session" {:error :session-not-bound})))
    (let [usable (filter (fn [[_ _ entry]]
                           (extension/symbol-active? entry session-env))
                         (tool-candidates session-env))
          ;; A door of a sandbox shim has no name of its own: a block types its handles.
          named (remove (fn [[_ _ entry]]
                          (:ext.symbol/binding entry))
                        usable)
          [ext entry arguments] (or (some (fn [[nm ext entry]]
                                            (when (or (= tool nm)
                                                       (= tool (str (extension/symbol-binding
                                                                      ext (:ext.symbol/symbol entry)))))
                                               [ext entry callbacks/call-args]))
                                          named)
                                    (some (fn [[_ ext entry]]
                                            (when-let [handles (:ext.symbol/handles entry)]
                                              (when-let [arguments ((:argv handles) tool)]
                                                [ext entry arguments])))
                                          usable)
                                    (throw (unknown-tool tool (map first named))))
          f (get (extension/wrap-extension ext session-env) (:ext.symbol/symbol entry))]

      (when (and shell-tool-refusal (= 'bash (:ext.symbol/symbol entry)))
        (throw (ex-info shell-tool-refusal {})))
      (binding [*suspended-contexts* (conj *suspended-contexts* sess)
                 extension/*nested-tool-call?* true]
        (callbacks/stringify-deep (apply f (arguments args kwargs)))))))

(defn ^:no-doc project-root-in
  "Map an extension's project path onto a session root (#399)."
  [root project-path]
  (if (str/blank? project-path) root (str (io/file root project-path))))

(defn- host-json
  [status value]
  {:status status
   :headers {"content-type" "application/json"}
   :content (.encodeToString (java.util.Base64/getEncoder)
                             (.getBytes ^String
                                        (wire/json-str value)
                                        java.nio.charset.StandardCharsets/UTF_8))})

(defn- host-refusal
  "A gateway error envelope that the SDK raises as `GatewayError`."
  [status type message]
  (host-json status {:error {:type type :message message}}))

(defn- created-by?
  "True when extension `ext-name` created session `sid`, as its origin records."
  [db ext-name sid]
  (let [origin (:origin (persistance/db-get-session db sid))]
    (and (= "extension" (get origin "kind")) (= ext-name (get origin "extension")))))

(defn- host-may-change?
  "True when extension `ext-name`, bound to session `bound`, may change session `sid`:
   the bound session itself, a managed child of it, or a session that this extension created."
  [db ext-name bound sid]
  (or (= (str bound) sid)
      (= (str bound)
         (some-> (persistance/db-agent-info db sid)
                 :parent_id
                 str))
      (created-by? db ext-name sid)))

(defonce ^:private host-exchange (atom nil))

(defn install-host-exchange!
  "Install the gateway exchange `(f frame extra)` for SDK requests.
   The gateway server installs it, because this namespace cannot require the server."
  [f]
  (reset! host-exchange f)
  nil)

(defn host-exchange-installed?
  "True when the gateway can serve SDK requests."
  []
  (some? @host-exchange))

(def ^:private host-activities
  "The Activity `[operation label show-start?]` of each change through the host door.
   A read has no Activity of its own: a turn wait polls reads, and the calling tool
   already shows its Activity. A team call reaches progress only: the agent table shows
   the team."
  {[:post "/v1/sessions"] [:vis.sessions.create "Create session" false]
   [:post "/v1/sessions/actions/import"] [:vis.sessions.restore "Restore session" true]
   [:patch "/v1/sessions/:sid"] [:vis.session.update "Update session" false]
   [:delete "/v1/sessions/:sid"] [:vis.session.delete "Delete session" false]
   [:post "/v1/sessions/:sid/attachments"] [:vis.session.attach "Attach file" false]
   [:post "/v1/sessions/:sid/agents"] [:vis.council.spawn "Run subagents" false]
   [:post "/v1/sessions/:sid/agents/run"] [:vis.council.run "Run subagents" false]
   [:post "/v1/sessions/:sid/tasks/:task-id/cancel"] [:vis.task.cancel "Cancel Task" false]
   [:post "/v1/sessions/:sid/tasks/:task-id/acknowledge"] [:vis.task.acknowledge "Acknowledge Task" false]
   [:post "/v1/sessions/:sid/agents/answer"] [:vis.council.answer "Answer subagent" false]
   [:post "/v1/sessions/:sid/agents/deny"] [:vis.council.deny "Deny subagent request" false]
   [:post "/v1/sessions/:sid/agents/extend"] [:vis.council.extend "Extend subagent budget" false]
   [:post "/v1/sessions/:sid/agents/grant"] [:vis.council.grant "Grant files to subagent" false]
   [:post "/v1/sessions/:sid/agents/route"] [:vis.council.route "Route subagent message" false]
   [:post "/v1/sessions/:sid/council/entries"] [:vis.council.publish "Publish to Council" false]
   [:post "/v1/sessions/:sid/council/wake"] [:vis.council.wake "Wake session" false]
   [:post "/v1/sessions/:sid/forks"] [:vis.session.fork "Fork session" false]
   [:patch "/v1/sessions/:sid/model"] [:vis.session.set-model "Set session model" false]
   [:post "/v1/sessions/:sid/turns"] [:vis.session.run "Run session" false]
   [:patch "/v1/sessions/:sid/turns/:tid"] [:vis.turn.update "Update turn" false]
   [:post "/v1/speech"] [:vis.speech.speak "Speak text" true]
   [:delete "/v1/speech/jobs/:job-id"] [:vis.speech.cancel "Cancel speech" false]
   [:post "/v1/speech/model"] [:vis.speech.prepare "Prepare speech model" true]
   [:post "/v1/speech/voices"] [:vis.speech.add-voice "Add voice" false]
   [:patch "/v1/speech/voices/:voice-id"] [:vis.speech.update-voice "Update voice" false]
   [:delete "/v1/speech/voices/:voice-id"] [:vis.speech.remove-voice "Remove voice" false]
   [:post "/v1/voice"] [:vis.voice.transcribe "Transcribe audio" true]
   [:delete "/v1/voice/jobs/:job-id"] [:vis.voice.cancel "Cancel transcription" false]
   [:post "/v1/voice/model"] [:vis.voice.prepare "Prepare transcription model" true]
   [:delete "/v1/sessions/:sid/turns/:tid"] [:vis.turn.delete "Delete turn" false]
   [:post "/v1/sessions/:sid/turns/:tid/cancel"] [:vis.turn.cancel "Cancel turn" false]
   [:delete "/v1/sessions/:sid/views/input/:view-id"] [:vis.hitl.cancel "Cancel hitl" false]
   [:post "/v1/sessions/:sid/bash"] [:vis.bash.start "Start bash" false]
   [:post "/v1/sessions/:sid/bash/:bash-id/input"] [:vis.bash.type "Type bash" false]
   [:post "/v1/sessions/:sid/bash/:bash-id/stop"] [:vis.bash.stop "Stop bash" false]
   [:post "/v1/sessions/:sid/fs/actions/read"] [:vis.fs.read "Read fs" false]
   [:post "/v1/sessions/:sid/fs/actions/read_text"] [:vis.fs.read_text "Read text fs" false]
   [:post "/v1/sessions/:sid/fs/actions/write"] [:vis.fs.write "Write fs" false]
   [:post "/v1/sessions/:sid/fs/actions/list"] [:vis.fs.list "List fs" false]
   [:post "/v1/sessions/:sid/fs/actions/copy"] [:vis.fs.copy "Copy fs" false]
   [:post "/v1/sessions/:sid/fs/actions/move"] [:vis.fs.move "Move fs" false]
   [:post "/v1/sessions/:sid/fs/actions/remove"] [:vis.fs.remove "Remove fs" false]
   [:post "/v1/sessions/:sid/fs/actions/mkdir"] [:vis.fs.mkdir "Mkdir fs" false]
   [:post "/v1/sessions/:sid/fs/actions/stat"] [:vis.fs.stat "Stat fs" false]
   [:post "/v1/sessions/:sid/fs/actions/exists"] [:vis.fs.exists "Exists fs" false]
   [:put "/v1/state/:owner/:key"] [:vis.state.set "Set state" false]
   [:delete "/v1/state/:owner/:key"] [:vis.state.delete "Delete state" false]
   [:post "/v1/state/:owner/actions/clear"] [:vis.state.clear "Clear state" false]
   [:post "/v1/state/:owner/actions/update"] [:vis.state.update "Update state" false]
   [:post "/v1/state/:owner/actions/pop"] [:vis.state.pop "Pop state" false]
   [:post "/v1/secrets/:name/reveal"] [:vis.secrets.reveal "Reveal secrets" false]
   [:delete "/v1/secrets/:name/cache"] [:vis.secrets.forget "Forget secrets" false]
   [:post "/v1/notifications"] [:vis.notify.show "Show notify" false]
   [:post "/v1/apps"] [:vis.view.app-open "App open view" false]
   [:patch "/v1/apps/:view-id"] [:vis.view.app-update "App update view" false]
   [:delete "/v1/apps/:view-id"] [:vis.view.app-close "App close view" false]
   [:post "/v1/apps/:view-id/actions"] [:vis.view.app-action "App action view" false]
   [:post "/v1/apps/:view-id/close"] [:vis.view.app-close "Close app" false]
   [:post "/v1/apps/:view-id/reply"] [:vis.view.app-reply "Reply in app" false]
   [:post "/v1/apps/:view-id/submission"] [:vis.view.app-submission "Read app submission" false]
   [:post "/v1/apps/:view-id/archive"] [:vis.view.app-archive "Archive app" false]
   [:post "/v1/apps/:view-id/validated"] [:vis.view.app-validated "Validate app input" false]
   [:post "/v1/events"] [:vis.events.publish "Publish events" false]
   [:post "/v1/events/subscriptions"] [:vis.events.subscribe "Subscribe events" false]
   [:delete "/v1/events/subscriptions/:subscription-id"] [:vis.events.unsubscribe "Unsubscribe events" false]
   [:post "/v1/sessions/:sid/views/:view-id/actions"] [:vis.view.action "Action view" false]
   [:post "/v1/sessions/:sid/views/input"] [:vis.hitl.ask "Ask hitl" false]
   [:post "/v1/sessions/:sid/views/live"] [:vis.view.open "Open view" false]
   [:patch "/v1/sessions/:sid/views/live/:view-id"] [:vis.view.update "Update view" false]
   [:delete "/v1/sessions/:sid/views/live/:view-id"] [:vis.view.close "Close view" false]
   [:post "/v1/sessions/:sid/views/live/:view-id/close"] [:vis.view.close "Close view" false]
   [:post "/v1/sessions/:sid/views/live/:view-id/reply"] [:vis.view.reply "Reply in view" false]
   [:post "/v1/sessions/:sid/views/live/:view-id/submission"] [:vis.view.submission "Read view submission" false]
   [:post "/v1/sessions/:sid/views/live/:view-id/archive"] [:vis.view.archive "Archive view" false]
   [:post "/v1/sessions/:sid/views/live/:view-id/validated"] [:vis.view.validated "Validate view input" false]})

(defn- host-failure
  "The error message of a refused host `reply`, or nil for a success."
  [{:keys [status content]}]
  (when (>= (long status) 400)
    (or (try (-> (.decode (java.util.Base64/getDecoder) (str content))
                 (String. java.nio.charset.StandardCharsets/UTF_8)
                 (json/read-json :key-fn identity)
                 (get-in ["error" "message"]))
             (catch Exception _ nil))
        (str "The host answered status " status))))

(defn env-raw-root
  "The workspace root of the environment before normalization, or nil."
  [env]
  (if-let [live (:workspace-atom env)]
    (:root @live)
    (or (get-in env [:workspace :root]) (:workspace/root env))))

(defn env-root
  "The normalized workspace root of extension context `env`, or nil."
  [env]
  (workspace/normalize-root (env-raw-root env)))

(defn- gateway-request!
  "Serve one SDK `frame` for extension `ext-name` through the installed gateway exchange.
   The `:extension` field of the contract operation decides the access:

   - No field: the route is refused.
   - `:background`: any thread may call it.
   - `:created`: a thread that the guest created may call it only in a session that this
     extension created.
   - `:callback`: only an active callback may call it.

   A change also needs [[host-may-change?]]. A new session records this extension as
   origin, and it starts in the bound session's root when the frame gives no root.
   A callback of a global extension has no bound session: it can create a session
   with a `root` and change only the sessions that it created.
   Each change has the Activity of [[host-activities]]."
  [ext-name bound-session background? frame]
  (let
    [env
     extension/*current-environment*

     bound
     (or (:session-id env) (:session-id bound-session))

     method
     (some-> (get frame "method")
             str/lower-case
             keyword)

     db
     (or (:db-info env)
         (:db-info bound-session)
         ;; Without a bound session, a change checks the origin in the shared store.
         (when (and (nil? bound) (not= :get method))
           (persistance/db-shared-connection! (config/resolve-db-spec))))

     [route {:keys [sid]}]
     (gateway-contract/match-route (get frame "route"))

     access
     (get-in route [:operations method :extension])

     read?
     (= :get method)

     owner-route?
     (true? (get-in route [:operations method "sdk_owner"]))

     create?
     (and (= :post method) (= "/v1/sessions" (:path route)))

     frame
     (let [root (when create? (env-root env))]
       (cond-> frame
         (and root (map? (get frame "body")) (nil? (get-in frame ["body" "root"])))
         (assoc-in ["body" "root"] root)

         (and root (not (contains? frame "body")))
         (assoc "body" {"root" root})))

     local-exchange
     (:host-exchange env)

     exchange
     (if local-exchange (partial local-exchange env method (:path route)) @host-exchange)

     answer
     #(cond
        (nil? exchange) (throw (ex-info "Vis host requests need a running Vis gateway"
                                        {:error :host-exchange-unavailable}))
        (nil? access)
        (host-refusal 403 "forbidden-route" "An extension cannot call this gateway route")
        (and background? (= :callback access))
        (host-refusal
          403
          "forbidden-route"
          "A thread that the extension created cannot call this route; use an extension callback")
        (and background?
             (= :created access)
             (not (and sid db (created-by? db ext-name sid))))
        (host-refusal
          403
          "forbidden-session"
          "A thread that the extension created can send turns only in sessions that the extension created")
        (and (not read?)
             (not owner-route?)
             (nil? bound)
             (not sid)
             (not (and create? (not (str/blank? (str (get-in frame ["body" "root"])))))))
        (host-refusal
          403
          "session-not-bound"
          "A change through the host needs a bound Vis session, or a new session with a root")
        (and (or (not read?) owner-route?) sid
              (not (and db (host-may-change? db ext-name bound sid))))
        (host-refusal
          403
          "forbidden-session"
          "An extension can change only its session, its subagents and its own sessions")
        :else (exchange frame
                        (cond-> {}
                           owner-route? (assoc :vis.host/owner ext-name :vis.host/session (some-> bound str))
                           (and owner-route? (:worker-scratch bound-session))
                           (assoc :vis.host/worker-scratch (:worker-scratch bound-session))
                           create?
                          (assoc :vis.host/origin
                            (cond-> {"kind" "extension" "extension" ext-name}
                              bound
                              (assoc "session_id" (str bound)))))))]

    (if-let [[operation label show-start?] (get host-activities [method (:path route)])]
      (extension/observe-host-call ext-name operation label show-start? host-failure answer)
      (answer))))

(defn ^:no-doc extension-setting-home-root
  "Capture the root of the registration for calls without a workspace."
  [environment]
  (or (workspace/normalize-root (:workspace/root environment)) (workspace/cwd-root)))

(defn ^:no-doc extension-setting-root
  "Use the live workspace when present, else the root of the registration."
  [home-root]
  (if workspace/*workspace-root* (workspace/cwd-root) home-root))

(defn ^:no-doc resolve-extension-setting
  "Read a setting for the current extension and session. The fallback can be an
   value that an external storage callback read."
  [root project-path label bound-session id default]
  (let [spec
        (toggles/target-toggle-spec root id)

        ;; The door needs no value from external storage, so it calls no `read`.
        rows
        (fn [db target]
          (binding [scoped/*read-external?* false]
            (scoped/settings db target)))

        ;; Only the extension that declares a secret setting reads its value.
        hidden?
        (and (:secret? spec)
             (not= (str (:owner spec)) (str (or (extension/current-extension-id) label))))

        ;; #399: a session or group value that the user set for this session.
        user-choice?
        (fn []
          (let [env
                extension/*current-environment*

                db
                (or (:db-info env) (:db-info bound-session))

                session-id
                (or (:session-id env) (:session-id bound-session))

                target
                (when (and db session-id)
                  (try (scoped/target db "session" (str session-id))
                       (catch clojure.lang.ExceptionInfo _ nil)))]

            (when target
              (some #(and (= id (:id %)) (contains? #{"group" "session"} (:source %)))
                    (rows db target)))))

        ;; #399: an extension of a nested project reads that project's own
        ;; configuration, as a session at that project does. An invocation
        ;; override or a value that the user set for the session still wins.
        nested
        (when (and spec
                   (not (:read-fn spec))
                   ;; A project file sets only the keys that allow the project scope.
                   (contains? (set (:scopes spec)) "project")
                   (not (str/blank? project-path))
                   (not (contains? toggles/*invocation-overrides* id))
                   (not (user-choice?)))
          (let [raw
                (binding [workspace/*workspace-root* (project-root-in root project-path)]
                  (config/load-project-tiers-raw))

                values
                (toggles/with-current-ids (get raw "toggles"))]

            (when (contains? values id) (toggles/wire-value root id (get values id)))))]

    (cond (or (nil? spec) hidden?) default
          ;; #477: `default` is the value that the extension read in its own storage.
          ;; It gets the type of the setting, as in Settings. Else the default applies.
          (:read-fn spec) (get toggles/*invocation-overrides*
                               id
                               (:value (toggles/spec-value spec default) (:default spec)))
          nested (:value nested)
          ;; #380: without a session snapshot, a project extension's setting
          ;; resolves at project scope, as Settings shows it there, vis.yml included.
          (and (not (contains? toggles/*overrides* id))
               (not (identical? spec (toggles/toggle-spec id))))
          (:value (first (filter #(= id (:id %)) (rows nil {:scope "project" :root root}))))
          :else (toggles/value-of root id))))

(defn ^:no-doc open-bus-stream!
  "Open a bounded queue on the extension bus. A worker owns the queue and closes it."
  [subscriber pattern]
  (let [queue (ArrayBlockingQueue. (int (:backlog gateway-contract/bus-limits)))
        id (bus/subscribe! subscriber pattern (fn [signal] (.offer queue signal)))]
    {:id id :owner (:owner subscriber) :queue queue}))

(defn ^:no-doc poll-bus-stream!
  "Read the next signal from an extension bus queue, or nil after millis."
  [{:keys [^ArrayBlockingQueue queue]} millis]
  (.poll queue (long millis) TimeUnit/MILLISECONDS))

(defn- caller-info
  [{:keys [session-id db-info] :as environment}]
  (when-not session-id (throw (ex-info "No session called this tool." {})))
  {:session-id (str session-id)
   :turn (or (:turn-position (loop/read-turn-state environment)) 1)
   :is-child (boolean (when db-info (:parent_id (persistance/db-agent-info db-info session-id))))})

(defn- ask!
  [session-id {:strs [prompt title is_masked is_confirmation timeout_ms]} secrets]
  (when-not (and session-id
                 (string? prompt)
                 (not (str/blank? prompt))
                 (or (nil? title) (string? title))
                 (or (nil? is_masked) (boolean? is_masked))
                 (or (nil? is_confirmation) (boolean? is_confirmation))
                 (not (and is_masked is_confirmation))
                 (or (nil? timeout_ms) (nat-int? timeout_ms)))
    (throw (ex-info "Give a prompt and valid options in a session to ask for input." {})))
  (let [answer
        (view/request! (cond-> {:session-id (str session-id)
                                :title (or (not-empty title)
                                           (if is_confirmation "Confirmation" "Input"))
                                :nodes (if is_confirmation
                                         [{:id "prompt" :type :paragraph :text prompt}]
                                         [{:id "value"
                                           :label prompt
                                           :type (if is_masked :password :plaintext)
                                           :is-required true}])}
                         is_confirmation
                         (assoc :submit-label
                           "Continue" :cancel-label
                           "Stop")

                         (some? timeout_ms)
                         (assoc :timeout-ms timeout_ms)))

        value
        (get-in answer [:values "value"])]

    (if (:is-submitted answer)
      (if is_masked
        (try (if-let [secret (view/reveal-secret value)]
               (do (swap! secrets conj secret) {:status "answered" :value secret})
               {:status "cancelled"})
             (finally (view/forget-secret! value)))
        {:status "answered" :value (if is_confirmation true value)})
      {:status "cancelled"})))

(defn check-secret!
  [secrets data]
  (when (and (seq @secrets)
             (some (fn [value]
                     (and (string? value) (some #(and (seq %) (str/includes? value %)) @secrets)))
                   (tree-seq coll? seq data)))
    (throw (ex-info "A masked answer cannot leave the extension." {}))))

(defn- temp-dir!
  [{:keys [session/scratch jail-policy-fn]} dir]
  (when-not (and scratch jail-policy-fn)
    (throw (ex-info "This session has no writable scratch directory." {:type :vis/unsupported})))
  (locking dir
    (when (= closed @dir) (throw (ex-info "The tool call has ended." {})))
    (or @dir
        (reset! dir (Files/createTempDirectory (.toPath (.getCanonicalFile (io/file scratch)))
                                               "extension-"
                                               (make-array FileAttribute 0))))))

(defn delete-temp!
  [dir]
  (when dir
    ;; Do not follow links made by the tool inside this directory.
    (with-open [tree (Files/walk dir (make-array FileVisitOption 0))]
      (doseq [path (reverse (iterator-seq (.iterator tree)))]
        (Files/deleteIfExists path)))))

(defn- wait-millis
  [seconds]
  (when-not (and (number? seconds) (not (neg? (double seconds))) (Double/isFinite (double seconds)))
    (throw (ex-info "Give a finite, nonnegative shell wait in seconds." {})))
  (long (Math/ceil (* 1000.0 (double seconds)))))

(defn- wait-shell
  [capability ^long timeout-ms]
  (let [started (System/nanoTime)]
    (loop [left timeout-ms]
      (let [{:strs [state value snapshot]}
            (shell/sdk-task-op capability "await" {"timeout_ms" left})
            remaining (- timeout-ms (quot (- (System/nanoTime) started) 1000000))]

        (cond (= "missing" state) (throw (ex-info "This shell is no longer available." {}))
              (and (= "running" state) (pos? remaining)) (recur remaining)
              :else (or value snapshot (shell/sdk-task-op capability "snapshot" {})))))))

(defn cancel-shells!
  [entry pred]
  (let [[before after] (swap-vals! (:shells entry)
                                   (fn [rows]
                                     (into {} (remove (comp pred val)) rows)))]
    (doseq [[key capability] before
            :when (not (contains? after key))]

      (shell/sdk-task-op capability "cancel" {}))))

(defn- owned-shell [entry environment id] (get @(:shells entry) [(:session-id environment) id]))

(defn- absolute-paths?
  [paths]
  (or (nil? paths)
      (and (vector? paths) (every? #(and (string? %) (.isAbsolute (io/file %))) paths))))

(defn- shell-grants
  [environment extension-name paths]
  (if (or (seq paths) (seq (extension/current-extension-grants)))
    (let [protected
          {:home (System/getProperty "user.home") :vis-home (config/config-dir)}

          declared
          (concat (:shell/extension-grants environment) (extension/current-extension-grants))]

      (assoc environment
        :shell/extension-grants
        (into (vec declared)
              (map #(security-policy/extension-grant
                      extension-name
                      {"path" % "mode" "read" "reason" "Run the extension toolchain."}
                      protected))
              paths)))
    environment))

(defn- start-shell!
  [{:keys [shell-origin shells closed? contract] :as entry} environment call [command opts]]
  (let [session
        (:session-id environment)

        timeout-ms
        (wait-millis (get opts "timeout_secs" 0))

        read-write
        (get opts "read_write")

        read-only
        (get opts "read_only")]

    (when-not (and session (:jail-policy-fn environment))
      (throw (ex-info "This session has no shell jail policy." {:type :vis/unsupported})))
    (when-not
      (and (string? command) (map? opts) (absolute-paths? read-write) (absolute-paths? read-only))
      (throw (ex-info "Give a shell command and absolute paths for shell grants." {})))
    (let [env
          (shell-grants (assoc environment :shell-origin shell-origin)
                        (get contract "name")
                        read-only)

          result
          (shell/task-result
            (if-let [policy (:confined-shell-policy entry)]
              (shell/confined-extension-shell env
                                               (cond-> (assoc (select-keys opts ["stdin" "timeout"])
                                                         "command" command)
                                                 (get opts "shell_id") (assoc "id" (get opts "shell_id")))
                                               policy (:worker-scratch entry))
              (shell/jailed-shell env
                                  (cond-> (assoc (select-keys opts ["cwd" "env" "stdin" "timeout"])
                                            "command" command)
                                    (some? (get opts "shell_id"))
                                    (assoc "id" (get opts "shell_id"))

                                    (seq read-write)
                                    (assoc "allow_read_write" read-write)))))

          {:strs [id token snapshot]}
          (get-in result [:result "__vis_shell_task__"])

          shell-id
          (get snapshot "id")

          key
          [session shell-id]

          capability
          {:session session :task-id id :token token :origin shell-origin :id shell-id :call call}]

      (when-not (and (:success? result) id token shell-id)
        (throw (ex-info (or (get-in result [:error :message]) "Cannot start the jailed shell.")
                        {})))
      (swap! shells update
        key
        (fn [prior]
          (if (= token (:token prior)) prior capability)))
      (when (or @closed? (cancellation/cancelled? (:cancel-token environment)) (not @call))
        (cancel-shells! entry #(identical? call (:call %)))
        (throw (InterruptedException. "The extension call ended.")))
      (if (pos? timeout-ms) (wait-shell capability timeout-ms) snapshot))))

(defn- shell-service
  [entry environment call op payload]
  (case op
    "shell"
    (start-shell! entry environment call payload)

    "shell-attach"
    (when-let [capability (owned-shell entry environment payload)]
      (let [row (wait-shell capability 0)]
        (when (= "running" (get row "status")) row)))

    "shell-wait"
    (let [[id seconds] payload]
      (if-let [capability (owned-shell entry environment id)]
        (wait-shell capability (wait-millis seconds))
        (throw (ex-info "This extension does not own that shell." {}))))

    "shell-list"
    (into []
          (comp (filter (fn [[[sid _] _]]
                          (= sid (:session-id environment))))
                (keep (fn [[_ capability]]
                        (try (shell/sdk-task-op capability "snapshot" {})
                             (catch clojure.lang.ExceptionInfo e
                               (when-not (= :bash-not-found (:sdk-error (ex-data e)))
                                 (throw e)))))))
          (sort-by (comp second key) @(:shells entry)))

    ("shell-logs" "shell-send")
    (let [[id opts] payload]
      (if-let [capability (owned-shell entry environment id)]
        (shell/sdk-task-op capability (if (= "shell-logs" op) "logs" "send") opts)
        (throw (ex-info "This extension does not own that shell." {}))))

    "shell-cancel"
    (if-let [capability (owned-shell entry environment payload)]
      (shell/sdk-task-op capability "cancel" {})
      false)))

(def ^:private shell-routes
  #{"/v1/sessions/:sid/bash" "/v1/sessions/:sid/bash/:bash-id"
    "/v1/sessions/:sid/bash/:bash-id/log" "/v1/sessions/:sid/bash/:bash-id/input"
    "/v1/sessions/:sid/bash/:bash-id/stop"})

(defn confined-shell-route [payload]
  (when-let [[route params] (gateway-contract/match-route (get payload "route"))]
    (when (shell-routes (:path route)) [(:path route) params])))

(defn- bash-response [cap value]
  (assoc value "id" (:task-id cap) "name" (:id cap) "session_id" (str (:session cap))))

(defn confined-shell-request!
  "Relay SDK bash routes for this worker's own shell Tasks. Never exchange with the session gateway."
  [entry environment call [path {:keys [sid bash-id]}] payload admit!]
  (let [method (str/upper-case (get payload "method"))
        query (into {} (keep #(let [[k v] (str/split % #"=" 2)] (when v [k v])))
                    (str/split (get payload "query" "") #"&"))
        body (or (get payload "body") (some-> (get payload "body_json") wire/parse-json))
        caps (filter #(= (:session-id environment) (:session %)) (vals @(:shells entry)))
        cap (when bash-id (some #(when (or (= bash-id (:task-id %)) (= bash-id (:id %))) %) caps))
        answer #(bash-response % (shell/sdk-task-op % "snapshot" {}))]
    (cond
      (not= sid (some-> (:session-id environment) str))
      (host-refusal 403 "forbidden-session" "Use the extension's bound session.")

      (and bash-id (nil? cap))
      (host-refusal 404 "bash-not-found" "No such Bash process for this extension.")

      :else
      (case [method path]
        ["POST" "/v1/sessions/:sid/bash"]
        (if-not (document/valid? "gateway" "sdk_bash_request" body)
          (host-refusal 400 "invalid-request" "Give a Bash command and valid options.")
          (let [command (admit! (get body "command"))
                opts (cond-> (select-keys body ["stdin" "timeout"])
                       (get body "id") (assoc "shell_id" (get body "id")))]
            (when (some #(not-empty (get body %)) ["cwd" "env" "allow_read_write"])
              (throw (ex-info "A loose extension shell uses only the worker's approved grants." {})))
            (let [value (start-shell! entry environment call [command opts])
                  cap (owned-shell entry environment (get value "id"))]
              (host-json 200 (bash-response cap value)))))

        ["GET" "/v1/sessions/:sid/bash"]
        (host-json 200 {:bash (mapv answer caps)})

        ["GET" "/v1/sessions/:sid/bash/:bash-id"]
        (host-json 200 (bash-response cap (wait-shell cap (min 30000 (max 0 (or (parse-long (get query "wait_ms" "")) 0))))))

        ["GET" "/v1/sessions/:sid/bash/:bash-id/log"]
        (let [opts (into {} (keep (fn [[arg name]] (when-let [value (parse-long (get query arg ""))]
                                                   [name value])))
                         [["start" "offset"] ["lines" "lines"] ["limit" "limit"]])
              pages (get query "max_pages" "")
              opts (cond-> opts (seq pages) (assoc "max_pages" (when-not (= "all" pages) (parse-long pages))))]
          (host-json 200 (assoc (shell/sdk-task-op cap "logs" opts) "id" (:task-id cap))))

        ["POST" "/v1/sessions/:sid/bash/:bash-id/input"]
        (if (document/valid? "gateway" "sdk_bash_input" body)
          (host-json 200 (assoc (shell/sdk-task-op cap "send" body) "id" (:task-id cap)))
          (host-refusal 400 "invalid-request" "Give valid Bash input."))

        ["POST" "/v1/sessions/:sid/bash/:bash-id/stop"]
        (do (shell/sdk-task-op cap "cancel" {}) (host-json 200 (answer cap)))

        (host-refusal 405 "forbidden-route" "This Bash operation is not available.")))))

(defn- run-process!
  [environment [argv opts]]
  (when-not (:jail-policy-fn environment)
    (throw (ex-info "This session has no shell jail policy." {:type :vis/unsupported})))
  (when-not (and (vector? argv) (seq argv) (every? string? argv) (map? opts))
    (throw (ex-info "Give a command argument vector and an options map." {})))
  (shell/run-argv environment argv (select-keys opts ["dir" "timeout_secs" "env"])))

(defn- speech-query
  [params]
  (when-let [parts (seq (keep (fn [[k v]]
                                (when (some? v)
                                  (str k "=" (URLEncoder/encode (str v) StandardCharsets/UTF_8))))
                              params))]
    (str "?" (str/join "&" parts))))

(defn- upload-attachment!
  [{:keys [session-id]} {:strs [base64 filename media_type]}]
  (when-not session-id (throw (ex-info "Upload an attachment in a session." {})))
  (let [path
        (str "/v1/sessions/" session-id
             "/attachments" (speech-query {"filename" filename "media_type" media_type}))

        data
        (.decode (Base64/getDecoder) ^String base64)

        {:keys [status body]}
        (gateway-client/request! :post path {:body data :as :string :raw-body? true})

        result
        (wire/parse-json body)]

    (when-not (= 201 status)
      (throw (ex-info (or (get-in result ["error" "message"]) "Cannot upload the attachment.") {})))
    result))

(defn- speech-id
  [id]
  (when-not (and (string? id) (not (str/blank? id)) (not (#{"." ".."} id)))
    (throw (ex-info "Give a speech or voice ID." {})))
  (str/replace (URLEncoder/encode ^String id StandardCharsets/UTF_8) "+" "%20"))

(defn- gateway-json-body
  [{:keys [status body]}]
  (let [data (wire/parse-json (if (bytes? body) (String. ^bytes body StandardCharsets/UTF_8) body))]
    (when-not (<= 200 status 299)
      (throw (ex-info (or (get-in data ["error" "message"]) (str "Vis gateway HTTP " status))
                      {:http-status status})))
    data))

(defn- speech-upload
  [{:strs [base64]}]
  (when-not (and (string? base64) (not (empty? base64)))
    (throw (ex-info "Give audio as a base64 string." {})))
  {:body (.decode (Base64/getDecoder) ^String base64)
   :raw-body? true
   :headers {"Content-Type" "audio/wav"}})

(defn- speech-audio
  [{:keys [status body] :as response}]
  (when-not (= 200 status) (gateway-json-body response))
  {:base64 (.encodeToString (Base64/getEncoder) ^bytes body)})

(defn- speech-requester
  [seconds]
  (let [timeout-ms
        (long (wait-millis seconds))

        started
        (System/nanoTime)]

    (fn [method path opts]
      (let [remaining (- timeout-ms (quot (- (System/nanoTime) started) 1000000))]
        (when (not (pos? remaining)) (throw (ex-info "The speech request timed out." {})))
        (gateway-client/request! method path (assoc opts :timeout-ms remaining))))))

(defn- prepare-speech!
  [request path]
  (loop [method :post]
    (let [model (gateway-json-body (request method path {}))]
      (case (get model "status")
        "ready"
        nil

        "failed"
        (throw (ex-info (or (get model "error") "Speech model preparation failed.") {}))

        (do (Thread/sleep 250) (recur :get))))))

(defn- speech-job!
  [request path speak?]
  (try (loop []

         (let [{:strs [error is_done text]} (gateway-json-body (request :get path {}))]
           (cond error (throw (ex-info error {}))
                 (not is_done) (do (Thread/sleep 250) (recur))
                 speak? (speech-audio (request :get (str path "/audio") {:as :bytes}))
                 :else {:text text})))
       (finally (try (gateway-client/request! :delete path {:timeout-ms 1000})
                     (catch Exception _ nil)))))

(defn- speak-or-transcribe!
  [request op {:strs [text voice engine seed] :as payload}]
  (let [speak?
        (= "speak" op)

        base
        (if speak? "/v1/speech" "/v1/voice")

        query
        (speech-query {"engine" engine})

        opts
        (if speak?
          {:as :bytes
           :body (cond-> {:text text}
                   voice
                   (assoc :voice voice)

                   (some? seed)
                   (assoc :seed seed))}
          (speech-upload payload))]

    (prepare-speech! request (str base "/model" (speech-query {"engine" engine "voice_id" voice})))
    (let [response (request :post (str base query) opts)]
      (if (and speak? (= 200 (:status response)))
        (speech-audio response)
        (speech-job! request
                     (str base "/jobs/" (speech-id (get (gateway-json-body response) "id")))
                     speak?)))))

(defn- speech-service
  [[op {:strs [voice_id engine name language transcript timeout] :as payload}]]
  (when-not (map? payload) (throw (ex-info "Give speech options as a map." {})))
  (let [request
        (speech-requester (or timeout 600))

        base
        "/v1/speech/voices"

        query
        (speech-query {"engine" engine})

        voice-path
        #(str base "/" (speech-id voice_id) query)]

    (case op
      ("speak" "transcribe")
      (speak-or-transcribe! request op payload)

      "voices"
      (get (gateway-json-body (request :get (str base query) {})) "voices")

      "add-voice"
      (get (gateway-json-body (request
                          :post
                          (str base
                               (speech-query
                                 {"engine" engine "name" name "lang" language "text" transcript}))
                          (speech-upload payload)))
           "voice")

      "update-voice"
      (let [changes (cond-> (select-keys payload ["name" "language"])
                      (contains? payload "transcript")
                      (assoc "text" transcript))]
        (get (gateway-json-body (request :patch (voice-path) {:body changes})) "voice"))

      "remove-voice"
      (let [response (request :delete (voice-path) {})]
        (and (not= 404 (:status response)) (true? (get (gateway-json-body response) "is_forgotten"))))

      (throw (ex-info "Unknown speech operation." {})))))

(defn end-subscriptions!
  "Close and forget the bus subscriptions that match `owned?`."
  [subscriptions owned?]
  (doseq [{:keys [owner id]} (locking subscriptions
                                (let [streams (filterv owned? (vals @subscriptions))]
                                  (swap! subscriptions #(apply dissoc % (map :id streams)))
                                  streams))]
    (bus/unsubscribe! owner id)))

(defn- bus-stream!
  [owner session {:keys [subscriptions active call-owned-bus?]} call {:strs [op pattern scope id wait_ms]}]
  (case op
    "open"
    (locking subscriptions
      (when (or (= closed @active) (and call-owned-bus? (not @call)))
        (throw (InterruptedException.)))
      (when (>= (count @subscriptions) 64)
        (throw (ex-info "Close a subscription before opening another." {})))
      (let [stream (open-bus-stream! {:owner owner :session session :scope scope} pattern)]
        (swap! subscriptions assoc (:id stream) (cond-> (assoc stream :session session)
                                                 call-owned-bus? (assoc :call call)))
        {:id (:id stream)}))

    ("poll" "close")
    (let [stream (get @subscriptions id)]
      (when-not (and stream (= session (:session stream))
                     (or (nil? (:call stream)) (identical? call (:call stream))))
        (throw (ex-info "This worker and call do not own that subscription in this session." {})))
      (if (= "poll" op)
        {:signal (poll-bus-stream! stream (or wait_ms 0))}
        (do (swap! subscriptions dissoc id) {:is-closed (bus/unsubscribe! owner id)})))))

(defn end-inputs!
  "Stop and forget the input receipts that match `owned?`."
  [inputs owned?]
  (doseq [receipt (locking inputs
                    (let [receipts (filter owned? (vals @inputs))]
                      (swap! inputs #(apply dissoc % (map :id receipts)))
                      receipts))]
    (view/stop-input! receipt)))

(defn- input-service!
  [{:keys [inputs active call-owned-input? input-validators?]} sid call secrets
   {:strs [op id request wait_ms validators validation_id verdict]}]
  (when-not sid (throw (ex-info "Ask for input in a session." {})))
  (case op
    "open"
    (locking inputs
      (when (or (= closed @active) (not @call)) (throw (InterruptedException.)))
      (when (>= (count @inputs) 64)
        (throw (ex-info "Read a finished input request before opening another." {})))
      (when (and validators (not input-validators?))
        (throw (ex-info "The worker did not negotiate input_validators." {:type :vis/unsupported})))
      (when (contains? @inputs (some-> (get request "id") str/trim not-empty))
        (throw (ex-info "Read the previous receipt before reusing this input ID." {})))
      (let [request (assoc request "session_id" (str sid))
            receipt (if validators
                      (view/start-input! request validators
                                         #(when (and secrets (seq %)) (swap! secrets into %)))
                      (view/start-input! request))]
        (swap! inputs assoc (:id receipt) (cond-> (assoc receipt :session sid)
                                          (or call-owned-input? (:input-relay receipt)) (assoc :call call)))
        {:id (:id receipt)}))

    ("poll" "cancel" "validate")
    (let [{:keys [input-relay promise] :as receipt} (get @inputs id)]
      (when-not (and receipt @call (= sid (:session receipt))
                     (or (nil? (:call receipt)) (identical? call (:call receipt))))
        (throw (ex-info "This call does not own that input request." {})))
      (case op
        "cancel" {:is-cancelled (boolean (view/cancel-input! receipt))}
        "validate" (if input-relay
                     (relay/verdict! input-relay validation_id verdict)
                     (throw (ex-info "This input request has no worker validators." {})))
        "poll"
        (let [wait-ms (long (or wait_ms 0))
              result (if input-relay
                       (relay/poll! input-relay promise wait-ms)
                       (when-let [answer (deref promise wait-ms nil)] {:answer answer}))]
          (if-let [answer (:answer result)]
            (do (swap! inputs #(if (identical? receipt (get % id)) (dissoc % id) %))
                (view/answer->wire answer))
            result))))))

(defn- sdk-route!
  [owner environment method route query]
  (gateway-request! owner environment false
                    (cond-> {"method" method "route" route}
                      query (assoc "query" (subs query 1)))))

(defn- sdk-response
  [{:keys [status headers content]}]
  {:status status :headers headers :body (.decode (Base64/getDecoder) ^String content)})

(defn- speech-sdk!
  [owner environment op {:strs [job_id engine prepare voice_id]}]
  (let [[method path]
        (case op
          "speech-events"
          ["GET" (str "/v1/speech/jobs/" (speech-id job_id))]

          "speech-transcription-events"
          ["GET" (str "/v1/voice/jobs/" (speech-id job_id))]

          "speech-model"
          [(if prepare "POST" "GET") "/v1/speech/model"]

          "voice-sample"
          ["GET" (str "/v1/speech/voices/" (speech-id voice_id) "/sample")])

        response
        (sdk-response (sdk-route! owner environment method path (speech-query {"engine" engine})))]

    (if (= "voice-sample" op) (speech-audio response) (gateway-json-body response))))

(defn- list-models!
  [owner environment {:strs [provider is_available]}]
  (let [response
        (sdk-response (sdk-route! owner environment "GET" "/v1/models" nil))

        models
        (get (gateway-json-body response) "models")]

    (when-not (document/valid? "provider" "models" models)
      (throw (ex-info "The gateway returned an invalid model catalog." {})))
    (filterv (fn [model]
               (and (or (nil? provider) (= provider (get model "provider")))
                    (or (nil? is_available) (= is_available (get model "is_available")))))
      models)))

(defn- live-service!
  [{:keys [contract worker closed?]} environment process invoke payload]
  (let [{:strs [on_event is_worker_listener hooks view op]}
        payload

        owner
        (get contract "name")

        sid
        (some-> (:session-id environment)
                str)

        inline-views
        (:inline-views process)]

    (when (or @closed? (not (identical? process @worker)))
      (throw (ex-info "The extension view owner is no longer active." {})))
    (if (= "open" op)
      (do (when (and is_worker_listener (not (:view-events? process)))
            (throw (ex-info "The worker did not negotiate view_events." {:type :vis/unsupported})))
          (when (and is_worker_listener (contains? #{nil "inline"} (get view "placement")))
            (throw (ex-info "A worker listener needs an owned view or app." {})))
          (when (and on_event (not (some #(= on_event (get % "id")) (get contract "app_actions"))))
            (throw (ex-info "Use an app action ID declared by this extension." {})))
          (when (and hooks
                     (not (and (= (get hooks "reload")
                                  (declaration/callback-id "apps" (get view "key")))
                               (some #(= (get % "key") (get view "key")) (get contract "apps")))))
            (throw (ex-info "The reload hook must be the app's declared open callback." {})))
          (when (and (contains? view "session_id") (not= sid (get view "session_id")))
            (throw (ex-info "An extension can open views only in its own session." {}))))
      (let [id (get payload "view_id")]
        (when-not (and (nil? on_event)
                       (string? id)
                       (or (and sid (= sid (get @inline-views id)))
                           (view/owned-live-in? sid owner id)
                           (and sid (view/owned-live-in? nil owner id))))
          (throw (ex-info "The extension does not own this view in the calling session." {})))))
    (try (let [{view-id :view-id opened :view :as result}
               (view/live-envelope!
                 (dissoc payload "on_event" "is_worker_listener")
                 {:extension owner
                  :context process
                  :listener-factory
                  (when (or on_event is_worker_listener)
                    (fn [view-id]
                      (fn listener [event event-sid]
                        (invoke (-> environment
                                    (dissoc :cancel-token)
                                    (assoc :session-id event-sid))
                                (if is_worker_listener
                                  "view_event"
                                  (declaration/callback-id "app_actions" on_event))
                                {"event" (wire/->wire (assoc event :view-id view-id))}
                                (when is_worker_listener
                                  #(view/live-listener-current? view-id process listener))))))})]
           ;; Inline views are not durable extension assets. Grant their engine-issued
           ;; IDs only to the process and session that opened them, including late reads.
           (when
             (and (= "open" op) sid (= sid (:session-id opened)) (= :inline (:placement opened)))
             (swap! inline-views assoc view-id sid))
           result)
         (finally (when (or @closed? (not (identical? process @worker)))
                    (view/close-owned-by! process))))))

(defn dispatch!
  "Run a host service for the supplied caller. The adapter binds the extension context
   and supplies the scope from host state, never from the guest payload. Return a JSON
   value or throw an exception that the adapter can report to the guest."
  [op payload {:keys [entry environment call dir secrets owner session-id context
                       invoke printer background? shell-tool-refusal setting live-options input-validation]}]
  (when secrets
    ;; Validator messages go only to the form validator, which redacts submitted secrets.
    (check-secret! secrets (if (and (= "input-cancel" op) (= "validate" (get payload "op")))
                             (dissoc payload "verdict")
                             payload)))
  (let [{:keys [contract state-dir]} entry
        owner (or owner (get contract "name"))
        sid (or session-id (:session-id environment))]
    (case op
      "setting"
      (if setting
        (let [{:keys [root project-path label]} setting]
          (resolve-extension-setting root project-path label environment
                                     (get payload "id") (get payload "default")))
        (let [id (if (map? payload) (get payload "id") payload)]
          (when-let [setting (some #(when (= id (get % "id")) %) (get contract "settings"))]
            (let [root (extension-setting-root (:setting-home-root entry))
                  spec (some #(when (= id (:id %)) %) (:ext/toggles (:spec entry)))
                  fallback (if (and (:read-fn spec) (map? payload))
                             (:value (toggles/spec-value spec (get payload "default")) (:default spec))
                             (get setting "default"))]
              (resolve-extension-setting root (:ext/project-path (:spec entry)) owner
                                         environment id fallback)))))

      "setting-root"
      (if setting
        (project-root-in (:root setting) (:project-path setting))
        (let [root (extension-setting-root (:setting-home-root entry))]
          (project-root-in root (:ext/project-path (:spec entry)))))

      "live"
      (if live-options
        (do (when (and background?
                       (= "open" (get (try (json/read-json (str payload)) (catch Throwable _ nil)) "op")))
              (throw (ex-info (str "A thread that the extension created cannot open a live view;"
                                   " use an extension callback")
                              {:type :vis/forbidden-route})))
            (view/live-json! payload live-options))
        (live-service! entry environment (:view-owner entry) invoke payload))

      "provider-auth-print"
      (if printer
        (do (printer payload) nil)
        (throw (ex-info "Provider output is only available during sign-in." {})))

      "ui-media"
      (apply guest-ui/media-reply payload)

      "log"
      (let [[level message] payload]
        (tel/log! {:level (get log-levels level :info)
                   :id ::extension-log :data {:extension owner} :msg message})
        nil)

      "contract-problems"
      (let [[name definition value] payload]
        (when-not (re-matches #"[a-z][a-z0-9_-]*" name)
          (throw (ex-info "Unknown contract schema." {})))
        (if-let [errors (document/explain-json name (when-not (= "#" definition) definition) value)]
          (document/explain-lines errors value)
          []))

      "env"
      (when (some #{payload} (get contract "env")) (config/extension-env-value payload))

      "host-env"
      (do (when-not (some #{payload} (get contract "env"))
            (throw (ex-info "Declare the environment name in the extension contract." {})))
          (config/*extension-getenv* payload))

      "hook-env"
      (let [env (callbacks/call-env (cond-> environment
                                      (:worker-scratch entry) (assoc :session/scratch (:worker-scratch entry))))]
        (if entry (or env {}) env))

      ("state-get"
       "state-set"
       "state-delete"
       "state-keys"
       "state-items"
       "state-pop"
       "state-clear"
       "state-update")
      (state! op payload)

      "state-dir"
      (let [dir (.getCanonicalFile (io/file state-dir))]
        (when-not (or (.isDirectory dir) (.mkdirs dir))
          (throw (ex-info "Cannot make the extension state directory." {})))
        (.getPath dir))

      ("attachment-list" "attachment-get" "attachment-read" "attachment-show")
      (attach/attachment-service op payload)

      "attachment-upload"
      (upload-attachment! environment payload)

      "attach"
      (get (attach/attach-source payload (dissoc payload "path" "base64")) "value")

      "caller"
      (caller-info environment)

      "workspace-root"
      (workspace/workspace-root environment)

      "workspace-files"
      (some-> (workspace/workspace-root environment)
              workspace/workspace-files)

      "project-root"
      (some-> (workspace/workspace-root environment)
              (project-root-in (:ext/project-path (:spec entry))))

      "temp-dir"
      (str (temp-dir! (cond-> environment
                        (:worker-scratch entry) (assoc :session/scratch (:worker-scratch entry))
                        (nil? (:session/scratch environment)) (dissoc :session/scratch))
                      dir))

      "ask"
      (ask! (:session-id environment) payload secrets)

      "ask-form"
      (if input-validation
        (let [{:keys [validators-json run]} input-validation]
          (view/request-json! payload validators-json run))
        (do (when-not sid (throw (ex-info "Ask for input in a session." {})))
            (wire/parse-json (view/request-json! (wire/json-str (assoc payload "session_id" (str sid)))))))

      "secret-reveal"
      (when-let [secret (view/reveal-secret payload)]
        (when secrets (swap! secrets conj secret))
        secret)

      "secret-forget"
      (view/forget-secret! payload)

      "tool-call"
      (let [[tool args kwargs] payload]
        (when (and shell-tool-refusal (= "bash" tool))
          (throw (ex-info shell-tool-refusal {})))
        (call-tool! (or context (:calls entry)) tool args kwargs shell-tool-refusal))

      ("shell" "shell-wait" "shell-attach" "shell-cancel" "shell-list" "shell-logs" "shell-send")
      (shell-service entry environment call op payload)

      "process"
      (run-process! environment payload)

      "speech"
      (speech-service payload)

      "activity-publish"
      (extension/publish-activity! payload)

      "context-provider"
      (when-not background? extension/*tool-call-provider*)

      "context-detached"
      (and (not background?) (task/detached?))

      "bus-publish"
      {:delivered (bus/publish-json! {:owner owner :session sid}
                                     (get payload "topic")
                                     (if (contains? payload "data_json")
                                       (get payload "data_json")
                                       (wire/json-str (get payload "data")))
                                     (get payload "scope"))}

      "bus-subscribe"
      (bus-stream! (get contract "name") (:session-id environment) entry call payload)

      "input-cancel"
      (input-service! entry (:session-id environment) call secrets payload)

      "gateway-request"
      (gateway-request! owner (assoc environment :worker-scratch (:worker-scratch entry))
                        background? payload)

      ("speech-events" "speech-transcription-events" "speech-model" "voice-sample")
      (speech-sdk! (get contract "name") environment op payload)

      "model-list"
      (list-models! (get contract "name") environment payload)

      "notify"
      (notify! owner sid payload)

      (if-let [service (get @compatibility-services op)]
        (service payload)
        (throw (ex-info "Unknown Vis extension service." {:error :unknown-service}))))))
