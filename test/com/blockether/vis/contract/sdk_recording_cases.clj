(ns com.blockether.vis.contract.sdk-recording-cases
  "Request real gateway exchanges using a test store and no outside services."
  (:require
    [com.blockether.vis.internal.gateway.replay-helpers :as replay]
            [clojure.java.io :as io]
    [clojure.string :as str]
    [com.blockether.svar.core :as svar]
    [com.blockether.vis.contract.gateway :as gateway]
    [com.blockether.vis.contract.wire :as wire]
    [com.blockether.vis.internal.activity.event :as activity]
    [com.blockether.vis.internal.attachment.storage :as attachment-storage]
    [com.blockether.vis.internal.automation.runner :as automation-runner]
    [com.blockether.vis.internal.config.core :as config]
    [com.blockether.vis.internal.config.toggles :as toggles]
    [com.blockether.vis.internal.context.loop :as ctx]
    [com.blockether.vis.internal.decisions.assets :as decision-assets]
    [com.blockether.vis.internal.decisions.core :as decisions]
    [com.blockether.vis.internal.decisions.jobs :as decision-jobs]
    [com.blockether.vis.internal.decisions.jobs-test :as jobs-test]
    [com.blockether.vis.internal.decisions.openai-test :as decision-provider]
    [com.blockether.vis.internal.decisions.registry-test :as registry-test]
    [com.blockether.vis.internal.extension.client :as client]
    [com.blockether.vis.internal.extension.core :as extension]
    [com.blockether.vis.internal.extension.registry :as registry]
    [com.blockether.vis.internal.external-opener :as opener]
    [com.blockether.vis.internal.foundation.mcp.client :as mcp-client]
    [com.blockether.vis.internal.foundation.mcp.oauth :as mcp-oauth]
    [com.blockether.vis.internal.gateway.push :as push]
    [com.blockether.vis.internal.gateway.sdk-routes-test :as sdk-routes]
    [com.blockether.vis.internal.gateway.server :as server]
    [com.blockether.vis.internal.gateway.server.fs :as fs]
    [com.blockether.vis.internal.gateway.server.instance :as instance]
    [com.blockether.vis.internal.gateway.state :as state]
    [com.blockether.vis.internal.gateway.transcript-export :as transcript]
    [com.blockether.vis.internal.gateway.voice :as voice]
    [com.blockether.vis.internal.gateway.wiring :as wiring]
    [com.blockether.vis.internal.loop :as loop]
    [com.blockether.vis.internal.loop.environment :as environment]
    [com.blockether.vis.internal.loop.router :as loop-router]
    [com.blockether.vis.internal.persistance.core :as db]
    [com.blockether.vis.internal.persistance.sqlite.core :as sqlite]
    [com.blockether.vis.internal.persistance.sqlite.test-helpers :as store]
    [com.blockether.vis.internal.provider.service :as providers]
    [com.blockether.vis.internal.runtime.maintenance :as maintenance]
    [com.blockether.vis.internal.sandbox.jail :as jail]
    [com.blockether.vis.internal.session.agents :as agents]
    [com.blockether.vis.internal.session.cancellation :as cancellation]
    [com.blockether.vis.internal.session.runtime :as runtime]
    [com.blockether.vis.internal.speech.core :as speech]
    [com.blockether.vis.internal.util :as util]
    [ring.core.protocols :as ring])
  (:import [java.io ByteArrayInputStream ByteArrayOutputStream File]
           [java.nio.charset StandardCharsets]))

(set! *warn-on-reflection* true)

(defn- call
  [app method uri & [body headers]]
  (let [[path query]
        (str/split uri #"\?" 2)

        content-type
        (if (bytes? body) "application/octet-stream" "application/json")

        data
        (when (some? body)
          (if (bytes? body) body (.getBytes ^String (wire/json-str body) StandardCharsets/UTF_8)))

        request
        (cond-> {:request-method method
                 :uri path
                 :query-string query
                 :headers (merge {"x-vis-client-id" "fixture"
                                  "x-vis-protocol" (str gateway/protocol-version)
                                  "x-vis-min-gateway-protocol" (str
                                                                 gateway/minimum-gateway-protocol)}
                                 (when data {"content-type" content-type})
                                 headers)}
          data
          (assoc :body (ByteArrayInputStream. data)))

        response
        (app request)

        out
        (ByteArrayOutputStream.)]

    (ring/write-body-to-stream (:body response) response out)
    (assoc response
      :body (if (str/includes? (get-in response [:headers "Content-Type"] "") "application/json")
              (wire/parse-json (.toString out StandardCharsets/UTF_8))
              (.toByteArray out)))))

(defn- session-traces!
  [app sid]
  (let [base (str "/v1/sessions/" sid)]
    (doseq [suffix ["" "/turns" "/transcript" "/transcript.html" "/transcript.md" "/workspace"
                    "/artifacts" "/inspect?view=index" "/council" "/council/entries"
                    "/council/members" "/council/threads" "/model" "/keybindings" "/views/input"
                    "/views/live" "/events-since" "/context" "/resources" "/resources/logs"
                    "/suggest" "/trajectory.json"]]
      (call app :get (str base suffix)))
    (call app :patch base {"is_favorite" true})
    (call app :patch (str base "/model") {})
    (call app
          :post
          (str base "/attachments?filename=note.txt&media_type=text%2Fplain")
          (.getBytes "Test attachment" StandardCharsets/UTF_8))
    (with-redefs [extension/find-keybinding-fn (constantly (constantly {"status" "ok"}))]
      (call app :post (str base "/keybindings/run") {"extension" "fixture" "key" "a"}))
    (call app :post (str base "/council/changed") {})
    (call app :get (str base "/prompt?runtime=sample"))
    (call app :post (str base "/resources/stop?rid=fixture"))
    (call app :get (str base "/workspace/branches"))
    (doseq [route ["/drain-queue" "/resume-queue" "/queue/send-now"]]
      (call app :post (str base route)))
    (call app
          :post
          (str base "/apps")
          {"owner" "fixture"
           "envelope" {"op" "open"
                       "view" {"title" "Example"
                               "placement" "attachment"
                               "key" "example"
                               "nodes" [{"id" "go" "type" "button" "label" "Go"}]}}})
    (when-let [entry-id (get-in (call app :post (str base "/council/entries") {"content" "Ready."})
                                [:body "entry_id"])]
      (call app :get (str base "/council/entries/" entry-id)))
    (call app :post (str base "/cancel-current") {"idempotency_key" "owner"})
    (when-let [archive (let [{:keys [status body]} (call app :get (str base "/snapshot"))]
                         (when (= 200 status) body))]
      (call app :post "/v1/sessions/actions/import" archive))))

(defn- team-cases!
  [app conn sid tid]
  (let [base
        (str "/v1/sessions/" sid "/agents")

        child
        (store/fork-session-at-turn! conn
                                     sid
                                     {:through-turn-id tid
                                      :agent {:parent_id sid
                                              :leader_id sid
                                              :team_id tid
                                              :task "Check the result."
                                              :status "waiting"
                                              :iteration_budget 4
                                              :spawn_key "sample"
                                              :spawn_fingerprint "sample"}})]

    (call app :get (str base "/" child "/timeline"))
    (with-redefs [loop-router/get-router (constantly {:providers [{:id :demo
                                                                   :models [{:name "small"}]}]})]
      (call app :post (str base "/route") {"provider" "demo" "model" "small"}))))

(defn- answer-child!
  [child request! reply!]
  (let [work (future (request!))]
    (try (loop [left 250]
           (if (contains? @@#'agents/questions child)
             (reply!)
             (if (and (pos? left) (not (realized? work)))
               (do (Thread/sleep 20) (recur (dec left)))
               (throw (ex-info "The child did not open a Council request."
                               {:done (realized? work)})))))
         (when-not (deref work 5000 nil)
           (throw (ex-info "The child did not receive a Council reply." {})))
         (finally (future-cancel work)))))

(defn- agent-controls-on-turn!
  [app conn home sid children]
  (let [base (str "/v1/sessions/" sid "/agents")]
    (when-let [child (get-in (call app :post base {"task" "Check evidence."}) [:body "session_id"])]
      (swap! children conj child)
      (call app :post (str base "/extend") {"session_id" child "iterations" 2})
      (call app
            :post
            (str base "/grant")
            {"session_id" child "files" {"read_only" [(str (io/file home "sample.txt"))]}})
      (let [turn (str (random-uuid))
            path (str "/v1/sessions/" child "/council")
            _ (#'state/update-session!
               child
               (constantly {:current-turn turn
                            :turns {turn {:status "running"
                                          :cancel-token (cancellation/cancellation-token)}}}))
            activation (get-in (call app :get path) [:body "activation_id"])
            env {:db-info conn
                 :session-id child
                 :turn-state-atom (atom {:council {:activation-id activation}})}]

        (answer-child!
          child
          #(agents/ask-budget env 2 "Check evidence." {:reply_timeout_s 10})
          #(call app :post (str base "/deny") {"session_id" child "reason" "Finish this check."}))
        (answer-child! child
                       #(agents/ask env "Which result?" {:reply_timeout_s 10})
                       #(call app
                              :post
                              (str base "/answer")
                              {"session_id" child "text" "Use the first result."}))))
    (when-let [id (get-in (call app :post (str base "/run") {"tasks" [{"task" "Read the result."}]})
                          [:body 0 "session_id"])]
      (swap! children conj id))))

(declare sample-adapter)

(defn- agent-controls!
  [app conn home descriptor]
  (let [sid
        (str (store/store-session! conn
                                   {:channel :api :runtime-id "sample" :title "Recording parent"}))

        project
        (str (:id (db/db-create-project! conn {:name "Sample agents"})))

        base
        (str "/v1/sessions/" sid)

        children
        (atom #{})

        reached
        (promise)

        release
        (promise)

        checkpoint!
        agents/checkpoint!

        enabled?
        toggles/enabled?

        router
        (svar/make-router [{:id :fixture
                            :api-key "test"
                            :base-url "https://fixture.invalid/v1"
                            :models [{:name "sample-model" :context 200000}]}])]

    (db/db-set-session-project! conn sid project)
    (try
      (with-redefs-fn
        {#'toggles/enabled? #(or (contains? #{"council" "subagents"} %) (enabled? %))
         #'db/db-shared-connection! (constantly conn)
         #'config/resolve-db-spec (constantly {:backend :sqlite :datasource (:datasource conn)})
         #'runtime/*adapters* (atom {"sample" (sample-adapter descriptor)})
         #'loop-router/get-router (constantly router)
         #'svar/ask-code! (constantly {:stop-reason :end :content "The check is complete."})
         #'svar/ask! (constantly {:title "Recording parent"})
         #'agents/checkpoint!
         (fn [env messages]
           (checkpoint! env messages)
           (when (= sid (str (:session-id env))) (deliver reached true) (deref release 30000 nil)))
         #'state/deliver-task! (fn [& _])
         #'jail/grant-jail! (fn [& _])}
        (fn []
          (let [response
                (call app :post (str base "/turns") {"request" "Check the result."})

                tid
                (get-in response [:body "turn_id"])]

            (try (when-not (and (= 202 (:status response)) (deref reached 15000 nil))
                   (throw (ex-info
                            "The sample turn did not reach its model checkpoint."
                            {:status (:status response)
                             :failure (some
                                        #(when (= "turn.failed" (get % "type"))
                                           (select-keys % ["error" "content" "activity" "message"]))
                                        (replay/events-since sid 0))
                             :turn (select-keys (:body (call app :get (str base "/turns/" tid)))
                                                ["status" "error" "content"])})))
                 (agent-controls-on-turn! app conn home sid children)
                 (finally (deliver release true)
                          (loop [left 300]
                            (when (and (pos? left) (state/current-turn-id sid))
                              (Thread/sleep 20)
                              (recur (dec left)))))))))
      (finally (loop/close! sid)
               (doseq [id (conj @children sid)]
                 (#'state/drop-session! id))))))

(defn- sample-adapter
  [descriptor]
  (reify
    runtime/SessionRuntime
      (descriptor [_] descriptor)
      (core-section [_ _] "Use the Sample runtime.")
      (prompt-section [_ _ _] "Run the Sample tool.")
      (snapshot [_] {:reason "Test runtime keeps no state."})
      (provider-tool [_]
        {:name "sample"
         :description "Run a sample block."
         :schema {:type "object" :properties {:code {:type "string"}} :required ["code"]}})
      (install! [_ artifact] artifact)
      (start! [_ _] {})
      (eval-block! [_ _ _ _] (throw (ex-info "The sample model does not run blocks." {})))
      (check-source [_ _ _] nil)
      (format-source [_ source] source)
      (capture [_ _] nil)
      (probe [_ _] true)
      (close! [_ _] nil)
      (bind-tools! [_ _ _ _] nil)
      (bind-data! [_ _ _ _] nil)
      (restore! [_ _ _] nil)
      (cancel! [_ _ _] nil)))

(defn- cases!
  [app conn home]
  (let [root
        (.getCanonicalPath ^File home)

        sid
        (store/store-session! conn {:channel :api :title "SDK fixture" :runtime-id "sample"})

        base
        (str "/v1/sessions/" sid)

        tid
        (sqlite/db-store-session-turn! conn
                                       {:parent-session-id sid :user-request "Show the result."})]

    (sqlite/db-update-session-turn! conn
                                    tid
                                    {:status :success
                                     :content [{"type" "prose" "markdown" "Ready."}]})
    (with-redefs [loop/create! (fn [channel opts]
                                 (loop/by-id (store/store-session! conn
                                                                   (assoc opts :channel channel))))]
      (call app :post "/v1/sessions" {"title" "First session" "runtime_id" "sample" "root" root}))
    (call app :get "/healthz")
    (call app :get "/v1/providers/fixture/limits")
    (let [page (call app :get "/v1/sessions?include_empty=true")]
      (when-let [tag (get-in page [:headers "ETag"])]
        (call app :get "/v1/sessions?include_empty=true" nil {"if-none-match" tag})))
    (doseq [path ["/v1/sessions/actions/search?q=fixture" "/v1/runtimes" "/v1/apps" "/v1/models"
                  "/v1/settings" "/v1/settings/machine_name" "/v1/web/brand"]]
      (call app :get path))
    (call app :post "/v1/settings" {"id" "machine_name" "action" "value" "value" "Fixture"})
    (let [spec toggles/toggle-spec]
      (with-redefs [toggles/toggle-spec
                    (fn [id]
                      (if (= id "fixture") {:preview-fn (constantly false)} (spec id)))]
        (call app :post "/v1/settings/fixture/preview" {"slot" "done" "value" "none"})))
    (call app :put "/v1/web/brand" {"name" "Fixture"})
    (call app :get "/v1/web/brand")
    (call app :delete "/v1/web/brand")
    (let [project-id
          (get-in (call app :post "/v1/projects/actions/ensure" {"root" root}) [:body "id"])

          group-id
          (get-in (call app :post "/v1/session-groups" {"project_id" project-id "name" "Example"})
                  [:body "id"])

          group
          (str "/v1/session-groups/" group-id)]

      (call app :get (str "/v1/session-groups?project=" project-id))
      (call app :patch group {"name" "Updated"})
      (call app :put (str base "/group") {"group_id" group-id})
      (with-redefs [loop/env-for (constantly {:runtime-id "sample"
                                              :session-id sid
                                              :workspace/root root
                                              :ctx-atom (ctx/make-ctx-atom sid)})]
        (session-traces! app sid)
        (call app :get (str base "/slashes"))
        (call app :post (str base "/forks") {"through_turn_id" (str tid)}))
      (team-cases! app conn sid tid)
      (call app :get (str base "/turns/" tid))
      (call app :post (str base "/release"))
      (call app :post "/v1/sessions/actions/archive" {"ids" [(str sid)] "dry_run" true})
      (call app :delete group)
      (call app :patch (str "/v1/projects/" project-id) {"name" "Updated"})
      (call app :delete (str "/v1/projects/" project-id "?is_recursive=true")))
    (call app :delete base)
    (call app :get base)))

(defn- wav
  ^bytes []
  (byte-array (concat (map int "RIFF")
                      [38 0 0 0]
                      (map int "WAVEfmt ")
                      [16 0 0 0 1 0 1 0 64 31 0 0 -128 62 0 0 2 0 16 0]
                      (map int "data")
                      [2 0 0 0 0 0])))

(defn- speech-cases!
  [app conn home]
  (let [hold
        (atom nil)

        speaker
        {:id :sample-speech
         :label "Sample speech"
         :voices (constantly [{:id :reed :label "Reed"}])
         :synthesize (fn [_]
                       (when-let [gate @hold]
                         (deref gate 10000 nil))
                       (let [f (File/createTempFile "sound" ".wav" home)]
                         (io/copy (wav) f)
                         {:audio-path (str f) :sample-rate 8000}))
         :import-voice (constantly {:id :clip :label "Clip"})
         :update-voice (constantly {:id :clip :label "New label"})
         :forget-voice (constantly true)
         :voice-sample (fn [_]
                         (let [f (io/file home "sample.wav")]
                           (io/copy (wav) f)
                           {:audio-path (str f) :media-type "audio/wav"}))}

        listener
        {:id :sample-voice :label "Sample voice" :transcribe (constantly "Ready.")}

        sid
        (store/store-session! conn {:channel :api :runtime-id "sample"})

        base
        (str "/v1/sessions/" sid)]

    (with-redefs [speech/engines
                  (fn [direction]
                    [(if (= direction :synthesize) speaker listener)])

                  speech/env-engine-id
                  (constantly nil)]

      (doseq [method [:get :post]]
        (call app method "/v1/speech/model"))
      (call app :get "/v1/voice/model")
      (call app :post "/v1/voice/model")
      (call app :get "/v1/speech/voices")
      (call app :post "/v1/speech/voices?name=Clip" (wav))
      (call app :patch "/v1/speech/voices/clip" {"name" "New label"})
      (call app :get "/v1/speech/voices/clip/sample")
      (call app :delete "/v1/speech/voices/clip")
      (call app :post "/v1/speech" {"text" "Ready."})
      (let [gate (promise)]
        (reset! hold gate)
        (try (when-let [id
                        (get-in
                          (call app :post "/v1/speech" {"text" (apply str (repeat 50 "Pending. "))})
                          [:body "id"])]
               (call app :get (str "/v1/speech/jobs/" id "/audio")))
             (finally (reset! hold nil) (deliver gate true))))
      (let [voice-id
            (get-in (call app :post "/v1/voice" (wav)) [:body "id"])

            speech-id
            (get-in (call app :post "/v1/speech" {"text" (apply str (repeat 50 "Ready. "))})
                    [:body "id"])]

        (doseq [[job-id direction]
                [[voice-id "voice"] [speech-id "speech"]]

                :when job-id]

          (let [path (str "/v1/" direction "/jobs/" job-id)]
            (call app :get (str path "/events"))
            (call app :get (str base (subs path 3) "/events"))
            (call app :get path)
            (call app :get (str base (subs path 3)))))
        (when speech-id (call app :get (str "/v1/speech/jobs/" speech-id "/audio")))
        (when voice-id (call app :delete (str "/v1/voice/jobs/" voice-id)))
        (when speech-id (call app :delete (str "/v1/speech/jobs/" speech-id))))
      (doseq [[method direction payload]
              [[:post "speech" {"text" (apply str (repeat 50 "Ready. "))}] [:post "voice" (wav)]]]
        (when-let [job-id (get-in (call app method (str base "/" direction) payload) [:body "id"])]
          (let [path (str base "/" direction "/jobs/" job-id)]
            (call app :get path)
            (when (= "speech" direction) (call app :get (str path "/audio")))
            (call app :get (str path "/events"))
            (when (= "speech" direction) (call app :get (str path "/audio")))
            (call app :delete path)))))))

(defn- control-cases!
  [app home]
  (call app :get "/openapi.json")
  (call app :get "/docs/assets/search.json")
  (call app :get "/metrics" nil {"accept" "application/json"})
  (call app :get "/v1/proxy")
  (let [catalog (call app :get "/v1/settings")]
    (when-let [revision (get-in catalog [:body "revision"])]
      (call app
            :patch
            "/v1/settings"
            {"scope" "global"
             "revision" revision
             "changes" [{"id" "machine_name" "action" "value" "value" "Fixture"}]})))
  (with-redefs [maintenance/invoke! (constantly {:loaded 0 :failed 0 :scopes []})]
    (call app :post "/v1/extensions/reload" {"scope" "global"}))
  (let [launched (call app :post "/v1/web/launches" nil {"x-vis-gateway-secret" "fixture-no-key"})]
    (when-let [code (get-in launched [:body "code"])]
      (call app :post "/v1/web/launches/redeem" {"code" code})))
  (call app :post "/v1/machines/order" {"machine_ids" ["fixture-peer"]})
  (with-redefs-fn {#'fs/fs-home (constantly (.getCanonicalPath ^File home))}
    #(do (call app
               :post
               "/v1/fs/actions/mkdir"
               {"path" (.getCanonicalPath ^File home) "name" "project"})
         (call app :get "/v1/fs")))
  (push/reload-devices!)
  (try (with-redefs [push/config (constantly {:is-configured false})]
         (let [device-path "/v1/devices"
               fake-id "fixture-device-not-a-token"]

           (call app :post device-path {"token" fake-id "platform" "ios" "label" "Fixture"})
           (call app :get device-path)
           (call app :delete (str device-path "/" fake-id))))
       (finally (push/reload-devices!)))
  (with-redefs [push/any-configured?
                (constantly true)

                push/broadcast!
                (constantly [])

                push/config
                (constantly {:is-configured false})]

    (call app :post "/v1/devices/actions/test"))
  (let [stopped (promise)]
    (with-redefs [server/stop! #(deliver stopped true)]
      (call app :post "/v1/admin/stop")
      (assert (deref stopped 5000 nil)))))

(defn- automation-cases!
  [app]
  (let [base
        "/v1/automations"

        input
        {"name" "Example"
         "triggers" [{"kind" "every" "seconds" 3600} {"kind" "webhook" "signature" "token"}]
         "prompt" "Check the result."
         "target" {"mode" "temporary"}}

        id
        (get-in (call app :post base input) [:body "id"])

        path
        (str base "/" id)]

    (call app :get base)
    (call app :get path)
    (call app :patch path {"name" "Updated"})
    (let [secret (get-in (call app :post (str path "/secrets") {"kind" "webhook"})
                         [:body "secret"])]
      (when secret
        (with-redefs-fn {#'automation-runner/enqueue! (fn [_ _]
                                                        nil)}
          #(call app
                 :post
                 (str "/v1/hooks/" id)
                 (.getBytes "{}" StandardCharsets/UTF_8)
                 {"x-webhook-token" secret}))))
    (call app :post (str path "/secrets") {"kind" "callback"})
    ;; Leave the claimed run in the store rather than launch a model turn.
    (with-redefs-fn {#'automation-runner/enqueue! (fn [_ _]
                                                    nil)}
      #(when-let [run-id (get-in (call app :post (str path "/run")) [:body "id"])] (call
                                                                                     app
                                                                                     :get
                                                                                     (str base
                                                                                          "/runs/"
                                                                                          run-id))))
    (call app :get (str base "/runs"))
    (call app :delete path)))

(defn- provider-cases!
  [app]
  (with-redefs [providers/refresh-models-async! (fn [& _]
                                                  nil)]
    (call app :get "/v1/provider-presets")
    (call app :post "/v1/providers" {"id" "ollama"})
    (call app :get "/v1/providers/ollama/models")
    (call app :get "/v1/providers/ollama/status")
    (call app :patch "/v1/router" {"role" "fallback"})
    (call app :delete "/v1/providers/ollama")))

(defn- mcp-cases!
  [app]
  (let [base
        "/v1/mcp/servers"

        name
        "fixture-echo"

        path
        (str base "/" name)

        spec
        {"transport" "stdio" "command" "false" "enabled" false}]

    (call app :post base {"name" name "server" spec})
    (call app :get base)
    (call app :put path {"server" spec})
    (call app :post (str path "/actions/enable") {"enabled" false})
    (call app :post (str path "/actions/kill"))
    (call app :post (str path "/actions/start"))
    (call app :post (str path "/auth/logout"))
    (with-redefs [mcp-client/connect
                  (fn [& _]
                    :fixture)

                  mcp-client/list-tools
                  (constantly [{"name" "echo" "description" "Return text."}])

                  mcp-client/close
                  (constantly nil)]

      (call app :post (str base "/actions/test") {"name" name "server" spec}))
    (call app :delete path)
    (let [oauth-spec
          {"transport" "streamable_http" "url" "https://fixture.invalid/mcp" "enabled" true}]
      (with-redefs-fn {#'mcp-client/connect (fn [& _]
                                              :fixture)
                       #'mcp-client/list-tools (constantly [])
                       #'mcp-client/close (constantly nil)
                       #'mcp-oauth/auth-context (fn [& _]
                                                  {:state "fixture-state"})
                       #'mcp-oauth/authorize-url (fn [& _]
                                                   {:url "https://fixture.invalid/sign-in"
                                                    :client-id "fixture-client"})
                       #'mcp-oauth/exchange-code! (constantly nil)}
        (fn []
          (call app :post base {"name" name "server" oauth-spec})
          (let [start #(get-in (call app :post (str path "/auth/start") {"callback_mode" "app"})
                               [:body "flow_id"])]
            (when-let [id (start)]
              (call app :post (str path "/auth/poll") {"flow_id" id})
              (call
                app
                :post
                (str path "/auth/complete")
                {"flow_id" id
                 "input"
                 "com.blockether.viscompanion://oauth/callback?state=fixture-state&code=sample"}))
            (when-let [id (start)]
              (call app :post (str path "/auth/cancel") {"flow_id" id})))
          (call app :delete path))))))

(defn- live-voice-cases!
  [app conn]
  (let [sid
        (store/store-session! conn {:channel :api :runtime-id "sample"})

        path
        (str "/v1/sessions/" sid "/voice/live")]

    (with-redefs-fn {#'voice/engine-api (constantly {'capabilities (constantly {:available true})})
                     #'toggles/enabled? (constantly true)}
      #(try (call app :get "/v1/voice/live/capabilities")
            (let [started
                  (call app
                        :post
                        path
                        {"schema" 1
                         "client_id" (str (random-uuid))
                         "language" "en"
                         "privacy" "local_speech"
                         "muted" false})

                  {:strs [voice_session_id ticket media_path]}
                  (:body started)]

              (when voice_session_id
                (call app :get (str path "/" voice_session_id))
                (call app
                      :get
                      media_path
                      nil
                      {"upgrade" "websocket"
                       "connection" "upgrade"
                       "sec-websocket-protocol" (str "vis-voice.v1, vis-ticket." ticket)})
                (call app :delete (str path "/" voice_session_id))))
            (finally (voice/shutdown!))))))

(defn- local-artifact-cases!
  [app conn home]
  (let [root
        (.getCanonicalPath ^File home)

        ws
        (db/db-workspace-insert!
          conn
          {:id (str (random-uuid)) :repo-id "fixture" :root root :state :active})

        sid
        (store/store-session! conn {:channel :api :runtime-id "sample" :workspace-id (:id ws)})

        base
        (str "/v1/sessions/" sid)

        ^File wav-file
        (io/file home "sample.wav")

        _
        (io/copy (wav) wav-file)

        _
        (spit (io/file home "example.txt") "Ready.\n")

        aid
        (str (random-uuid))

        ctx
        (activity/context)

        invocation
        (activity/invocation ctx nil)

        details
        {:operation :write :label "Write example"}]

    (db/db-activity-apply! conn sid aid (activity/start-event ctx invocation details))
    (db/db-activity-apply! conn
                           sid
                           aid
                           (activity/terminal-event ctx
                                                    invocation
                                                    (assoc details
                                                      :outcome :succeeded
                                                      :started-at-ms (System/currentTimeMillis))))
    (call app :get (str base "/activity/" aid))
    (call app :get (str base "/activity/" aid "/export"))
    (call app :get (str base "/workspace/branches"))
    (call app :get (str base "/suggest?q=example"))
    (call app :post (str base "/mcp-apps/rpc") {"server" "fixture-echo" "method" "tools/list"})
    (with-redefs [loop/env-for
                  (constantly {:workspace/root root})

                  opener/open-file-in-editor!
                  (constantly {:status :ok})]

      (call app :get (str base "/fs/file?path=example.txt"))
      (call app :post (str base "/fs/actions/open") {"path" "example.txt"})
      (let [preview (call app :get (str base "/fs/file?path=sample.wav"))]
        (when-let [url (get-in preview [:body "content_url"])]
          (call app :get url))))
    (when-let [view-id (get-in (call app
                                     :post
                                     (str base "/views/live")
                                     {"title" "Example"
                                      "nodes" [{"id" "go" "type" "button" "label" "Go"}]})
                               [:body "view_id"])]
      (call app :get (str base "/views/live/" view-id "/log?node=output"))
      (call app :delete (str base "/views/live/" view-id)))))

(defn- provider-auth-cases!
  [app]
  (let [p
        {:provider/id :fixture
         :provider/label "Fixture"
         :provider/auth-start-fn (constantly {:kind :api-key})
         :provider/auth-complete-fn (fn [_ _]
                                      true)
         :provider/logout-fn (constantly true)
         :provider/consume-reset-credit-fn (constantly {:outcome "nothing_to_reset"})}

        known
        registry/provider-by-id

        path
        "/v1/providers/fixture"]

    (with-redefs [registry/provider-by-id
                  (fn [id]
                    (if (= id :fixture) p (known id)))

                  providers/rebuild-shared-router!
                  (constantly nil)

                  providers/refresh-models-async!
                  (constantly nil)]

      (when-let [id (get-in (call app :post (str path "/auth/start")) [:body "flow_id"])]
        (call app :post (str path "/auth/poll") {"flow_id" id})
        (call app :post (str path "/auth/complete") {"flow_id" id "code" "fixture-input"})
        (call app :post (str path "/auth/cancel") {"flow_id" id}))
      (call app :post (str path "/logout"))
      (call app
            :post
            (str path "/reset-credits/consume")
            {"account_id" "fixture-account" "idempotency_key" "fixture-request"}))))

(defn- decision-cases!
  [app home]
  (with-redefs [decision-assets/models-root
                (constantly (str (io/file home "models")))

                decisions/validate-runtime!
                (constantly nil)]

    (let [^File archive (#'registry-test/fixture! (apply str (repeat 64 "1")))]
      (try (let [data (java.nio.file.Files/readAllBytes (.toPath archive))
                 result (call app
                              :post
                              "/v1/decisions/models"
                              data
                              {"x-content-sha256" (util/sha256-hex data)
                               "content-length" (str (alength data))})]

             (when-let [ref (get-in result [:body "model_ref"])]
               (call app :get (str "/v1/decisions/models/" ref))
               (call app :put "/v1/decisions/aliases/example" {"model_ref" ref})
               (call app :get "/v1/decisions/aliases/example"))
             (call app :get "/v1/decisions/models"))
           (finally (.delete archive)))))
  (#'jobs-test/fixture
   (fn [_ _ _]
     (binding [decision-jobs/*execute!* (fn [_ _ cancelled?]
                                          (while (not (cancelled?)) (Thread/sleep 10)))]
       (when-let [id (get-in (call app :post "/v1/decisions/training/jobs" @#'jobs-test/request)
                             [:body "job_id"])]
         (let [path (str "/v1/decisions/training/jobs/" id)]
           (#'jobs-test/await-status id "running")
           (call app :get path)
           (call app :delete path)
           (assert (= "cancelled" (get (#'jobs-test/await-status id "cancelled") "status"))))))))
  (#'decision-provider/with-openai*
   (constantly [200 @#'decision-provider/openai-answers])
   (fn [_]
     (call app
           :post
           "/v1/systemone"
           {"model" "openai/gpt-6-luna"
            "state" {"item" "broken lamp"}
            "questions" (into {} @#'decision-provider/questions)}))))

(defn- queue-cases!
  [app conn]
  (let [sid
        (store/store-session! conn {:channel :api :runtime-id "sample"})

        tid
        (str (sqlite/db-store-session-turn! conn
                                            {:parent-session-id sid
                                             :user-request "Run the check."}))

        base
        (str "/v1/sessions/" sid "/turns/" tid)

        update!
        (ns-resolve 'com.blockether.vis.internal.gateway.state 'update-session!)

        drop!
        (ns-resolve 'com.blockether.vis.internal.gateway.state 'drop-session!)]

    (try (update! sid
                  (constantly {:turns {tid {:turn_id tid
                                            :session_id (str sid)
                                            :status "queued"
                                            :request "Run the check."
                                            :request_kind "message"
                                            :created_at 1}}}))
         (call app :patch base {"request" "Check the result."})
         (call app :delete base)
         (update! sid
                  (constantly {:current-turn tid
                               :turns {tid {:status "running"
                                            :cancel-token (cancellation/cancellation-token)}}}))
         (call app :post (str base "/cancel"))
         (finally (drop! sid)))))

(defn- attachment-cases!
  [app conn home]
  (let [root
        (.getCanonicalPath ^File home)

        ws
        (db/db-workspace-insert!
          conn
          {:id (str (random-uuid)) :repo-id "fixture" :root root :state :active})

        sid
        (store/store-session! conn {:channel :api :runtime-id "sample" :workspace-id (:id ws)})

        base
        (str "/v1/sessions/" sid)

        encode
        #(.encodeToString (java.util.Base64/getEncoder) ^bytes %)

        page
        {:filename "example.html"
         :media-type "text/html"
         :base64 (encode (.getBytes "<p>Ready.</p>" StandardCharsets/UTF_8))}

        tid
        (sqlite/db-store-session-turn!
          conn
          {:parent-session-id sid :user-request "Read this." :attachments [page]})

        ^File clip
        (io/file home "sample.wav")

        iid
        (store/store-iteration! conn
                                {:session-turn-id tid
                                 :code ""
                                 :attachments [page
                                               {:filename "sample.wav"
                                                :media-type "audio/wav"
                                                :storage-uri (attachment-storage/reference-uri
                                                               (.getPath clip))}]})

        path
        (str base "/iterations/" iid "/attachments")]

    (with-redefs [loop/env-for (constantly {:workspace/root root})]
      (call app :get (str path "/0"))
      (call app :get (str path "/1/link"))
      (call app :put (str path "/0/agent-note") {"text" "Ready."})
      (let [turn-path (str base "/turns/" tid "/attachments")
            id (get-in (call app :get turn-path) [:body "attachments" 0 "id"])]

        (when id (call app :get (str turn-path "/" id)))))))

(defn- callback-cases!
  [app conn]
  (let [sid
        (store/store-session! conn {:channel :api :runtime-id "sample"})

        base
        (str "/v1/sessions/" sid)

        env
        {:extensions (atom [])}

        key
        (environment/cache-key sid)

        lock
        (java.util.concurrent.locks.ReentrantLock.)

        manifest
        (assoc-in @#'sdk-routes/lookup-declaration ["extensions" 0 "kind"] "sample")]

    (with-redefs [environment/cache
                  (atom {key {:lock lock :environment env}})

                  environment/ensure-env!
                  (constantly {:lock lock})]

      (try (call app :put (str base "/client-extensions") manifest)
           (call app :get (str base "/client-calls"))
           (when-let [invoke (some-> (client/extensions-for sid)
                                     first
                                     extension/ext-symbols
                                     first
                                     :ext.symbol/fn)]
             (let [work (future (invoke))]
               (try
                 (when-let [id (loop [left 100]
                                 (let [result (call app :get (str base "/client-calls"))]
                                   (or (get-in result [:body "calls" 0 "id"])
                                       (when (pos? left) (Thread/sleep 10) (recur (dec left))))))]
                   (let [path (str base "/client-calls/" id)]
                     (call app
                           :post
                           (str path "/activity")
                           {"headline" "Read file"
                            "summary" "Ready."
                            "content" [{"type" "text" "text" "The file is ready."}]})
                     (call app :post (str path "/result") {"status" "success" "result" "Ready."})))
                 (finally (future-cancel work)))))
           (finally (call app :delete (str base "/client-extensions")))))))

(defn record!
  [home]
  (let [conn
        (sqlite/db-open! :memory)

        lease
        {:name "fixture" :last-seen-at (System/currentTimeMillis)}

        app
        (#'server/app "" [])

        descriptor
        {:id "sample"
         :display-name "Sample"
         :available true
         :version "1.0.0"
         :language "Sample"
         :guest-protocol 1
         :tool-name "sample"
         :persistence "ephemeral"}]

    (wiring/install!)
    (try
      (with-redefs [loop/db-info
                    (constantly conn)

                    instance/server-state
                    (atom {:token "fixture-no-key" :clients {"fixture" lease}})

                    config/distribution-config
                    (constantly {"runtime" "sample"})

                    transcript/template-file
                    (constantly (io/file "apps/vis-companion/transcript-export.html"))

                    runtime/descriptors
                    (constantly [descriptor])]

        (agent-controls! app conn home descriptor)
        (binding [runtime/*adapters* (atom {"sample" (sample-adapter descriptor)})]
          (cases! app conn home))
        (speech-cases! app conn home)
        (control-cases! app home)
        (automation-cases! app)
        (provider-cases! app)
        (mcp-cases! app)
        (live-voice-cases! app conn)
        (local-artifact-cases! app conn home)
        (provider-auth-cases! app)
        (decision-cases! app home)
        (queue-cases! app conn)
        (attachment-cases! app conn home)
        (callback-cases! app conn)
        (try (call app :post "/v1/admin/drain" {"timeout_ms" 0 "grace_ms" 0})
             (finally (state/end-drain!))))
      (finally (speech/reset-jobs!) (sqlite/db-close! conn)))))
