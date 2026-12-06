(ns com.blockether.vis.contract.gateway-test
  "Gateway payload validation and parity with the runtime HTTP surface."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.gateway :as contract]
            com.blockether.vis.internal.gateway.server
            [com.blockether.vis.internal.gateway.state :as state]
            [lazytest.core :refer [defdescribe expect it]]
            [reitit.core :as reitit]))

(defdescribe council-wake-contract-test
  (it "gives each Council wake the same note on the turn wire"
      (let [{:keys [agents turns]}
            (json/read-str (slurp (io/resource "vis-contract/fixtures/council-wake.json"))
                           :key-fn keyword)]
        (doseq [{:keys [council] :as turn} turns]
          (expect (document/valid? "gateway" "turn"
                                   (assoc turn :session_id "lead" :status "completed" :created_at 0)))
          (expect (= (:note council) (state/council-note "lead" agents (dissoc council :note)))
                  (:turn_id turn))
          (doseq [entry (:entries council)]
            (expect (= (:note entry) (state/council-note "lead" agents (dissoc entry :note)))
                    [(:turn_id turn) (:entry_id entry)]))))))

(def ^:private http-methods #{:delete :get :patch :post :put})

(defn- runtime-route-table
  []
  (let [router-var
        (ns-resolve 'com.blockether.vis.internal.gateway.server 'router)

        router-fn
        (var-get router-var)]

    (->> (reitit/routes (router-fn "contract-characterization" []))
         (map (fn [[path data]]
                {:path path :methods (into #{} (filter #(contains? data %) http-methods))}))
         (sort-by :path)
         vec)))

(defdescribe session-create-contract-test
  (it "accepts omitted, null, and explicit launch selections"
      (doseq [body [{}
                    {"group_id" nil "sources" nil "extensions" nil "tools" nil}
                    {"group_id" "a77f6591-9e03-448d-8a7f-787ac0d36447"
                     "sources" ["global" "project" "project"]
                     "extensions" ["sample"]
                     "tools" ["sample.read_*"]}
                    {"sources" [] "extensions" []}
                    {"extensions" [" -sample " " "] "tools" ["-sample.read_*"]}]]
        (expect (document/valid-json? "gateway" "session_create_request" body) body)))
  (it "rejects malformed groups, sources, and selections"
      (doseq [body [{"group_id" "not-an-id"}
                    {"group_id" 1}
                    {"sources" ["unknown"]}
                    {"sources" [nil]}
                    {"extensions" ["sample" "-other"]}
                    {"tools" [" sample.read " " -other.read "]}
                    {"tools" []}
                    {"tools" [" "]}]]
        (expect (not (document/valid-json? "gateway" "session_create_request" body)) body))))

(defdescribe settings-editor-contract-test
             (it "does not advertise raw JSON as a settings editor"
                 (let [editors (get-in (document/schema-document "gateway")
                                       ["$defs" "setting" "properties" "editor" "enum"])]
                   (expect (seq editors))
                   (expect (not-any? #{"json"} editors)))))

(defdescribe
  gateway-contract-test
  (it "keeps the client lease longer than its touch and keepalive periods"
      (let [{:keys [ttl-ms touch-ms keepalive-ms keepalive-timeout-ms]} contract/client-lease]
        (expect (< 0 touch-ms keepalive-ms ttl-ms))
        (expect (< 0 keepalive-timeout-ms keepalive-ms))))
  (it "reads declarations directly from the schema, without a parallel catalog"
      (let [gateway
            (document/schema-document "gateway")

            devices
            (first (filter #(= "/v1/devices" (get % "path")) (get gateway "x-vis-routes")))

            settings
            (first (filter #(= "/v1/settings" (get % "path")) (get gateway "x-vis-routes")))

            events
            (mapv #(get % "const") (get-in gateway ["$defs" "session_event_type" "oneOf"]))]

        (expect (nil? (io/resource "vis-contract/gateway.json")))
        (expect (= "#/$defs/session" (get gateway "$ref")))
        (expect (= {"request" "none" "response" "json" "response_schema" "devices"}
                   (select-keys (get-in devices ["operations" "get"])
                                ["request" "response" "response_schema"])))
        (doseq [{:keys [path operations]} contract/route-table
                [method {:keys [tag]}] operations]
          (expect (#{:observation :mutation} tag) (pr-str [method path])))
        (expect (contract/observation? :post
                                       (contract/operation :post "/v1/sessions/:sid/council/changed")))
        (expect (= {"request" "json" "response" "json" "response_schema" "device_registered"}
                   (select-keys (get-in devices ["operations" "post"])
                                ["request" "response" "response_schema"])))
        (expect (= {"request" "json"
                    "response" "json"
                    "request_schema" "settings_batch"
                    "response_schema" "settings"}
                   (select-keys (get-in settings ["operations" "patch"])
                                ["request" "response" "request_schema" "response_schema"])))
        (expect (= (sort events) events))
        (expect (= "subscription.ready"
                   (get-in gateway ["$defs" "subscription_ready" "properties" "type" "const"])))
        (expect (= #{"build" "min_client" "min_gateway" "protocol" "version"}
                   (set (get-in gateway ["$defs" "handshake" "required"]))))))
  (it "pins every built-in operation path and method from the runtime router"
      (expect (= (mapv (fn [{:keys [path operations]}]
                         {:path path :methods (set (keys operations))})
                       (sort-by :path contract/route-table))
                 (runtime-route-table))))
  (it "declares each request and successful response transport"
      (let [operation (fn [method path]
                        (select-keys (contract/operation method path)
                                     [:request :response :extension :response-schema]))]
        (expect (= {:request :none :response :resource} (operation :get "/docs")))
        (expect (= {:request :none :response :negotiated} (operation :get "/metrics")))
        (expect
          (= {:request :binary :response :json :extension :callback :response-schema :speech_voice}
             (operation :post "/v1/speech/voices")))
        (expect
          (= {:request :json :response :json :extension :callback :response-schema :speech_voice}
             (operation :patch "/v1/speech/voices/:voice-id")))
        (expect
          (= {:request :json :response :json :extension :background :response-schema :voice_job}
             (operation :post "/v1/speech")))
        (expect
          (= {:request :binary :response :json :extension :background :response-schema :voice_job}
             (operation :post "/v1/voice")))
        (expect (= {:request :none :response :empty :extension :callback}
                   (operation :delete "/v1/sessions/:sid")))
        (expect
          (= {:request :json :response :json :extension :background :response-schema :council_entry}
             (operation :post "/v1/sessions/:sid/council/wake")))
        (expect (= {:request :none :response :sse :extension :background} (operation :get "/v1/events")))
        (expect (= {:request :none :response :binary}
                   (operation :get "/v1/sessions/:sid/speech/jobs/:job-id/audio")))))
  (it "matches a request path to one route and its parameters"
      (expect (= ["/v1/sessions/:sid/turns/:tid" {:sid "s1" :tid "t2"}]
                 (update (contract/match-route "/v1/sessions/s1/turns/t2") 0 :path)))
      ;; A literal segment wins over a parameter in the same position.
      (expect (= ["/v1/sessions/actions/search" {}]
                 (update (contract/match-route "/v1/sessions/actions/search") 0 :path)))
      (expect (nil? (contract/match-route "/v1/sessions/s1/unknown")))
      (expect (nil? (contract/match-route nil))))
  (it "owns protocol compatibility without a runtime mirror"
      (expect (every? (set (keys (get-in (document/schema-document "gateway")
                                         ["$defs" "http_headers" "properties"])))
                      ["x-vis-protocol" "x-vis-min-gateway-protocol" "x-vis-client"
                       "x-vis-client-version"]))
      (expect (= {:protocol 3 :min-client 2 :min-gateway 1 :version "1.2.3" :build "abc123def456"}
                 (contract/wire->handshake {"protocol" 3
                                            "min_client" "2"
                                            "min_gateway" 1.0
                                            "version" "1.2.3"
                                            "build" "abc123def456"})))
      (expect (= "client-too-old"
                 (:reason (contract/verdict {:gateway-protocol 2
                                             :gateway-min-client 2
                                             :client-protocol 1
                                             :client-min-gateway 1})))))
  (it "builds handshake and error response envelopes"
      (expect (=
                {:protocol 24 :min-client 24 :min-gateway 24 :version "1.2.3" :build "abc123def456"}
                (contract/handshake {:version "1.2.3" :build "abc123def456"})))
      (expect (= {"error" {"type" "invalid-request" "message" "replacement" "session_id" "s1"}}
                 (contract/error-body :mcp/invalid-request
                                      "original"
                                      {:message "replacement" :session_id "s1"}))))
  (it "owns session, journal and ready envelopes"
      (expect (= {"schema" 1 "seq" 7 "ts" 9 "session_id" "s1" "type" "turn.started" "text" "hello"}
                 (contract/stamp-session-event {"schema" 99 "session_id" "spoofed" "text" "hello"}
                                               "s1" 7
                                               9 "turn.started")))
      (let [event
            {"type" "turn.started"}

            line
            (contract/stamp-journal-line event "producer-1" 42 true)]

        (expect (= "producer-1" (contract/journal-producer line)))
        (expect (= 42 (contract/journal-pid line)))
        (expect (contract/journal-stored? line))
        (expect (= event (contract/strip-journal-metadata line))))
      (expect (= {"type" "subscription.ready"
                  "session_id" "s1"
                  "cursor" 7
                  "audit_after_ms" 300000
                  "current_turn_id" "t1"
                  "is_live" true
                  "server_time_ms" 9
                  "goal" nil}
                 (contract/subscription-ready-event {:session-id "s1"
                                                     :cursor 7
                                                     :current-turn-id "t1"
                                                     :is-live true
                                                     :server-time-ms 9})))))

(defdescribe
  gateway-payload-schema-test
  (it "validates the handshake itself, not a dictionary of its keys"
      (let [handshake (contract/handshake {:version "1.2.3" :build "abc123"})]
        (expect (document/valid? "gateway" "handshake" handshake))
        (expect (not (document/valid? "gateway" "handshake" (dissoc handshake :protocol))))
        (expect (not (document/valid? "gateway" "handshake" (assoc handshake :protocol 99))))))
  (it "validates real error responses and keeps supported error extras"
      (expect (document/valid-json? "gateway"
                                    "error_response"
                                    (contract/error-body :invalid "Bad request" {:detail "extra"})))
      (expect (not (document/valid-json? "gateway" "error_response" {"error" {"type" "invalid"}}))))
  (it "validates decision token counts in error responses"
      ;; #295: token diagnostics are positive integers, never private request text.
      (let [body (contract/error-body :decisions/input-too-long
                                      "Shorten the state."
                                      {:input-tokens 780 :max-input-tokens 512})]
        (expect (document/valid-json? "gateway" "error_response" body))
        (doseq [field ["input_tokens" "max_input_tokens"]
                value [0 -1 1.5 true "private state"]]

          (expect (not (document/valid-json? "gateway"
                                             "error_response"
                                             (assoc-in body ["error" field] value)))))))
  (it "validates the attachment upload IDs in error responses"
      (let [body (contract/error-body :invalid-upload "Attachment upload is unavailable."
                                      {:upload-ids ["upload-1"]})]
        (expect (document/valid-json? "gateway" "error_response" body))
        (doseq [value ["upload-1" [1] [nil]]]
          (expect (not (document/valid-json? "gateway" "error_response"
                                             (assoc-in body ["error" "upload_ids"] value)))))))
  (it "validates stamped events and refuses unknown event names"
      (let [event (contract/stamp-session-event {"text" "hello"} "s1" 7 9 "turn.started")]
        (expect (document/valid-json? "gateway" "session_event" event))
        (expect
          (document/valid-json? "gateway" "session_event" (assoc event "type" "session.deleted")))
        (expect (not (document/valid-json? "gateway" "session_event" (dissoc event "seq"))))
        (expect (not (document/valid-json? "gateway"
                                           "session_event"
                                           (assoc event "type" "unknown.event"))))))
  (it "validates ready frames with nullable goal and turn identity"
      (let [event (contract/subscription-ready-event {:session-id "s1"
                                                      :cursor 0
                                                      :current-turn-id nil
                                                      :is-live false
                                                      :server-time-ms 9
                                                      :goal nil})]
        (expect (document/valid-json? "gateway" "subscription_ready" event))
        (expect (document/valid-json? "gateway" "subscription_ready" (dissoc event "audit_after_ms")))
        (expect (not (document/valid-json? "gateway" "subscription_ready" (assoc event "audit_after_ms" 0))))
        (expect (not (document/valid-json? "gateway" "subscription_ready" (dissoc event "goal"))))
        (expect
          (not (document/valid-json? "gateway" "subscription_ready" (assoc event "cursor" "0"))))))
  (it "keeps the session-group palette closed, ordered and derived from the schema"
      ;; BLO-167: a group carries a palette TOKEN, never a hex colour, so every
      ;; surface can ink it in its own theme.
      (expect (every? contract/session-group-color? contract/session-group-colors))
      (expect (not (contract/session-group-color? "#ff00ff")))
      (expect (not (contract/session-group-color? "SLATE")))
      (expect (not (contract/session-group-color? nil)))))

;; The order that decides whether a running daemon is stale after `vis-agent update`,
;; and which half of a compatible pair is merely out of date.
(defdescribe release-version-ordering-test
             (it "picks a release up only forward"
                 (expect (true? (contract/newer-release? "0.1.40" "0.1.39")))
                 (expect (false? (contract/newer-release? "0.1.39" "0.1.40")))
                 (expect (false? (contract/newer-release? "0.1.40" "0.1.40"))))
             (it "compares segments as numbers, not as text"
                 (expect (true? (contract/newer-release? "0.1.10" "0.1.9")))
                 (expect (true? (contract/newer-release? "0.2.0" "0.1.99"))))
             (it "zero-pads a shorter version instead of ranking it by length"
                 (expect (true? (contract/newer-release? "0.2" "0.1.9")))
                 (expect (false? (contract/newer-release? "0.1" "0.1.0")))
                 (expect (false? (contract/newer-release? "0.1.0" "0.1"))))
             (it "ranks a prerelease with the release it precedes"
                 (expect (true? (contract/newer-release? "0.1.40-rc1" "0.1.39")))
                 (expect (false? (contract/newer-release? "0.1.40" "0.1.40-rc1"))))
             (it "orders nothing a build could not name"
                 (expect (false? (contract/newer-release? "dev" "0.1.39")))
                 (expect (false? (contract/newer-release? "0.1.40" "dev")))
                 (expect (false? (contract/newer-release? "0.1.40" nil)))
                 (expect (false? (contract/newer-release? nil nil)))))

(defn- release-skew-verdict
  "A verdict for two halves that speak the SAME protocol and differ only in release."
  [gateway-version client-version]
  (contract/verdict {:gateway-protocol contract/protocol-version
                     :gateway-min-client contract/minimum-client-protocol
                     :gateway-version gateway-version
                     :client-protocol contract/protocol-version
                     :client-min-gateway contract/minimum-gateway-protocol
                     :client-version client-version
                     :client-name "vis-tui"}))

;; Regression: two halves on DIFFERENT releases of one protocol were simply "ok" -
;; `:upgrade` nil and the copy "Versions match" - so no surface could tell a human
;; that a newer Vis was already installed and running.
(defdescribe compatible-release-skew-test
             (it "names the half that is behind without refusing the pair"
                 (let [v (release-skew-verdict "0.2.22" "0.2.21")]
                   (expect (true? (:is-compatible v)))
                   (expect (= "ok" (:reason v)))
                   (expect (nil? (:upgrade v)))
                   (expect (= "client" (:behind v)))))
             (it "names the gateway when this client is the newer half"
                 (expect (= "gateway" (:behind (release-skew-verdict "0.2.21" "0.2.22")))))
             (it "claims no order where a release carries none"
                 (expect (nil? (:behind (release-skew-verdict "0.2.22" "0.2.22"))))
                 (expect (nil? (:behind (release-skew-verdict "dev" "0.2.22"))))
                 (expect (nil? (:behind (release-skew-verdict "0.2.22" nil))))))

(defn- terminal-result
  "Resolve `event` against a fixed turn `row`; answers the result and every lookup."
  [event row]
  (let [lookups
        (atom [])

        result
        (contract/terminal-turn-result event
                                       "t-fallback"
                                       (fn [session-id turn-id]
                                         (swap! lookups conj [session-id turn-id])
                                         row))]

    [result @lookups]))

(defdescribe
  terminal-turn-result-test
  (it "reads settled content and meta from the turn row, letting event meta win"
      (let [[result lookups] (terminal-result {"type" "turn.completed"
                                               "session_id" "s1"
                                               "turn_id" "t1"
                                               "model" "event"
                                               "provider" nil}
                                              {"content" [{"type" "prose" "markdown" "done"}]
                                               "iteration_count" 3
                                               "model" "row"
                                               "provider" "row-provider"
                                               "status" "completed"})]
        (expect (= [["s1" "t1"]] lookups))
        (expect (= {"content" [{"type" "prose" "markdown" "done"}]
                    "iteration_count" 3
                    "session_turn_id" "t1"
                    "model" "event"
                    "provider" "row-provider"}
                   result))))
  (it "uses the caller's turn id and the event content when the row is missing"
      (let [error-block
            {"type" "error" "message" "Provider stream stalled"}

            [result lookups]
            (terminal-result
              {"type" "turn.failed" "session_id" "s1" "status" "failed" "content" [error-block]}
              nil)]

        (expect (= [["s1" "t-fallback"]] lookups))
        (expect (= {"content" [error-block]
                    "iteration_count" 1
                    "session_turn_id" "t-fallback"
                    "error" "Provider stream stalled"}
                   result))))
  (it "reports suspended and cancelled turns by status"
      (expect (= "needs_input" (get (first (terminal-result {"status" "suspended"} nil)) "status")))
      (expect (= "cancelled" (get (first (terminal-result {"status" "cancelled"} nil)) "status")))
      (expect (= [] (get (first (terminal-result {"status" "cancelled"} nil)) "content")))
      (expect (not (contains? (first (terminal-result {"status" "cancelled"} nil)) "error"))))
  (it "reports deletion without looking up a turn row"
      (expect (= [{"status" "deleted" "session_turn_id" "t1"} []]
                 (terminal-result {"type" "turn.queued.deleted" "turn_id" "t1"} nil))))
  (it "takes a failure message from an error block, then the event, then a default"
      (let [error-of (fn [event row]
                       (get (first (terminal-result event row)) "error"))]
        (expect (= "from block"
                   (error-of {"status" "failed" "error" "from event"}
                             {"content" [{"type" "prose" "markdown" "partial"}
                                         {"type" "error" "message" "from block"}]})))
        (expect (= "from event"
                   (error-of {"status" "failed" "error" "from event"}
                             {"content" [{"type" "prose" "markdown" "partial"}]})))
        (expect (= "turn failed" (error-of {"type" "turn.failed"} nil)))
        (expect (nil? (error-of {"type" "turn.completed" "error" "ignored"} nil))))))

(defdescribe
  team-update-fixture-test
  ;; The TUI and the Companion merge pushed team rows from this fixture. A payload that the
  ;; schema rejects would make them merge rows that the gateway never sends.
  (it "validates each pushed team payload of the shared fixture"
      (let [fixture (json/read-str (slurp (io/resource "vis-contract/fixtures/team-updated.json")))]
        (doseq [event (get fixture "events")]
          (expect (document/valid-json? "gateway" "team_update" event) event))
        (doseq [agent (concat (get fixture "base") (get fixture "merged"))]
          (expect (document/valid-json? "agents" "agent" agent) agent))))
  (it "rejects a team payload without rows, the shape of protocol 20"
      (expect (not (document/valid-json? "gateway" "team_update" {"team" {"active" 1 "total" 1}})))
      (expect (not (document/valid-json? "gateway"
                                         "team_update"
                                         {"team" {"active" 1 "total" 1}
                                          "agents" [{"session_id" "c1"}]})))
      (expect (not (document/valid-json?
                     "gateway"
                     "team_update"
                     {"team" {"active" 1 "total" 1} "agents" [] "changes" [{"status" "running"}]}))
              "A change names its row")
      (expect (not (document/valid-json? "gateway"
                                         "team_change"
                                         {"session_id" "c1" "iterations_used" "three"}))
              "A changed key has the type of the row key")
      (expect (document/valid-json?
                "gateway"
                "team_change"
                {"session_id" "c1" "activity" nil "question" nil "result" "Done."})
              "A key that went away is null"))
  ;; JSON Schema cannot make each property of a referenced object also allow null, so
  ;; `team_change` lists the agent row keys again. A row key without its change key would fail
  ;; each change that names it, or accept any value.
  (it "gives team_change each key of the agent row, of the row type or null"
      (let [row
            (get-in (document/schema-document "agents") ["$defs" "agent"])

            change
            (get-in (document/schema-document "gateway") ["$defs" "team_change"])

            row-ref
            #(str "agents.json#/$defs/agent/properties/" %)]

        (expect (= (set (keys (get row "properties"))) (set (keys (get change "properties")))))
        (expect (= (get row "additionalProperties") (get change "additionalProperties")))
        (expect (= {"$ref" (row-ref "session_id")} (get-in change ["properties" "session_id"]))
                "A change always names its row")
        (doseq [k (disj (set (keys (get row "properties"))) "session_id")]
          (expect (= {"anyOf" [{"$ref" (row-ref k)} {"type" "null"}]}
                     (get-in change ["properties" k]))
                  k)))))

(defdescribe session-event-payload-schema-test
             (it "gives each session event type a payload schema that is not empty"
                 ;; A type without a payload schema leaves its clients with untyped data (#487).
                 (let [defs (get (document/schema-document "gateway") "$defs")]
                   (doseq [type (sort contract/session-event-types)
                           :let [schema-name (get contract/session-event-payloads type)
                                 schema (get defs schema-name)]]

                     (expect (string? schema-name) type)
                     (expect (map? schema) type)
                     (expect (or (contains? schema "$ref")
                                 (false? (get schema "additionalProperties"))
                                 (seq (get schema "required"))
                                 (seq (get schema "allOf")))
                             type)))))
