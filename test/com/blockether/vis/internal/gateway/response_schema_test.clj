(ns com.blockether.vis.internal.gateway.response-schema-test
  "Real gateway answers match the response schema that their route declares (#487)."
  (:require [lazytest.core :refer [defdescribe expect it throws?]]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.gateway :as gateway-contract]
            [com.blockether.vis.contract.openapi :as openapi]
            [com.blockether.vis.contract.wire :as wire]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.internal.config.toggles :as toggles]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.context.prompt :as prompt]
            [com.blockether.vis.internal.gateway.server :as server]
            [com.blockether.vis.internal.gateway.state :as state]
            [com.blockether.vis.internal.gateway.view :as gateway-view]
            [com.blockether.vis.internal.gateway.wiring :as wiring]
            [com.blockether.svar.core :as svar]
            [com.blockether.vis.internal.loop :as lp]
            [com.blockether.vis.internal.loop.environment :as environment]
            [com.blockether.vis.internal.runtime.activation :as activation]
            [com.blockether.vis.internal.runtime.artifact :as artifact]
            [com.blockether.vis.internal.runtime.babashka :as babashka]
            [com.blockether.vis.internal.runtime.python :as python]
            [com.blockether.vis.internal.session.agents :as agents]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [com.blockether.vis.internal.util :as util]
            [com.blockether.vis.internal.python.extensions :as python-extensions]
            [com.blockether.vis.internal.task :as task]
            [com.blockether.vis.internal.persistance.core :as persistance]
            [com.blockether.vis.internal.persistance.sqlite.core :as sqlite]
            [com.blockether.vis.internal.persistance.sqlite.test-helpers :as h]
            [com.blockether.vis.internal.gateway.response-check :as response-check]
            [com.blockether.vis.internal.session.runtime :as session-runtime]
            [reitit.ring :as rr]
            [next.jdbc :as jdbc]
            [ring.middleware.params :as ring-params]
            [ring.core.protocols :as ring-protocols]))

(wiring/install!)

(defn- app
  []
  (rr/ring-handler ((ns-resolve 'com.blockether.vis.internal.gateway.server 'router) "token" [])))

(defn- call
  "Send one request to `handler` and answer its status and parsed JSON body."
  [handler method uri & [body]]
  (let [[path query]
        (str/split uri #"\?" 2)

        response
        (handler (cond-> (ring-params/assoc-query-params
                           {:request-method method :uri path :query-string query}
                           "UTF-8")
                   body
                   (assoc :body
                     (java.io.ByteArrayInputStream. (.getBytes (wire/json-str body) "UTF-8")))))

        out
        (java.io.ByteArrayOutputStream.)]

    (ring-protocols/write-body-to-stream (:body response) response out)
    {:status (:status response)
     :headers (:headers response)
     :body (let [text (.toString out "UTF-8")]
             (when (seq text) (wire/parse-json text)))}))

(defn- declared
  "The response schema name of `method` on the contract `path`."
  [method path]
  (some-> (gateway-contract/operation method path)
          :response-schema
          name))

(defdescribe turn-trace-prefix-response
  (it "excludes the held suffix and returns the full trace for a stale revision"
      (let [store (sqlite/db-open! :memory)]
        (try
          (let [sid (h/store-session! store {:channel :api})
                tid (persistance/db-store-session-turn! store {:parent-session-id sid :user-request "Probe"})
                base (str "/v1/sessions/" sid)
                trace-url (str base "/turns/" tid "/trace")
                handler (app)]
            (dotimes [_ 3]
              (h/store-iteration! store {:session-turn-id tid :code "pass" :assistant-prose (apply str (repeat 1024 "x"))}))
            (persistance/db-update-session-turn! store tid {:status :success})
            (with-redefs [lp/db-info (constantly store)]
              (let [page (:body (call handler :get (str base "/transcript?limit=1&iteration_limit=2")))
                    turn (first (get page "turns"))
                    revision (get turn "trace_revision")
                    at (get turn "iterations_offset")
                    read-prefix (fn [rev] (:body (call handler :get (str trace-url "?before=" at "&trace_revision=" rev))))
                    full (:body (call handler :get trace-url))
                    prefix (read-prefix revision)]
                (expect (document/valid-json? "gateway" "transcript" page))
                (expect (document/valid-json? "gateway" "turn_trace" prefix))
                (expect (= 1 at))
                (expect (seq revision))
                (expect (= revision (get prefix "prefix_revision")))
                (expect (= (get full "iterations") (into (get prefix "iterations") (get turn "iterations"))))
                (expect (< (count (wire/json-str prefix)) (count (wire/json-str full))))
                ;; Retry with the same number of iterations: counts alone cannot validate a prefix.
                (persistance/db-retry-session-turn! store tid {:status :running})
                (dotimes [_ 3]
                  (h/store-iteration! store {:session-turn-id tid :code "pass" :assistant-prose "Replacement"}))
                (persistance/db-update-session-turn! store tid {:status :success})
                (let [new-page (:body (call handler :get (str base "/transcript?limit=1&iteration_limit=2")))
                      replacement (read-prefix revision)
                      full-replacement (:body (call handler :get trace-url))]
                  (expect (document/valid-json? "gateway" "turn_trace" replacement))
                  (expect (= 3 (count (get replacement "iterations"))))
                  (expect (not= full full-replacement))
                  (expect (= full-replacement (dissoc replacement "trace_revision")))
                  (expect (seq (get replacement "trace_revision")))
                  (expect (= (get-in new-page ["turns" 0 "trace_revision"])
                             (get replacement "trace_revision")))
                  (expect (not= revision (get replacement "trace_revision")))))))
          (finally (sqlite/db-close! store))))))

(defdescribe session-inspect-response
  (it "answers the same session view as the extension door"
      (let [store (sqlite/db-open! :memory)]
        (try
          (let [sid (str (h/store-session! store {:channel :api}))
                tid (persistance/db-store-session-turn! store {:parent-session-id sid :user-request "Probe"})
                _ (h/store-iteration! store {:session-turn-id tid :code "print('ready')"
                                             :forms [{:src "print('ready')" :stdout "ready"}]})
                _ (persistance/db-update-session-turn!
                    store tid {:status :success :duration-ms 42 :content [{"type" "prose" "markdown" "Ready"}]})
                env {:session-id sid :db-info store :turn-state-atom (atom {:iteration 2})}
                uri (str "/v1/sessions/" sid "/inspect")
                handler (app)
                read-session (get (python-extensions/host-doors nil "probe" nil) "__vis_host_read_session__")]
            (with-redefs [lp/db-info (constantly store)
                          lp/live-env-for (constantly env)]
              (extension/with-context {:env (assoc env :config/toggles (atom {"introspection" false}))}
                (expect (false? (toggles/enabled? "introspection")))
                (doseq [[query opts] (into [["" {}]
                                            ["?view=index&turn=1&offset=0&limit=3"
                                             {"view" "index" "turn" 1 "offset" 0 "limit" 3}]
                                            ["?view=blocks&turn=1&iteration=1&block=1&limit=3"
                                             {"view" "blocks" "turn" 1 "iteration" 1 "block" 1 "limit" 3}]
                                            ["?search=probe" {"search" "probe"}]
                                             ["?view=diagnosis&turn=1" {"view" "diagnosis" "turn" 1}]
                                             ["?view=usage&turn=1" {"view" "usage" "turn" 1}]
                                             ["?view=full&turn=1" {"view" "full" "turn" 1}]
                                            ["?view=blocks&search=ready&limit=1"
                                             {"view" "blocks" "search" "ready" "limit" 1}]]
                                          (map (fn [view] [(str "?view=" view) {"view" view}]))
                                          ["blocks" "diagnosis" "usage" "council" "events" "full"])]
                  (let [{:keys [status body]} (call handler :get (str uri query))]
                    (expect (= 200 status))
                    (expect (= (get (read-session (assoc opts "target" sid)) "value") body))
                    (expect (document/valid-json? "gateway" "session_inspect" body)))))))
          (finally (sqlite/db-close! store)))))
  (it "answers with the session error for a missing session"
      (let [store (sqlite/db-open! :memory)
            sid (str (random-uuid))]
        (try
          (with-redefs [lp/db-info (constantly store)]
            (let [{:keys [status body]} (call (app) :get (str "/v1/sessions/" sid "/inspect"))]
              (expect (= [404 "session-not-found" sid]
                         [status (get-in body ["error" "type"]) (get-in body ["error" "session_id"])]))))
          (finally (sqlite/db-close! store)))))
  (it "rejects unsupported and malformed selectors"
      (let [store (sqlite/db-open! :memory)]
        (try
          (let [sid (h/store-session! store {:channel :api})
                uri (str "/v1/sessions/" sid "/inspect?")
                handler (app)]
            (with-redefs [lp/db-info (constantly store)]
              (doseq [query ["view=unknown" "view=" "view=index&block=1" "turn=foo" "search=" "view=usage&search=probe"]]
                (let [{:keys [status body]} (call handler :get (str uri query))]
                  (expect (= [400 "invalid-request"] [status (get-in body ["error" "type"])]))))))
          (finally (sqlite/db-close! store))))))

(defdescribe task-polling-response
  (it "snapshots running Tasks, then replays their settlement once"
      (let [store (sqlite/db-open! :memory)
            sid (str (h/store-session! store {:channel :api}))
            uri (str "/v1/sessions/" sid "/events-since?tasks=true&cursor=")
            handler (app)]
        (try
          (with-redefs [lp/db-info (constantly store)]
            (let [{:keys [row complete!]} (task/start-manual! sid {:name "watch"} (fn [_]))
                  initial (call handler :get (str uri -1))
                  cursor (get-in initial [:body "cursor"])]
              (expect (= 200 (:status initial)))
              (expect (document/valid-json? "gateway" (declared :get "/v1/sessions/:sid/events-since") (:body initial)))
              (expect (= [(:id row)] (mapv #(get % "id") (get-in initial [:body "events" 0 "tasks"]))))
              (complete! (constantly {:state :done :value "ready"}))
              (task/at-publication-cursor sid #(state/current-seq sid))
              (let [after (call handler :get (str uri cursor))
                    events (get-in after [:body "events"])]
                (expect (= 200 (:status after)))
                (expect (= [["task.ended" (:id row) "done"]]
                           (mapv (fn [event] [(get event "type") (get-in event ["task" "id"])
                                              (get-in event ["task" "state"])]) events)))
                (expect (= [] (get-in (call handler :get (str uri (get-in after [:body "cursor"])))
                                      [:body "events"]))))))
          (finally (task/sweep! sid :session-close) (sqlite/db-close! store))))))

(defdescribe every-json-route-declares-a-response-schema
             (it "names a gateway schema for each JSON response"
                 (doseq [{:keys [path operations]}
                         gateway-contract/route-table

                         [method {:keys [response response-schema]}]
                         operations

                         :when (= :json response)]

                   (expect (some? response-schema) (pr-str [method path]))
                   (expect (some? (get-in (document/schema-document "gateway")
                                          ["$defs" (name response-schema)]))
                           (pr-str [method path response-schema])))))

(def ^:private open-answers
  "The places in the JSON answers whose schema does not list fields, each with its
   reason. A place is a schema name and a path: `.field`, `[]` for array items and
   `|n` for a `oneOf`, `anyOf` or `allOf` branch. This map can only get smaller: the
   test fails when an entry has fields or when a new open place comes."
  {"activity_page" "The page shape comes from the activity history store. It is not mapped yet."
   "app_door_answer|0" "Ordinary app door answers vary with the live operation in the envelope."
   "app_list.views[]" "An extension declares the view fields."
   "app_view|0.view" "An extension declares the view fields."
   "client_calls.calls[].kwargs"
   "The arguments of a client extension call. The client extension declares them."
   "decision_answer.answers" "The keys are the question names that the caller sends."
   "decision_answer.usage" "The decision model runtime reports this usage. It is not mapped yet."
   "device_registered.device" "The device record of the push relay. It is not mapped yet."
   "device_registered.push" "The push transport status. It is not mapped yet."
   "device_test.results[]" "The push relay sends one result for each device. It is not mapped yet."
   "devices.devices[]" "The device record of the push relay. It is not mapped yet."
   "devices.push"
   "The push transport status has one entry for each transport. It is not mapped yet."
   "mcp_app_rpc_answer|0.result" "The raw MCP result. The MCP method of the request defines its fields."
   "models_catalog.models[]" "Each provider adds its own model fields."
   "openapi_document.info" "The OpenAPI Info object. The OpenAPI 3.1 schema defines it."
   "openapi_document.paths" "The OpenAPI Paths object. The OpenAPI 3.1 schema defines it."
   "provider_presets.presets[]" "Each provider preset adds its own fields."
   "router_fleet.providers[]" "Each provider adds its own fields to its router entry."
   "bus_signal.data" "Signal data uses the JSON shape that its publisher supplies."
   "sdk_state_entries.value" "Each key of the owner maps to its stored JSON value."
   "sdk_state_entry.value" "State values use the JSON shape that the caller supplies."
   "sdk_value.value" "State values use the JSON shape that the caller supplies."
   "session_artifacts.artifacts[]" "Each tool writes its own artifact fields."
   "session_context" "The session mirror that the model sees. Extensions add open keys."
   "session_inspect.turn.council" "The inspection view keeps the saved Council request fields."
   "session_inspect.current_turn|0.council" "The full view keeps the saved Council request fields."
   "session_inspect.transcript.turns[]" "The inspection view keeps the saved model transcript fields."
   "session_inspect.diagnosis" "The inspection view keeps the diagnostic report."
   "session_inspect.usage" "The inspection view keeps the usage report."
   "session_inspect.council.entries[]" "The inspection view keeps the saved and live Council entry fields."
   "session_inspect.events[]" "The fields depend on the type of event."
   "session_inspect.turn_retries.*[]" "The inspection view keeps the saved retry state fields."
   "session_inspect.session_forks[]" "The inspection view keeps the saved fork state fields."
   "session_resources.resources[]" "Each extension declares its own resource fields."
   "session_suggestions[]" "Each extension declares its own suggestion fields."
   "session_workspace.workspace.git"
   "The git status has different fields for a repository and for a folder. It is not mapped yet."
   "setting.editor_options" "Each setting editor declares its own options."
   "setting.own_value" "A setting value has the type of its setting."
   "setting_value" "A setting value has the type of its setting."
   "settings.lineage[]" "Each configuration layer adds its own fields."
   "speech_voice.voice" "Each speech engine declares its own voice fields."
   "transcript.turns[].iterations[]" "The iteration row comes from the store. It is not mapped yet."
   "turn.content[]"
   "The content blocks have one shape for each block type. They are not mapped yet."
   "turn_attachments.attachments[]" "Each attachment kind adds its own fields."
   "turn_trace.iterations[]" "The trace row comes from the store. It is not mapped yet."
   "view_requests.requests[]" "An extension declares the request fields."})

(def ^:private shape-keys
  "Keys that give a schema a shape other than an object with listed fields."
  ["$ref" "oneOf" "anyOf" "allOf" "enum" "const" "items" "prefixItems"])

(defn- open-schema?
  "True when `schema` accepts any object: `{}`, `true`, or an object type without
   listed fields. An empty `properties` without `additionalProperties: false` is open."
  [schema]
  (or (true? schema)
      (= {} schema)
      (and (map? schema)
           (not-any? #(contains? schema %) shape-keys)
           (let [types
                 (get schema "type")

                 types
                 (if (sequential? types) (set types) #{types})

                 extra
                 (get schema "additionalProperties")]

             (and (or (contains? types nil) (contains? types "object"))
                  (empty? (get schema "properties"))
                  (not (false? extra))
                  (not (and (map? extra) (seq extra))))))))

(defn- all-optional?
  "True when `schema` lists fields but requires none and allows other fields."
  [schema]
  (and (map? schema)
       (seq (get schema "properties"))
       (empty? (get schema "required"))
       (not (false? (get schema "additionalProperties")))))

(defn- constraint-only?
  "True when `schema` only adds a `required` or `not` rule to its parent shape."
  [schema]
  (and (map? schema)
       (every? #{"required" "not" "description" "title"} (keys schema))
       (some #(contains? schema %) ["required" "not"])))

(defn- loose-places
  "The `[kind place]` pairs of the open and all-optional schemas under `schema`.
   Each local `$ref` is followed once, and named by its schema name."
  [defs schema place seen]
  (cond (true? schema) [[:open place]]
        (or (not (map? schema)) (constraint-only? schema)) []
        (str/starts-with? (str (get schema "$ref")) "#/$defs/")
        (let [ref-name (subs (get schema "$ref") (count "#/$defs/"))]
          (if (contains? @seen ref-name)
            []
            (do (swap! seen conj ref-name) (loose-places defs (get defs ref-name) ref-name seen))))
        :else (concat
                (cond (open-schema? schema) [[:open place]]
                      (all-optional? schema) [[:optional place]])
                (mapcat (fn [[k v]]
                          (loose-places defs v (str place "." k) seen))
                        (get schema "properties"))
                (when (or (map? (get schema "items")) (true? (get schema "items")))
                  (loose-places defs (get schema "items") (str place "[]") seen))
                (when (map? (get schema "additionalProperties"))
                  (loose-places defs (get schema "additionalProperties") (str place ".*") seen))
                (mapcat (fn [k]
                          (apply concat
                            (map-indexed (fn [i v]
                                           (loose-places defs v (str place "|" i) seen))
                                         (get schema k))))
                        ["oneOf" "anyOf" "allOf"]))))

(defn- answer-loose-places
  [defs]
  (let [names
        (set (for [{:keys [operations]}
                   gateway-contract/route-table

                   [_ {:keys [response-schema]}]
                   operations

                   :when response-schema]

               (name response-schema)))

        seen
        (atom names)]

    (set (mapcat #(loose-places defs (get defs %) % seen) (sort names)))))

(defdescribe
  every-response-schema-lists-its-fields
  (it "lists fields for each JSON answer and its nested objects, except the shrinking allowlist"
      (let [defs
            (get (document/schema-document "gateway") "$defs")

            places
            (answer-loose-places defs)]

        (expect (= (set (keys open-answers)) (set (map second places)))
                (pr-str (sort (map second places))))
        (expect (empty? (filter (comp #{:optional} first) places))
                (pr-str (filter (comp #{:optional} first) places)))))
  (it "treats an empty field list and an all-optional object as loose"
      (let [defs
            {"empty" {"type" "object" "properties" {}}
             "closed" {"type" "object" "properties" {} "additionalProperties" false}
             "optional" {"type" "object" "properties" {"a" {"type" "string"}} "required" []}
             "nested" {"type" "object"
                       "properties" {"inner" {"type" ["object" "null"]}}
                       "required" ["inner"]}}

            places
            #(set (loose-places defs (get defs %) % (atom #{})))]

        (expect (= #{[:open "empty"]} (places "empty")))
        (expect (empty? (places "closed")))
        (expect (= #{[:optional "optional"]} (places "optional")))
        (expect (= #{[:open "nested.inner"]} (places "nested"))))))

(defdescribe
  real-answers-match-their-response-schema
  (it
    "validates the answers of the session, turn, project and group routes"
    (let [store (sqlite/db-open! :memory)]
      (try
        (let [sid (str (h/store-session! store {:channel :api}))
              tid (str (persistance/db-store-session-turn! store
                                                           {:parent-session-id sid
                                                            :user-request "ship it"}))
              _ (persistance/db-update-session-turn!
                  store
                  tid
                  {:status :success :content [{"type" "prose" "markdown" "shipped"}]})
              handler (app)
              root (str (System/getProperty "java.io.tmpdir"))
              checked (atom [])
              check! (fn [method path uri & [body]]
                       (let [{:keys [status headers body]} (call handler method uri body)
                             schema (declared method path)
                             template (str/replace path #":([^/]+)" "{$1}")
                             operation (get-in (openapi/document) ["paths" template (name method)])
                             response (get-in operation ["responses" (str status)])
                             queries (into #{} (keep #(when (= "query" (get % "in"))
                                                        (get % "name")))
                                           (get operation "parameters"))]

                         (expect (<= 200 status 299) (pr-str [method uri status body]))
                         (expect (some? response) (pr-str [method uri status]))
                         (expect (contains? (get response "content")
                                            (some-> (get (update-keys headers str/lower-case) "content-type")
                                                    (str/split #";")
                                                    first))
                                 (pr-str [method uri headers]))
                         (when-let [q (second (str/split uri #"\?" 2))]
                           (doseq [key (map #(first (str/split % #"=" 2)) (str/split q #"&"))]
                             (expect (contains? queries key) (pr-str [method uri key]))))
                         (when (<= 200 status 299)
                           (swap! checked conj [method path])
                           (expect (document/valid-json? "gateway" schema body)
                                   (pr-str [method path (document/explain "gateway" schema body)])))
                         body))]

          (with-redefs [lp/db-info (constantly store)]
            (check! :post "/v1/sessions" "/v1/sessions")
            (doseq [[path suffix]
                    [["/v1/sessions/:sid/turns" "/turns"]
                     ["/v1/sessions/:sid/turns/:tid" (str "/turns/" tid)]
                     ["/v1/sessions/:sid/turns/:tid/attachments" (str "/turns/" tid "/attachments")]
                     ["/v1/sessions/:sid/turns/:tid/trace" (str "/turns/" tid "/trace")]
                     ["/v1/sessions/:sid/transcript" "/transcript"]
                     ["/v1/sessions/:sid/inspect" "/inspect?view=index&limit=1"]
                     ["/v1/sessions/:sid/forks" "/forks"] ["/v1/sessions/:sid/usage" "/usage"]
                     ["/v1/sessions/:sid/seq" "/seq"]
                     ["/v1/sessions/:sid/events-since" "/events-since"]
                     ["/v1/sessions/:sid/alert" "/alert"]
                     ["/v1/sessions/:sid/artifacts" "/artifacts"]
                     ["/v1/sessions/:sid/model" "/model"] ["/v1/sessions/:sid/slashes" "/slashes"]
                     ["/v1/sessions/:sid/workspace" "/workspace"]
                     ["/v1/sessions/:sid/council" "/council"]
                     ["/v1/sessions/:sid/council/entries" "/council/entries"]
                     ["/v1/sessions/:sid/council/threads" "/council/threads"]
                     ["/v1/sessions/:sid/council/members" "/council/members"]
                     ["/v1/sessions/:sid/views/input" "/views/input"]
                     ["/v1/sessions/:sid/views/live" "/views/live"]]]
              (check! :get path (str "/v1/sessions/" sid suffix)))
            (with-redefs [state/turn-attachment (constantly {"id" "a1"})]
              (check! :get
                      "/v1/sessions/:sid/turns/:tid/attachments/:aid/link"
                      (str "/v1/sessions/" sid "/turns/" tid "/attachments/a1/link")))
            ;; A session with no turns has no usage rollup yet: `usage` is null.
            (let [empty-sid (str (h/store-session! store {:channel :api}))]
              (check! :get "/v1/sessions/:sid/usage" (str "/v1/sessions/" empty-sid "/usage")))
            (doseq [path ["/v1/runtimes" "/v1/capabilities" "/v1/projects" "/v1/projects/overview" "/v1/apps"
                          "/v1/models" "/v1/router" "/v1/sessions/actions/search"]]
              (check! :get path path))
            (check! :post
                    "/v1/sessions/:sid/queue/send-now"
                    (str "/v1/sessions/" sid "/queue/send-now")
                    {})
            (check! :put "/v1/sessions/:sid/read" (str "/v1/sessions/" sid "/read") {})
            (check! :post
                    "/v1/sessions/:sid/council/changed"
                    (str "/v1/sessions/" sid "/council/changed")
                    {})
            (let [project (check! :post "/v1/projects"
                                  "/v1/projects" {:name "Probe" :workspace_root root})
                  pid (get project "id")
                  group (check! :post "/v1/session-groups"
                                "/v1/session-groups" {:project_id pid :name "G"})]

              (check! :get "/v1/projects/:pid" (str "/v1/projects/" pid))
              (check! :get "/v1/session-groups" (str "/v1/session-groups?project=" pid))
              (check! :patch
                      "/v1/session-groups/:gid"
                      (str "/v1/session-groups/" (get group "id"))
                      {:name "G2"})
              (check! :put
                      "/v1/sessions/:sid/group"
                      (str "/v1/sessions/" sid "/group")
                      {:group_id (get group "id")})
              (let [ungrouped (check! :put "/v1/sessions/:sid/group"
                                      (str "/v1/sessions/" sid "/group"))]
                (expect (nil? (get ungrouped "group_id"))))
              (check! :delete
                      "/v1/session-groups/:gid"
                      (str "/v1/session-groups/" (get group "id")))))
          (expect (<= 35 (count @checked)) (pr-str @checked)))
        (finally (sqlite/db-close! store))))))

(defdescribe
  declared-turn-submit-variants
  (it "describes the real accepted and idempotent reply statuses"
      (let [sid (str (random-uuid))
            uri (str "/v1/sessions/" sid "/turns")
            handler (app)
            responses (get-in (openapi/document)
                              ["paths" "/v1/sessions/{sid}/turns" "post" "responses"])
            turn (get-in (wire/parse-json (slurp (io/resource
                                                  "vis-contract/fixtures/gateway-answers.json")))
                         ["answers" "GET /v1/sessions/:sid/turns/:tid"])
            idempotent? (atom false)]
        (with-redefs [state/session-archived? (constantly false)
                      state/submit-turn! (fn [_ _] {:turn turn :idempotent? @idempotent?})]
          (doseq [retry? [false true]]
            (reset! idempotent? retry?)
            (let [{:keys [status body]} (call handler :post uri {:request "Probe"})]
              (expect (= turn body))
              (expect (= (if retry? 200 202) status))
              (expect (contains? (get-in responses [(str status) "content"]) "application/json"))))))))

(defdescribe capabilities-feature-response-test
  (it "validates the live feature reports and rejects invalid fields"
      (let [{:keys [status body]} (call (app) :get "/v1/capabilities")]
        (expect (= 200 status))
        (expect (document/valid-json? "gateway" "capabilities" body)
                (pr-str (document/explain "gateway" "capabilities" body)))
        (doseq [[feature field] [["voice" "enabled"] ["speech" "is_enabled"] ["push" "provider"]]]
          (expect (not (document/valid-json? "gateway" "capabilities"
                                              (assoc-in body ["features" feature field] 1)))
                  (str feature "." field))))))

(defn- capabilities-handler
  "A router that answers GET /v1/capabilities with `body`, checked by the hook."
  [body]
  (response-check/checked #(rr/ring-handler
                             (rr/router [["/v1/capabilities"
                                          {:get (fn [_]
                                                  {:status 200
                                                   :headers {"Content-Type" "application/json"}
                                                   :body (wire/json-str body)})}]]))))

(defdescribe
  response-check-refuses-a-changed-answer
  (it "passes a matching answer and refuses one without a required field"
      (let [good (get-in (wire/parse-json (slurp (io/resource
                                                   "vis-contract/fixtures/gateway-answers.json")))
                         ["answers" "GET /v1/capabilities"])]
        (expect (= 200 (:status (call (capabilities-handler good) :get "/v1/capabilities"))))
        (expect (throws?
                  clojure.lang.ExceptionInfo
                  #(call (capabilities-handler (dissoc good "version")) :get "/v1/capabilities")))
        (expect (throws? clojure.lang.ExceptionInfo
                         #(call (capabilities-handler (-> good
                                                          (dissoc "version")
                                                          (assoc "release" "1.0.0")))
                                :get
                                "/v1/capabilities"))))))


(defdescribe negotiated-and-domain-responses
  (it "requires authentication for readiness and brand writes but not brand reads"
      (let [wrap-auth (ns-resolve 'com.blockether.vis.internal.gateway.server 'wrap-auth)
            handler (wrap-auth (constantly {:status 204}) "token" [])]
        (with-redefs [server/auth-required? (constantly true)]
          (expect (= 401 (:status (call handler :get "/readyz"))))
          (expect (= 204 (:status (call handler :get "/v1/web/brand"))))
          (expect (= 401 (:status (call handler :put "/v1/web/brand")))))))
  (it "describes the version refusal sent before the protected route runs"
      (let [wrap-protocol (ns-resolve 'com.blockether.vis.internal.gateway.server 'wrap-protocol)
            handler (wrap-protocol (app) [])
            {:keys [status body]} (call handler :get "/v1/models")]
        (expect (= 426 status))
        (expect (get-in (openapi/document) ["paths" "/v1/models" "get" "responses" "426"]))
        (expect (document/valid-json? "gateway" "incompatible_protocol" body)
                (pr-str body))))
  (it "returns typed refusals for idle and already settled turns"
      (let [sid (str (random-uuid))
            tid (str (random-uuid))
            route (str "/v1/sessions/" sid)
            handler (app)]
        (with-redefs [state/soul (constantly {"id" sid})
                      state/cancel-current-turn! (constantly {:error :no-running-turn})
                      state/cancel-turn! (constantly {:error :not-running :status "completed"})]
          (doseq [[result reason] [[(call handler :post (str route "/cancel-current")
                                          {"idempotency_key" "owner"}) "no_running_turn"]
                                  [(call handler :post (str route "/turns/" tid "/cancel")) "not_running"]]]
            (expect (= 200 (:status result)))
            (expect (= {"accepted" false "reason" reason}
                       (select-keys (:body result) ["accepted" "reason"])))
            (expect (document/valid-json? "gateway" "turn_cancel_refusal" (:body result)))))))
  (it "returns a stale View action as a domain result"
      (let [sid (str (random-uuid))
            vid (str (random-uuid))
            handler (app)]
        (with-redefs [gateway-view/view-of (constantly {:id vid})
                      gateway-view/action! (constantly {:is-accepted false
                                                       :reason "stale_revision"
                                                       :revision "new" :seq 5})]
          (let [{:keys [status body]}
                (call handler :post (str "/v1/sessions/" sid "/views/" vid "/actions")
                      {"action" "submit" "revision" "old"})]
            (expect (= 200 status))
            (expect (= "stale_revision" (get body "reason")))
            (expect (document/valid-json? "gateway" "view_outcome" body))
            (expect (= 5 (get body "seq")))
            (doseq [invalid [(assoc body "seq" "wrong")
                             (assoc body "reason" "free-form text")
                             (assoc body "is_accepted" true)
                             (dissoc body "reason")]]
              (expect (not (document/valid-json? "gateway" "view_outcome" invalid)))))))))

(defdescribe
  session-runtime-contract-test
  (it "serves the runtime catalog with the negotiated capability"
      (let [handler (app)
            {:keys [status body]} (call handler :get "/v1/runtimes")
            fixture (get-in (wire/parse-json (slurp (io/resource
                                                     "vis-contract/fixtures/gateway-answers.json")))
                            ["answers" "GET /v1/runtimes"])]
        (expect (= 200 status))
        (expect (document/valid-json? "gateway" "runtime_list" fixture))
        (expect (document/valid-json? "gateway" "runtime_list" body))
        (expect (= fixture (assoc-in body ["runtimes" 0 "version"] "1.0.0")))
        (expect (true? (get-in (call handler :get "/v1/capabilities")
                               [:body "session_runtime_selection"])))))
  (it "keeps the first runtime on retries, rejects runtime changes, and dispatches Babashka blocks"
      (let [store (sqlite/db-open! :memory)
            handler (app)
            key (str (random-uuid))]
        (try
          (with-redefs [lp/db-info (constantly store)
                        lp/create! (fn [channel opts]
                                     (let [sid (h/store-session! store (assoc opts :channel channel))]
                                       (lp/by-id sid)))]
            (let [create (fn [body] (call handler :post "/v1/sessions" body))
                  created (create {:idempotency_key key :title "Probe"})
                  sid (get-in created [:body "id"])
                  uri (str "/v1/sessions/" sid)]
              (expect (= 201 (:status created)))
              (expect (= "python" (get-in created [:body "runtime_id"])))
              (expect (= created (create {:idempotency_key key :runtime_id "other"})))
              (expect (= "python" (get-in (create {:runtime_id "python"}) [:body "runtime_id"])))
              (let [unknown (create {:runtime_id "other"})]
                (expect (= 400 (:status unknown)))
                (expect (= ["unknown-runtime" "other"]
                           (mapv #(get-in unknown [:body "error" %]) ["type" "runtime_id"]))))
              (with-redefs [session-runtime/descriptors
                            (constantly [{:id "disabled" :available false}])]
                (let [unavailable (create {:runtime_id "disabled"})]
                  (expect (= 400 (:status unavailable)))
                  (expect (= ["runtime-unavailable" "disabled"]
                             (mapv #(get-in unavailable [:body "error" %]) ["type" "runtime_id"])))))
              (let [patch (call handler :patch uri {:runtime_id "other" :title "Changed"})
                    detail (:body (call handler :get uri))
                    listing (get-in (call handler :get "/v1/sessions?include_empty=true")
                                    [:body "sessions"])]
                (expect (= 400 (:status patch)))
                (expect (= "immutable-runtime" (get-in patch [:body "error" "type"])))
                (expect (= "Probe" (get detail "title")))
                (expect (= "python" (get detail "runtime_id")))
                (expect (= "python" (some #(when (= sid (get % "id")) (get % "runtime_id"))
                                          listing))))
              (jdbc/execute! (:datasource store)
                             ["UPDATE session_soul SET runtime_id = ? WHERE id = ?" "babashka" sid])
              (with-redefs [lp/run-block! (fn [id code]
                                           (expect (= sid (str id)))
                                           (expect (= "(println 1)" code))
                                           {:result "1" :error? false})]
                (let [run (call handler :post (str uri "/run") {:code "(println 1)"})]
                  (expect (= 200 (:status run)))
                  (expect (= {"result" "1" "is_error" false} (:body run)))
                  (expect (document/valid-json? "gateway" "session_block" (:body run)))))))
          (finally (sqlite/db-close! store))))))

(defdescribe direct-babashka-run-test
  (let [os ({"Mac OS X" "macos" "Linux" "linux"} (System/getProperty "os.name"))
        arch ({"aarch64" "arm64" "amd64" "x64" "x86_64" "x64"} (System/getProperty "os.arch"))
        archive (io/file "target" (str "vis-runtime-babashka-" os "-" arch ".tar.gz"))]
    (when (.isFile archive)
      (it "runs blocks in the pinned Babashka worker before the first turn"
          (let [dir (.toFile (java.nio.file.Files/createTempDirectory
                              "vis-run-route-" (make-array java.nio.file.attribute.FileAttribute 0)))
                store (io/file dir "store")
                router (svar/make-router [{:id :lmstudio :api-key "test"
                                           :base-url "http://127.0.0.1:1234/v1"
                                           :models [{:name "model"}]}])
                id (atom nil)]
            (binding [activation/*boot-view* (atom nil)
                      session-runtime/*adapters* (atom {"python" python/adapter})]
              (try
                (io/copy archive (io/file dir "babashka.tar.gz"))
                (spit (io/file dir "catalog")
                      (str "babashka " (util/sha256-hex (java.nio.file.Files/readAllBytes (.toPath archive))) "\n"))
                (activation/activate! dir {"babashka" babashka/adapter} store)
                (let [env (environment/create-environment router {:runtime-id "babashka"
                                                                  :db (.getPath (io/file dir "sessions.db"))})
                      sid (reset! id (:session-id env))
                      handler (app)
                      post! #(call handler :post (str "/v1/sessions/" sid "/run") {:code %})]
                  (environment/cache-env! sid env)
                  (binding [lp/*local-host-environment* env]
                    (expect (= 200 (:status (post! "(def answer 42)"))))
                    (let [{:keys [status body]} (post! "(println answer)")]
                      (expect (= 200 status))
                      (expect (= {"result" "42" "is_error" false} (update body "result" str/trim)))
                      (expect (document/valid-json? "gateway" "session_block" body)))
                    (let [{:keys [status body]} (post! "(throw (ex-info \"Block failed\" {}))")]
                      (expect (= 200 status))
                      (expect (true? (get body "is_error")))
                      (expect (str/includes? (get body "result") "Block failed"))
                      (expect (document/valid-json? "gateway" "session_block" body)))
                    (expect (empty? (persistance/db-list-session-turns-meta (:db-info env) sid)))))
                (finally
                  (when @id
                    (lp/close! @id)
                    (checkpoint/delete-tree! (checkpoint/snapshot-dir @id)))
                  (doseq [ref (vals (:active @activation/*boot-view*))]
                    (artifact/release! store ref))
                  (checkpoint/delete-tree! dir)))))))))

(defdescribe
  session-prompt-route-test
  (it "answers the system prompt part by part, with an owner for each part"
      (let [sid (str (random-uuid))
            kernel {:ext/name "test.kernel"
                    :ext/engine {:ext.engine/alias 'kernel :ext.engine/builtin? true}
                    :ext/prompt-fn (constantly "Kernel rules.")}
            demo {:ext/name "test.demo"
                  :ext/engine {:ext.engine/alias 'demo}
                  :ext/prompt-fn (constantly "Demo guidance.")
                  :ext/leader-prompt-fn (constantly "Only the leader reads this.")}
            env {:extensions (atom [kernel demo])}
            seen (atom [])
            handler (app)]
        (with-redefs [prompt/active-extensions (constantly [kernel demo])
                      state/prompt-map (fn [_ opts]
                                         (swap! seen conj opts)
                                         (prompt/prompt-map env (assoc opts :session-context "session = {}")))]
          (let [{:keys [status body]} (call handler :get (str "/v1/sessions/" sid "/prompt"))
                parts (mapcat #(get % "parts") (get body "messages"))
                owners (set (map #(get % "owner") parts))]
            (expect (= 200 status))
            (expect (document/valid-json? "gateway" (declared :get "/v1/sessions/:sid/prompt") body)
                    (pr-str (document/explain "gateway" "session_prompt" body)))
            (expect (= ["system-prompt" "turn-system-context" "session-context"]
                       (remove #{"project-instructions"} (map #(get % "tag") (get body "messages")))))
            (expect (every? owners ["runtime:python" "extension:test.kernel" "extension:test.demo" "session"]))
            (expect (= "leader" (get body "audience")))
            (expect (some #(and (= "extension:test.demo" (get % "owner")) (= "leader" (get % "audience"))) parts)))
          (let [{:keys [status body]} (call handler :get (str "/v1/sessions/" sid "/prompt?audience=subagent&interactive=false"))]
            (expect (= 200 status))
            (expect (= ["subagent" false] [(get body "audience") (get body "interactive")]))
            (expect (not-any? #(str/includes? (get % "content") "Only the leader")
                              (mapcat #(get % "parts") (get body "messages"))))
            (expect (not (str/includes? (get-in body ["messages" 0 "parts" 0 "content"]) "Long step"))))
          (doseq [query ["runtime=nope" "audience=boss" "interactive=maybe"]]
            (let [{:keys [status]} (call handler :get (str "/v1/sessions/" sid "/prompt?" query))]
              (expect (= 400 status) query))))))
  (it "gives the subagent variant the Council guide of a child, as a spawned child gets it"
      (let [council {:ext/name "test.council"
                     :ext/engine {:ext.engine/alias 'council :ext.engine/builtin? true}
                     :ext/prompt-fn agents/prompt}
            env {:extensions (atom [council])}
            guide (fn [audience]
                    (->> (prompt/prompt-map env {:audience audience :session-context "session = {}"})
                         (#(get % "messages"))
                         (mapcat #(get % "parts"))
                         (keep #(re-find #"## Council: \w+" (get % "content")))
                         first))]
        (with-redefs [prompt/active-extensions (constantly [council])
                      agents/enabled? (constantly true)
                      agents/info (constantly nil)]
          (expect (= "## Council: lead" (guide "leader")))
          (expect (= "## Council: child" (guide "subagent")))))))
