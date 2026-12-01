(ns com.blockether.vis.contract.openapi-test
  "The OpenAPI document is the gateway contract in the spelling a client generator
   reads, so what it may never do is disagree with the contract or carry a value a
   JSON reader cannot hold."
  (:require [charred.api :as charred]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.skjema.core :as skjema]
            [com.blockether.vis.contract.gateway :as contract]
            [com.blockether.vis.contract.openapi :as openapi]
            [com.blockether.vis.contract.wire :as wire]
            [lazytest.core :refer [defdescribe expect it]]))

(def ^:private document (delay (openapi/document)))

(def ^:private encoded (delay (charred/read-json (wire/json-str @document))))

(defn- operations
  "Every `[path method operation]` the document declares."
  [encoded-document]
  (for [[path item]
        (get encoded-document "paths")

        [method operation]
        item

        :when (not= "parameters" method)]

    [path method operation]))

(defn- offending-parts
  "Map keys that are not strings and leaf values a JSON reader cannot hold."
  [value]
  (cond (map? value) (concat (remove string? (keys value)) (mapcat offending-parts (vals value)))
        (sequential? value) (mapcat offending-parts value)
        (or (string? value) (number? value) (boolean? value) (nil? value)) nil
        :else [value]))

(defdescribe
  openapi-document-test
  (it "describes every built-in route exactly once and nothing else"
      (expect (= (count contract/route-table) (count (get @encoded "paths"))))
      (expect (= (count (contract/route-methods)) (count (operations @encoded))))
      (expect (= (set
                   (map (fn [{:keys [path]}]
                          (str/replace (str/replace path #":([^/]+)" "{$1}") #"\*([^/]+)" "{$1}"))
                        contract/route-table))
                 (set (keys (get @encoded "paths")))))
      ;; The document describes the route that serves it, because that route is
      ;; declared in the same contract as every other.
      (expect (contains? (get @encoded "paths") "/openapi.json")))
  (it "exposes the runtime catalog but not the private runtime manifest"
      (let [schemas (get-in @encoded ["components" "schemas"])]
        (expect (= {"$ref" "#/components/schemas/runtime_list"}
                   (get-in @encoded ["paths" "/v1/runtimes" "get" "responses" "200"
                                     "content" "application/json" "schema"])))
        (expect (= {"$ref" "#/components/schemas/schema.runtime/$defs/runtime_descriptor"}
                   (get-in schemas ["runtime_list" "properties" "runtimes" "items"])))
        (expect (= #{"runtime_id" "runtime_descriptor"}
                   (set (keys (get-in schemas ["schema.runtime" "$defs"])))))
        (expect (not-any? #(re-find #"runtime.*manifest|snapshot_manifest" %)
                          (keys (dissoc schemas "session_snapshot_manifest"))))))
  (it "names every operation once"
      (let [ids (map (fn [[_ _ operation]]
                       (get operation "operationId"))
                     (operations @encoded))]
        (expect (= (count ids) (count (set ids))))
        (expect (every? #(re-matches #"[a-z]+(?:_[a-z0-9]+)*" %) ids))
        (expect (= "get_v1_sessions_sid_turns_tid_trace"
                   (get-in @encoded
                           ["paths" "/v1/sessions/{sid}/turns/{tid}/trace" "get" "operationId"])))))
  (it "declares a path parameter for every templated segment"
      (doseq [[path item] (get @encoded "paths")]
        (expect (= (mapv second (re-seq #"\{([^}]+)\}" path))
                   (mapv #(get % "name") (get item "parameters" []))))))
  (it "turns each declared transport into its media type"
      (expect (= {"application/octet-stream" {"schema" {"type" "string" "format" "binary"}}}
                 (get-in @encoded
                         ["paths" "/v1/sessions/{sid}/attachments" "post" "requestBody"
                          "content"])))
      (expect (nil? (get-in @encoded ["paths" "/v1/models" "get" "requestBody"])))
      (expect (= ["text/event-stream"]
                 (keys (get-in @encoded ["paths" "/v1/events" "get" "responses" "200" "content"]))))
      (doseq [path ["/v1/sessions/{sid}/views/live/{view-id}/events" "/v1/apps/{view-id}/events"]]
        (expect (= {"application/json" {"schema" {"$ref" "#/components/schemas/sdk_view_events"}}
                    "text/event-stream" {"schema" {"type" "string"}}}
                   (get-in @encoded ["paths" path "get" "responses" "200" "content"]))))
      (expect (= ["text/markdown"]
                 (keys (get-in @encoded
                               ["paths" "/v1/sessions/{sid}/transcript.md" "get" "responses" "200"
                                "content"]))))
      (expect (= #{"application/json" "text/plain"}
                 (set (keys (get-in @encoded
                                    ["paths" "/metrics" "get" "responses" "200" "content"])))))
      ;; An empty response answers 204 and carries no content at all.
      (expect (= #{"204" "426" "4XX" "5XX" "default"}
                 (set (keys (get-in @encoded
                                    ["paths" "/v1/sessions/{sid}/release" "post" "responses"])))))
      (expect (every? (fn [[_ _ operation]]
                        (every? #(= {"$ref" "#/components/responses/error"}
                                    (get-in operation ["responses" %]))
                                ["4XX" "5XX" "default"]))
                      (operations @encoded))))
  (it "gives each JSON answer a schema that lists its fields"
      ;; An empty schema tells a client generator nothing, so it makes an untyped call.
      (doseq [[path method operation]
              (operations @encoded)

              :let [content
                    (get-in operation ["responses" "200" "content"])

                    schema
                    (get-in content ["application/json" "schema"])]
              ;; A negotiated answer such as /metrics is not a JSON route.
              :when (and schema (= 1 (count content)))]

        (expect (not= {} schema) (str method " " path))
        (expect (some? (get-in @encoded
                               ["components" "schemas"
                                (str/replace (get schema "$ref" "") "#/components/schemas/" "")]))
                (str method " " path))))
  (it "documents the create-session status and the event cursor"
      (let [create (get-in @encoded ["paths" "/v1/sessions" "post"])
            events (get-in @encoded ["paths" "/v1/sessions/{sid}/events-since" "get"])]
        (expect (= {"$ref" "#/components/schemas/session_create_request"}
                   (get-in create ["requestBody" "content" "application/json" "schema"])))
        (expect (false? (get-in create ["requestBody" "required"])))
        (expect (contains? (get create "responses") "201"))
        (expect (not (contains? (get create "responses") "200")))
        (expect (some #(= ["cursor" "query" "integer"]
                          [(get % "name") (get % "in") (get-in % ["schema" "type"])])
                      (get events "parameters")))))
  (it "describes required upload metadata and bodyless ungrouping"
      (let [upload (get-in @encoded ["paths" "/v1/sessions/{sid}/attachments" "post"])
            group (get-in @encoded ["paths" "/v1/sessions/{sid}/group" "put"])]
        (expect (= #{"filename" "media_type"}
                   (into #{} (keep #(when (get % "required") (get % "name")))
                         (get upload "parameters"))))
        (expect (false? (get-in group ["requestBody" "required"])))))
  (it "describes the authentication and protocol alternatives of media links"
      (doseq [[path security] [["/v1/sessions/{sid}/fs/file/content" [{"content_ticket" []}]]
                               ["/v1/sessions/{sid}/iterations/{iid}/attachments/{idx}"
                                [{"bearer" []} {"gateway_secret" []} {"content_ticket" []}]]]]
        (let [operation (get-in @encoded ["paths" path "get"])]
          (expect (= security (get operation "security")))
          (expect (contains? (get operation "responses") "426"))))
      (expect (= [] (get-in @encoded ["paths" "/v1/web/brand" "get" "security"])))
      (expect (nil? (get-in @encoded ["paths" "/v1/web/brand" "put" "security"]))))
  (it "validates reset credit bodies by the account and idempotency key limits"
      (let [schema (skjema/compile-schema (get-in @encoded ["components" "schemas" "provider_reset"]))
            body {"account_id" (apply str (repeat 512 "a"))
                  "idempotency_key" (apply str (repeat 128 "x"))}]
        (expect (nil? (skjema/explain schema body)))
        (expect (nil? (skjema/explain schema
                                     (assoc body "idempotency_key" (apply str (repeat 128 "𐀀"))))))
        (doseq [invalid [(assoc body "account_id" "")
                         (assoc body "account_id" "\u2003")
                         (assoc body "account_id" (str "a" (get body "account_id")))
                         (assoc body "idempotency_key" " \t")
                         (assoc body "idempotency_key" (str "x" (get body "idempotency_key")))]]
          (expect (some? (skjema/explain schema invalid))))))
  (it "gives each JSON request a schema reference"
      (doseq [[path method operation] (operations @encoded)
              :let [json (get-in operation ["requestBody" "content" "application/json"])]
              :when json]
        (expect (str/starts-with? (get-in json ["schema" "$ref"] "") "#/components/schemas/")
                (str method " " path))))
  (it "resolves every schema reference in the served document without a network"
      (doseq [[_ ref] (filter #(and (map-entry? %) (= "$ref" (key %)))
                              (tree-seq coll? seq @encoded))]
        (expect (str/starts-with? ref "#/") ref)
        (expect (some? (get-in @encoded
                               (map #(-> % (str/replace "~1" "/") (str/replace "~0" "~"))
                                    (str/split (subs ref 2) #"/"))))
                ref)))
  (it "is a valid OpenAPI 3.1 document"
      ;; The official OpenAPI 3.1 schema (2022-10-07), kept next to this test.
      (let [meta-schema (skjema/compile-schema
                          (charred/read-json
                            (slurp (io/resource
                                     "com/blockether/vis/contract/oas-3.1-schema.json"))))]
        (expect (nil? (skjema/explain meta-schema @encoded))
                (pr-str (skjema/explain meta-schema @encoded)))
        ;; The docs site publishes this copy, so a client generator reads it too.
        (let [published (charred/read-json (wire/json-str (openapi/published-document)))]
          (expect (nil? (skjema/explain meta-schema published))
                  (pr-str (skjema/explain meta-schema published)))
          (expect (= "http://127.0.0.1:7890"
                     (get-in published ["servers" 0 "variables" "gateway" "default"]))))))
  (it "requires a one-use ticket for media instead of inherited bearer authentication"
      (let [operation (get-in @encoded ["paths" "/v1/sessions/{sid}/voice/live/{vid}/media" "get"])]
        (expect (= [{"voice_ticket" []}] (get operation "security")))
        (expect (= #{"101" "401" "4XX" "5XX" "default"}
                   (set (keys (get operation "responses")))))
        (doseq [shape ["client_control" "server_event" "frame_header"]]
          (expect (some? (get-in @encoded ["components" "schemas" "schema.voice" "$defs" shape]))))
        (expect (= "Sec-WebSocket-Protocol"
                   (get-in @encoded ["components" "securitySchemes" "voice_ticket" "name"])))))
  (it "declares protocol headers on the operations checked by the gateway"
      (let [paths (get @encoded "paths")
            headers (get-in @encoded ["components" "parameters"])
            refs (fn [path method]
                   (into #{} (keep #(get % "$ref")) (get-in paths [path method "parameters"])))]
        (expect (= {"name" "x-vis-protocol" "in" "header" "required" true}
                   (select-keys (get headers "client_protocol") ["name" "in" "required"])))
        (expect (= "x-vis-min-gateway-protocol" (get-in headers ["minimum_gateway_protocol" "name"])))
        (expect (not (get-in headers ["minimum_gateway_protocol" "required"])))
        (expect (= #{"#/components/parameters/client_protocol"
                     "#/components/parameters/minimum_gateway_protocol"}
                   (refs "/v1/sessions/{sid}/turns" "post")))
        (expect (= false (get-in headers ["client_protocol_or_ticket" "required"])))
        (expect (contains? (refs "/v1/sessions/{sid}/iterations/{iid}/attachments/{idx}" "get")
                           "#/components/parameters/client_protocol_or_ticket"))
        (doseq [[path method] [["/healthz" "get"] ["/readyz" "get"] ["/docs/{path}" "get"]
                               ["/v1/sessions/{sid}/voice/live/{vid}/media" "get"]
                               ["/v1/hooks/{automation-id}" "post"]]]
          (expect (empty? (refs path method)) path)
          (expect (nil? (get-in paths [path method "responses" "426"])) path))
        (expect (empty? (refs "/v1/sessions/{sid}/fs/file/content" "get")))))
  (it "documents the health probes and their token comparison"
      (let [paths (get @encoded "paths")]
        (expect (= [] (get-in paths ["/healthz" "get" "security"])))
        (expect (= [{"bearer" []} {"gateway_secret" []} {}]
                   (get-in paths ["/readyz" "get" "security"])))
        (doseq [path ["/healthz" "/readyz"]]
          (let [[header] (get-in paths [path "get" "parameters"])]
            (expect (= "X-Vis-Gateway-Secret" (get header "name")))
            (expect (not (get header "required")))))))
  (it "gates every audience but the public one"
      (expect (= [{"bearer" []} {"gateway_secret" []}] (get @encoded "security")))
      (expect (= [] (get-in @encoded ["paths" "/healthz" "get" "security"])))
      (expect (= [] (get-in @encoded ["paths" "/openapi.json" "get" "security"])))
      (expect (nil? (get-in @encoded ["paths" "/v1/models" "get" "security"])))
      (expect (= "x-vis-gateway-secret"
                 (get-in @encoded ["components" "securitySchemes" "gateway_secret" "name"])))
      (expect (= (set (map (comp name :audience) contract/route-table))
                 (set (map (fn [[_ _ operation]]
                             (get operation "x-vis-audience"))
                           (operations @encoded))))))
  (it "answers a success status on every operation"
      ;; Regression: a route that declared only its failures had no success response,
      ;; so a generated client treated each answer of 34 operations as an error.
      (doseq [[path method operation] (operations @encoded)]
        (expect (some #(re-matches #"[12]\d\d" %) (keys (get operation "responses")))
                (str method " " path))))
  (it "describes every operation, parameter and response for a client generator"
      (let [sections (set (map #(get % "name") (get @encoded "tags")))]
        (expect (= (count sections) (count (get @encoded "tags"))))
        (doseq [[path method operation] (operations @encoded)
                :let [where (str method " " path)]]
          (expect (re-matches #"[A-Z][^.\n]{2,59}" (str (get operation "summary"))) where)
          (expect (not (str/blank? (get operation "description"))) where)
          (expect (= 1 (count (get operation "tags"))) where)
          (expect (contains? sections (first (get operation "tags"))) where)
          (doseq [parameter (concat (get operation "parameters")
                                    (get-in @encoded ["paths" path "parameters"]))
                  :let [parameter (if-let [ref (get parameter "$ref")]
                                    (get-in @encoded ["components" "parameters" (last (str/split ref #"/"))])
                                    parameter)]]
            (expect (not (str/blank? (get parameter "description")))
                    (str where " " (get parameter "name"))))
          (doseq [[status response] (get operation "responses")
                  :when (not (contains? response "$ref"))]
            (expect (not (str/blank? (get response "description"))) (str where " " status))))
        (let [summaries (map (fn [[_ _ operation]] (get operation "summary")) (operations @encoded))]
          (expect (= (count summaries) (count (set summaries)))))
        (expect (every? sections
                        (mapcat (fn [[_ _ operation]] (get operation "tags")) (operations @encoded))))))
  (it "exposes alternate success bodies and the documentation redirect"
      (let [paths (get @encoded "paths")
            responses (get-in paths ["/v1/projects/{pid}" "delete" "responses"])]
        (expect (nil? (get-in responses ["204" "content"])))
        (doseq [[path method status shape]
                [["/v1/projects/{pid}" "delete" "200" "project_delete_result"]
                 ["/v1/apps" "post" "200" "app_door_answer"]
                 ["/v1/apps" "post" "201" "sdk_view_result"]
                 ["/docs/{path}" "get" "200" "docs_search_index"]]]
          (expect (= (str "#/components/schemas/" shape)
                     (get-in paths [path method "responses" status "content"
                                    "application/json" "schema" "$ref"]))))
        (expect (some? (get-in paths ["/docs/{path}" "get" "responses" "301" "headers"
                                     "Location"])))))
  (it "describes the decision digest and the speech size refusal"
      (let [paths (get @encoded "paths")
            upload (get-in paths ["/v1/decisions/models" "post"])
            digest (some #(when (= "X-Content-SHA256" (get % "name")) %) (get upload "parameters"))]
        (expect (= "header" (get digest "in")))
        (expect (= true (get digest "required")))
        (doseq [path ["/v1/speech" "/v1/sessions/{sid}/speech"]]
          (expect (= "#/components/schemas/error_response"
                     (get-in paths [path "post" "responses" "413" "content"
                                    "application/json" "schema" "$ref"]))))))
  (it "types the JSON metrics and the speech audio refusal"
      (let [paths (get @encoded "paths")]
        (expect (= "#/components/schemas/gateway_metrics"
                   (get-in paths ["/metrics" "get" "responses" "200" "content"
                                  "application/json" "schema" "$ref"])))
        (doseq [path ["/v1/speech/jobs/{job-id}/audio"
                      "/v1/sessions/{sid}/speech/jobs/{job-id}/audio"]]
          (let [responses (get-in paths [path "get" "responses"])]
            (expect (= #{"Content-Length" "Cache-Control"}
                       (set (keys (get-in responses ["200" "headers"])))))
            (expect (= "#/components/schemas/speech_audio_not_ready"
                       (get-in responses ["425" "content" "application/json" "schema" "$ref"])))))))
  (it "answers the error envelope the contract declares"
      (let [schema (get-in @encoded ["components" "schemas" "error_response"])]
        (expect (= ["error"] (get schema "required")))
        (expect (= ["type" "message"] (get-in schema ["properties" "error" "required"])))))
  (it "renders the same bytes every time, and only what JSON can hold"
      (expect (= (wire/json-str (openapi/document)) (wire/json-str (openapi/document))))
      (expect (= [] (vec (offending-parts @document))))
      (expect (= "3.1.1" (get @encoded "openapi")))
      (expect (= (str contract/protocol-version) (get-in @encoded ["info" "version"])))
      (expect (= contract/protocol-version (get-in @encoded ["x-vis-protocol" "version"])))))

(defdescribe
  session-goal-schema-test
  (it "exposes the canonical goal on detail, creation, mutation and list responses"
      (doseq [[path method status shape]
              [["/v1/sessions/{sid}" "get" "200" "session"]
               ["/v1/sessions/{sid}" "patch" "200" "session"]
               ["/v1/sessions" "post" "201" "session_created"]
               ["/v1/sessions" "get" "200" "session_list"]]]
        (expect (= {"$ref" (str "#/components/schemas/" shape)}
                   (get-in @encoded
                           ["paths" path method "responses" status "content" "application/json"
                            "schema"]))))
      (doseq [shape ["session" "session_created"]]
        (expect (every? (set (get-in @encoded ["components" "schemas" shape "required"]))
                        ["id" "goal"])
                shape)
        (expect (= {"$ref" "#/components/schemas/session_goal"}
                   (get-in @encoded ["components" "schemas" shape "properties" "goal" "anyOf" 1]))
                shape))
      (expect (= (set (keys contract/session-goal-labels))
                 (set (map #(get % "const")
                           (get-in @encoded
                                   ["components" "schemas" "session_goal" "properties" "status"
                                    "oneOf"])))))))
