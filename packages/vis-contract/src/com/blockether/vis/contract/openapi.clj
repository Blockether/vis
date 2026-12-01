(ns com.blockether.vis.contract.openapi
  "Renders the built-in gateway routes, their prose and their payload schemas as
   OpenAPI 3.1. An extension declares its own routes in its own contract."
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.gateway :as gateway]))

(def ^:private openapi-version "OpenAPI specification version this document is written to." "3.1.1")

(def ^:private any-schema
  "The empty schema. A route with a JSON body names its schema, which replaces this one."
  {})

(def ^:private binary-schema {"type" "string" "format" "binary"})

(def ^:private text-schema {"type" "string"})

(def ^:private request-content
  "Request transport to OpenAPI media types. `:none` carries no body at all."
  {:json {"application/json" {"schema" any-schema}}
   :binary {"application/octet-stream" {"schema" binary-schema}}})

(def ^:private response-content
  "Successful response transport to OpenAPI media types. `:empty` answers 204 and
   so appears here as no content at all."
  {:json {"application/json" {"schema" any-schema}}
   :sse {"text/event-stream" {"schema" text-schema}}
   :html {"text/html" {"schema" text-schema}}
   :markdown {"text/markdown" {"schema" text-schema}}
   :binary {"application/octet-stream" {"schema" binary-schema}}
   :resource {"*/*" {}}
   :negotiated {"application/json" {"schema" any-schema} "text/plain" {"schema" text-schema}}})

(defn- parameter-name
  "Name of the path parameter `segment` carries, or nil when it is a literal.
   `:sid` is one segment; `*path` is the rest of the path."
  [segment]
  (when (and (seq segment) (contains? #{\: \*} (first segment))) (subs segment 1)))

(defn- templated
  "Contract path with its `:name`/`*name` segments in OpenAPI's `{name}` spelling."
  [path]
  (->> (str/split path #"/")
       (map (fn [segment]
              (if-let [n (parameter-name segment)]
                (str "{" n "}")
                segment)))
       (str/join "/")))

(def ^:private path-parameter-descriptions
  "One description for each path parameter name. The same name means the same thing
   on every route."
  (delay (get (document/schema-document "gateway") "x-vis-path-parameters")))

(defn- path-parameters
  "Path parameters of `path`. A route's own `path_parameters` text wins over the shared text."
  [path own]
  (into []
        (keep (fn [segment]
                (when-let [n (parameter-name segment)]
                  (array-map "name" n
                             "in" "path"
                             "required" true
                             "description" (or (get own n)
                                               (get @path-parameter-descriptions n)
                                               (throw (ex-info "Undescribed path parameter"
                                                               {:path path :parameter n})))
                             "schema" text-schema))))
        (str/split path #"/")))

(defn- operation-id
  "Stable identifier a generated client names this call by."
  [method path]
  (->> (str/split (templated path) #"[^A-Za-z0-9]+")
       (remove str/blank?)
       (cons (name method))
       (str/join "_")))

(defn- schema-ref
  [ref]
  {"$ref" (if (str/includes? ref ".json")
            ref
            (str "#/$defs/" ref))})

(defn- content-with-schema
  [content schema]
  (cond-> content
    (and schema (contains? content "application/json"))
    (assoc-in ["application/json" "schema"] (schema-ref schema))))

(defn- header-fields
  [names]
  (into (sorted-map) (map (fn [header] [header {"schema" text-schema}])) names))

(def ^:private status-descriptions
  "The description of a declared status that the route does not describe itself."
  {"200" "The result of the call."
   "201" "The new record."
   "202" "The gateway accepted the work and does it in the background."
   "204" "The call succeeded and has no body."
   "101" "The connection is now a WebSocket."
   "206" "The requested byte range."
   "304" "The copy that the caller holds is current."
   "400" "The request is not valid. The body names the reason."
   "403" "The caller is not permitted to make this call."
   "404" "The target does not exist."
   "409" "The call conflicts with the current state."
   "413" "The body is larger than the limit."
   "416" "The byte range is outside the content."
   "425" "The engine is not ready. Try again later."})

(defn- success-status?
  [status]
  (contains? #{\1 \2} (first status)))

(defn- responses
  [{:keys [response response-schema] :strs [statuses]}]
  (let [success (case response :empty "204" :websocket "101" "200")
        statuses (cond-> (or statuses {})
                   ;; A route that declares only its failures still answers its success.
                   (not-any? success-status? (keys statuses))
                   (assoc success {}))]
    (into (sorted-map
            "4XX" {"$ref" "#/components/responses/error"}
            "5XX" {"$ref" "#/components/responses/error"}
            "default" {"$ref" "#/components/responses/error"})
          (map (fn [[status {:strs [transport media schema headers description]}]]
                 (let [transport (if transport (keyword transport) response)
                       schema (or schema (some-> response-schema name))
                       content (if media
                                 (into (sorted-map)
                                       (map (fn [media-type]
                                              [media-type {"schema" (if (str/starts-with? media-type "text/")
                                                                        text-schema
                                                                        binary-schema)}]))
                                       media)
                                 (response-content transport))]
                   [status (cond-> {"description" (or description
                                                      (get status-descriptions status)
                                                      (throw (ex-info "Undescribed status"
                                                                      {:status status})))}
                             content
                             (assoc "content" (content-with-schema content schema))

                             (seq headers)
                             (assoc "headers" (header-fields headers)))])))
          statuses)))

(def ^:private gateway-security [{"bearer" []} {"gateway_secret" []}])

(def ^:private protocol-header
  {"name" "x-vis-protocol"
   "in" "header"
   "required" true
   "description" "The wire protocol version that the client uses."
   "schema" {"type" "integer"}})

(def ^:private protocol-parameters
  (array-map
    "client_protocol" protocol-header
    "client_protocol_or_ticket" (assoc protocol-header
                                   "required" false
                                   "description" "Send the client wire protocol version unless the request includes a content ticket.")
    "minimum_gateway_protocol" {"name" "x-vis-min-gateway-protocol"
                                "in" "header"
                                "description" "The oldest gateway wire protocol version that the client accepts. The default is the value of x-vis-protocol."
                                "schema" {"type" "integer"}}))

(defn- protocol-parameter-refs
  [protocol-exempt security]
  (when-not (or protocol-exempt (= "content_ticket" security))
    [{"$ref" (if (= "gateway_or_content_ticket" security)
               "#/components/parameters/client_protocol_or_ticket"
               "#/components/parameters/client_protocol")}
     {"$ref" "#/components/parameters/minimum_gateway_protocol"}]))

(defn- operation
  [method {:keys [path audience]}
   {:keys [request response request-schema]
    :strs [summary description section parameters body_required request_media protocol_exempt security]
    :as declaration}]
  (let [content (if request_media
                  (into (sorted-map)
                        (map (fn [media-type] [media-type {"schema" binary-schema}]))
                        request_media)
                  (request-content request))
        body (when content
               (array-map "required" (not= false body_required)
                          "content" (content-with-schema content (some-> request-schema name))))
        protocol-refs (protocol-parameter-refs protocol_exempt security)
        parameters (into (vec parameters) protocol-refs)]
    (cond-> (array-map "operationId" (operation-id method path)
                       "summary" summary
                       "description" description
                       "tags" [section]
                       "x-vis-audience" (name audience)
                       "responses" (cond-> (responses declaration)
                                     (not protocol_exempt)
                                     (assoc "426" {"$ref" "#/components/responses/incompatible_protocol"})))
      body
      (assoc "requestBody" body)

      (seq parameters)
      (assoc "parameters" parameters)

      ;; The document's default security covers the gated audiences.
      (or (= :public audience) (= "public" security))
      (assoc "security" [])

      (= "gateway_optional" security)
      (assoc "security" (conj gateway-security {}))

      (= "content_ticket" security)
      (assoc "security" [{"content_ticket" []}])

      (= "gateway_or_content_ticket" security)
      (assoc "security" (conj gateway-security {"content_ticket" []}))

      (= :websocket response)
      (assoc "security" [{"voice_ticket" []}]))))

(defn- path-item
  [{:keys [path operations] own-parameters :path-parameters :as route}]
  (let [item (into (sorted-map)
                   (map (fn [[method declaration]]
                          [(name method) (operation method route declaration)]))
                   operations)]
    (if-let [parameters (seq (path-parameters path own-parameters))]
      (assoc item "parameters" (vec parameters))
      item)))

(defn- rewrite-refs
  "Make canonical schema references local to an OpenAPI document."
  [schema source-name dependencies]
  (walk/postwalk
    (fn [value]
      (if-let [ref (and (map? value) (get value "$ref"))]
        (if (str/starts-with? ref "#/components/")
          value
          (let [[file fragment] (str/split ref #"#" 2)
                target (if (str/blank? file)
                         source-name
                         (or (document/ref-document (str file "#"))
                             (throw (ex-info "Unknown contract reference" {:ref ref}))))
                pointer (or fragment "")]
            (when-not (= "gateway" target)
              (vswap! dependencies conj target))
            (assoc value "$ref"
                         (if (= "gateway" target)
                           (str "#/components/schemas/" (subs pointer (count "/$defs/")))
                           (str "#/components/schemas/schema." target pointer)))))
        value))
    schema))

(defn- bundle-schemas
  [paths]
  (let [dependencies (volatile! #{})
        paths (rewrite-refs paths "gateway" dependencies)
        gateway (rewrite-refs (get (document/schema-document "gateway") "$defs")
                              "gateway" dependencies)]
    (loop [schemas gateway
           seen #{}]
      (if-let [target (first (sort (remove seen @dependencies)))]
        (let [schema (dissoc (document/schema-document target) "$id" "$schema")]
          (recur (assoc schemas (str "schema." target) (rewrite-refs schema target dependencies))
                 (conj seen target)))
        [paths schemas]))))

(def ^:private components
  (array-map
    "parameters" protocol-parameters
    "securitySchemes"
    (array-map
      "bearer"
      (array-map
        "type" "http"
        "scheme" "bearer"
        "description"
        (str
          "Use the gateway token when authentication is required. "
          "Non-loopback binds require it. On loopback, the gateway can require it with --require-token. "
          "Public routes and routes that accept a valid ticket can use their own access rules."))
      "gateway_secret" (array-map
                         "type" "apiKey"
                         "in" "header"
                         "name" "x-vis-gateway-secret"
                         "description"
                         "The same secret, as the header a same-machine client already sends.")
      "content_ticket"
      (array-map "type" "apiKey" "in" "query" "name" "ticket"
                 "description" "Use the signed ticket and expiry from the link response.")
      "voice_ticket"
      (array-map
        "type" "apiKey"
        "in" "header"
        "name" "Sec-WebSocket-Protocol"
        "description"
        (str
          "Send vis-voice.v1 and vis-ticket.<ticket> as subprotocols. "
          "Use the one-use ticket from the start response. Keep the Origin from the start request.")))
    "responses"
    (array-map "error"
               (array-map "description" "The call was refused; the body names the reason."
                          "content" {"application/json"
                                     {"schema" {"$ref" "#/components/schemas/error_response"}}})
               "incompatible_protocol"
               (array-map "description" "Send a compatible Vis protocol version."
                          "content" {"application/json"
                                     {"schema" {"$ref" "#/components/schemas/incompatible_protocol"}}}))))

(defn- build-document
  []
  (let [[paths schemas] (bundle-schemas (into (sorted-map)
                                             (map (fn [route]
                                                    [(templated (:path route)) (path-item route)]))
                                             gateway/route-table))]
    (array-map
    "openapi" openapi-version
    "info"
    (array-map
      "title" "Vis Gateway"
      "version" (str gateway/protocol-version)
      "summary" "The HTTP API of a Vis gateway."
      "description"
      (str "Each Vis client, the Python SDK included, uses this API: sessions and their turns, "
           "events, files, apps, voice, providers, automations and the gateway itself.\n\n"
           "`info.version` is the wire protocol version. A client sends its own protocol in the "
           "`x-vis-protocol` header. When the gateway cannot serve that protocol, it answers 426 "
           "with the protocol numbers that it accepts. The routes that report the identity of "
           "the gateway answer every protocol, so a client can always read the reason.\n\n"
           "The response media type tells you how to read the body. "
           "The `x-vis-audience` of an operation tells who calls it: "
           "`public` needs no token, `sdk` is the client API and `administration` is local "
           "lifecycle and metrics.")
      "license" (array-map "name" "MIT"))
    "servers" [(array-map "url" "/" "description" "The gateway that served this document.")]
    "security" gateway-security
    "tags" (mapv (fn [{:strs [name description]}] (array-map "name" name "description" description))
                 (get (document/schema-document "gateway") "x-vis-route-sections"))
    "x-vis-protocol" (array-map "version" gateway/protocol-version
                                "minimum_client" gateway/minimum-client-protocol
                                "minimum_gateway" gateway/minimum-gateway-protocol)
      "components" (assoc components "schemas" schemas)
      "paths" paths)))

(def ^:private built-document (delay (build-document)))

(defn document
  "The cached OpenAPI 3.1 document for the built-in gateway routes."
  []
  @built-document)

(def ^:private published-servers
  "A static copy is not served by a gateway, so a relative server would name the
   site that hosts the copy. The reader's own gateway replaces the default."
  [(array-map "url" "{gateway}"
              "description" "Your Vis gateway."
              "variables" (array-map "gateway"
                                     (array-map "default" "http://127.0.0.1:7890"
                                                "description" "The base URL of the gateway.")))])

(defn published-document
  "The document for a static copy, such as the public documentation site. Only the
   servers differ from `document`."
  []
  (assoc (document) "servers" published-servers))
