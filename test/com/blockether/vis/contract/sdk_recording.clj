(ns com.blockether.vis.contract.sdk-recording
  "Record SDK exchanges at the Ring boundary of the gateway."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.gateway :as gateway]
            [com.blockether.vis.contract.sdk-recording-cases :as scenarios]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.gateway.server :as server]
            [com.blockether.vis.test-network-guard :as network]
            [lazytest.find :as find]
            [lazytest.runner :as tests]
            [reitit.core :as reitit]
            [reitit.ring :as rr]
            [ring.core.protocols :as ring])
  (:import [java.io ByteArrayInputStream ByteArrayOutputStream InputStream OutputStream]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util Base64]))

(set! *warn-on-reflection* true)

(def fixture "vis-contract/fixtures/sdk-exchanges.json")

(defn route-key [method path] (str (str/upper-case (name method)) " " path))

(defn schema-address
  [ref]
  (when ref
    (if-let [[_ schema definition] (re-matches #"(.+)\.json#/\$defs/(.+)" (name ref))]
      [schema definition]
      ["gateway" (name ref)])))

(defn schema-errors [address body] (when address (apply document/explain-json (conj address body))))

(defn response-schema
  [{:keys [response-schema] :strs [statuses]} status]
  (schema-address (or (get-in statuses [(str status) "schema"])
                      (if (>= (long status) 400) "error_response" response-schema))))

(defn- selected-headers
  [headers names]
  (into (sorted-map)
        (keep (fn [[key value]]
                (let [key (str/lower-case key)]
                  (when (contains? names key) [key value]))))
        headers))

(defn- utf8 [^bytes bytes] (String. bytes StandardCharsets/UTF_8))

(defn- sse-events
  [text]
  (into []
        (keep (fn [frame]
                (when-let [[_ event data] (re-find #"(?m)^event: (.+)\ndata: (.+)$" frame)]
                  (cond-> {"event" event "data" (wire/parse-json data)}
                    (re-find #"(?m)^id: (.+)$" frame)
                    (assoc "id" (second (re-find #"(?m)^id: (.+)$" frame)))))))
        (str/split text #"\n\n")))

(defn- body
  [^bytes bytes media]
  (when (and bytes (<= 1 (alength bytes) 4194304))
    (cond (str/includes? media "application/json") {"json" (wire/parse-json (utf8 bytes))}
          (str/starts-with? media "text/event-stream") (when-let [events (seq (sse-events
                                                                                (utf8 bytes)))]
                                                         {"events" (vec events)})
          (str/starts-with? media "text/") {"text" (utf8 bytes)}
          :else {"base64" (.encodeToString (Base64/getEncoder) bytes)})))

(defn- request-headers
  [operation]
  (into (cond-> #{"content-type" "accept" "x-vis-client-id" "x-vis-protocol"
                  "x-vis-min-gateway-protocol"}
          (= :websocket (:response operation))
          (into #{"upgrade" "connection" "origin" "sec-websocket-protocol"}))
        (keep (fn [param]
                (when (= "header" (get param "in")) (str/lower-case (get param "name")))))
        (get operation "parameters")))

(defn- response-headers
  [operation status]
  (into #{"content-type"}
        (map str/lower-case)
        (get-in operation ["statuses" (str status) "headers"])))

(defn- record-response!
  [save! operation status headers bytes]
  (let [headers
        (selected-headers headers (response-headers operation status))

        data
        (body bytes (get headers "content-type" ""))

        result
        (cond-> {"status" status "headers" headers}
          data
          (assoc "body" data))]

    (when (or (nil? bytes) (zero? (alength ^bytes bytes)) data) (save! result))))

(defn- record-stream
  [response done!]
  (let [body (:body response)]
    (assoc response
      :body (reify
              ring/StreamableResponseBody
                (write-body-to-stream [_ _ target]
                  (let [seen (ByteArrayOutputStream.)
                        target ^OutputStream target
                        out (proxy [OutputStream] []
                              (write
                                ([value]
                                 (if (number? value)
                                   (do (.write seen (int value)) (.write target (int value)))
                                   (let [^bytes data value]
                                     (.write seen data 0 (alength data))
                                     (.write target data))))
                                ([data offset size]
                                 (.write seen ^bytes data (int offset) (int size))
                                 (.write target ^bytes data (int offset) (int size))))
                              (flush [] (.flush target))
                              (close [] (.close target)))]

                    (try (ring/write-body-to-stream body response out)
                         (finally (done! (.toByteArray seen))))))))))

(defn- request-bytes
  [value]
  (cond (instance? InputStream value) (.readAllBytes ^InputStream value)
        (string? value) (.getBytes ^String value StandardCharsets/UTF_8)
        (bytes? value) value))

(defn- recorded-call
  [handler router request capture!]
  (let [method
        (:request-method request)

        path
        (:template (reitit/match-by-path router (:uri request)))

        op
        (when path (gateway/operation method path))]

    (if-not op
      (handler request)
      (let [raw
            (:body request)

            bytes
            (request-bytes raw)

            response
            (handler (cond-> request
                       (instance? InputStream raw)
                       (assoc :body (ByteArrayInputStream. bytes))))

            status
            (:status response)

            result
            (:body response)]

        (if-not (and status (or (= 101 status) (<= 200 status 499)))
          response
          (let [headers
                (selected-headers (:headers request) (request-headers op))

                data
                (try (body bytes
                           (or (get headers "content-type")
                               (when (= :json (:request op)) "application/json")
                               ""))
                     (catch Exception _ nil))

                frame
                (cond-> {"path" (:uri request) "headers" headers}
                  (:query-string request)
                  (assoc "query" (:query-string request))

                  data
                  (assoc "body" data))

                save!
                (fn [answer]
                  (capture! (route-key method path) op frame answer))

                done!
                (fn [bytes]
                  (record-response! save! op status (:headers response) bytes))]

            (if (or (nil? result) (string? result) (bytes? result))
              (do (done! (request-bytes result)) response)
              (record-stream response done!))))))))

(defn- capture
  [capture! f]
  (let [router-fn
        @#'server/router

        ring-handler
        rr/ring-handler

        gateway-routers
        (atom #{})]

    (with-redefs [server/router
                  (fn [& args]
                    (let [router (apply router-fn args)]
                      (swap! gateway-routers conj router)
                      router))

                  rr/ring-handler
                  (fn [router & options]
                    (let [handler (apply ring-handler router options)]
                      (if (contains? @gateway-routers router)
                        (fn ([request] (recorded-call handler router request capture!)) ([request
                                                                                          respond
                                                                                          raise]
                                                                                         (handler
                                                                                           request
                                                                                           respond
                                                                                           raise)))
                        handler)))]

      (f))))

(def ^:private neutral-scenario-routes
  #{"GET /v1/runtimes" "GET /v1/sessions/:sid/slashes" "POST /v1/sessions"
    "POST /v1/sessions/:sid/forks" "GET /v1/sessions/:sid/prompt" "GET /v1/sessions/:sid/snapshot"
    "POST /v1/sessions/actions/import" "GET /v1/settings"})

(def ^:private temp-path-pattern
  #"/(?:private/)?(?:tmp|var/folders/[^/]+/[^/]+/T)(?:/vis-[\w.-]+|/?$)")

(def ^:private encoded-temp-path-pattern
  #"(?i)%2F(?:private%2F)?(?:tmp|var%2Ffolders%2F[^%]+%2F[^%]+%2FT)(?:%2Fvis-[\w.-]+|(?:%2F)?(?:$|(?=&)))")

(defn- portable-paths
  [record]
  (walk/postwalk #(if (string? %)
                    (-> %
                        (str/replace temp-path-pattern "/fixture/work")
                        (str/replace encoded-temp-path-pattern "%2Ffixture%2Fwork")
                        (str/replace #"([?&]|^)ticket=[^&]+" "$1ticket=redacted"))
                    %)
                 record))

(defn- keep-exchange?
  [op request response]
  (let [status
        (get response "status")

        request-data
        (get request "body")

        response-data
        (get response "body")

        request-ref
        (schema-address (:request-schema op))

        response-ref
        (response-schema op status)]

    (and (not (and (= :json (:request op))
                   (not= false (get op "body_required"))
                   (not (contains? request-data "json"))))
         (not (and request-data (= :none (:request op))))
         (not (and request-ref request-data (schema-errors request-ref (get request-data "json"))))
         (cond (contains? response-data "json")
               (and response-ref (not (schema-errors response-ref (get response-data "json"))))
               (>= (long status) 400) false
               (#{101 204 304} status) (nil? response-data)
               :else (some? response-data)))))

(defn- redacted-exchange
  [route request response]
  (let [result
        (portable-paths {"request" request "response" response})

        replace-field
        (fn [m side field]
          (let [path [side "body" "json" field]]
            (if (get-in m path) (assoc-in m path "[redacted]") m)))]

    (case route
      "GET /v1/attach"
      (update-in result ["response" "body" "events"]
                 (fn [events]
                   (mapv #(if (= "stream.ready" (get % "event"))
                            (assoc-in % ["data" "stream_id"] "AAAAAAAAAAAAAAAAAAAAAA") %) events)))

      "POST /v1/attach/:stream_id"
      (assoc-in result ["request" "path"] "/v1/attach/AAAAAAAAAAAAAAAAAAAAAA")

      "POST /v1/hooks/:automation-id"
      (update-in result
                 ["request" "headers"]
                 (fn [headers]
                   (reduce (fn [m header]
                             (if (contains? m header) (assoc m header "[redacted]") m))
                           headers
                           ["x-webhook-token" "x-gitlab-token" "authorization" "x-hub-signature-256"
                            "webhook-signature" "x-webhook-signature-v2"])))

      "POST /v1/automations/:automation-id/secrets"
      (replace-field result "response" "secret")

      "POST /v1/sessions/:sid/voice/live"
      (replace-field result "response" "ticket")

      "POST /v1/web/launches"
      (replace-field result "response" "code")

      "POST /v1/web/launches/redeem"
      (-> result
          (replace-field "request" "code")
          (replace-field "response" "token"))

      "GET /v1/sessions/:sid/voice/live/:vid/media"
      (update-in result
                 ["request" "headers"]
                 (fn [headers]
                   (if-let [protocol (get headers "sec-websocket-protocol")]
                     (assoc headers
                       "sec-websocket-protocol"
                       (str/replace protocol #"vis-ticket\.[^, ]+" "vis-ticket.[redacted]"))
                     headers)))

      result)))

(def ^:private sources
  '[com.blockether.vis.internal.gateway.sdk-routes-test
    com.blockether.vis.internal.gateway.live-answers-test
    com.blockether.vis.internal.gateway.response-schema-test
    com.blockether.vis.internal.gateway.voice-session-test
    com.blockether.vis.internal.gateway.client-extensions-test
    com.blockether.vis.internal.gateway.server-test])

(defn- recorded-tests
  []
  (doseq [n sources]
    (require n))
  (let [suite
        (find/find-suite sources)

        select-tests
        (fn [ns-suite]
          (update ns-suite
                  :children
                  #(filterv (fn [item]
                              (let [v (some-> (:var item)
                                              symbol)]
                                (case (namespace v)
                                  "com.blockether.vis.internal.gateway.server-test"
                                  (contains? '#{session-task-routes-test
                                                council-gateway-roundtrip-test}
                                             (symbol (name v)))

                                  (not= "sdk-shell-deadline" (name v)))))
                     %)))]

    (tests/filter-and-run (update suite :children #(mapv select-tests %))
                          {:hooks ['com.blockether.vis.test-builtins/builtins]})))

(defn regenerate!
  "Run the gateway tests once in a new Vis home and write their HTTP exchanges."
  [{:keys [output attach-only?]}]
  (let [records
        (atom (sorted-map))

        dedicated?
        (volatile! true)

        temp
        (.toFile (Files/createTempDirectory "vis-sdk-recording" (make-array FileAttribute 0)))

        home
        (System/getProperty "vis.home")]

    (try (System/setProperty "vis.home" (.getPath temp))
         (network/install!)
         (let [report
               (capture (fn [route op request response]
                          (when (and (or @dedicated? (not (neutral-scenario-routes route)))
                                     (keep-exchange? op request response))
                            (let [sample
                                  (redacted-exchange route request response)

                                  key
                                  [(get response "status")
                                   (get-in response ["headers" "content-type"] "")]]

                              (swap! records update-in [route key] #(or % sample)))))
                        #(if attach-only?
                            ((requiring-resolve 'com.blockether.vis.internal.gateway.attach-server-test/record-attach!))
                            (do (scenarios/record! temp)
                                ((requiring-resolve 'com.blockether.vis.internal.gateway.attach-server-test/record-attach!))
                                (vreset! dedicated? false)
                                (recorded-tests))))

               refs
               (into (sorted-map)
                     (map (fn [[route rows]]
                            [route (vec (vals (into (sorted-map) rows)))]))
                     @records)

               path
               (if output (io/file output) (io/file "packages/vis-contract/resources" fixture))

               failures
               (filter #(= :fail (:type %)) (tree-seq :children :children report))]

           (when (seq failures)
             (throw (ex-info "Gateway tests failed; no recording written."
                             {:tests (mapv :doc failures)})))
           (spit path
                 (str (str/replace (json/write-json-str {"version" 1 "exchanges" refs}
                                                        :indent-str "  "
                                                        :escape-slash false)
                                   #"(?m)[ \t]+$"
                                   "")
                      "\n"))
           {:routes (count refs) :exchanges (reduce + (map count (vals refs)))})
         (finally (if home (System/setProperty "vis.home" home) (System/clearProperty "vis.home"))
                  (doseq [file (reverse (file-seq temp))]
                    (io/delete-file file true))))))
