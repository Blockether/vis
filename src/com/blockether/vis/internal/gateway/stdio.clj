(ns com.blockether.vis.internal.gateway.stdio
  "Gateway-free, serial NDJSON transport for the Python SDK. Uses the same SDK
   handlers and protocol as HTTP; never starts Jetty or performs discovery.
   The owning process must select its own database before entering this loop."
  (:require [clojure.string :as str]
            [com.blockether.vis.contract.gateway :as contract]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.extension.client :as client-extensions]
            [ring.core.protocols :as body]
            [com.blockether.vis.internal.gateway.server.http :as http]
            [com.blockether.vis.internal.gateway.view :as view]
            [taoensso.telemere :as tel])
  (:import [java.io Reader Writer ByteArrayInputStream ByteArrayOutputStream]
           [java.util Base64]))

(defn- sdk-operation
  [method uri]
  (let [[{:keys [audience operations]}] (contract/match-route uri)]
    (when (= :sdk audience) (get operations method))))

(defn- read-frame
  [^Reader reader]
  (let [text (StringBuilder.)]
    (loop []

      (let [c (.read reader)]
        (cond (= c -1) (when (pos? (.length text)) (str text))
              (= c 10) (str text)
              (>= (.length text) 67108864) (throw (ex-info "stdio frame too large" {}))
              :else (do (.append text (char c)) (recur)))))))

(defn- reply!
  [^Writer writer value]
  (.write writer (str (wire/json-str value) "\n"))
  (.flush writer))

(defn dispatch
  "Answer one SDK `frame` through `handler` as `{:status :headers :content}`.
   `:content` holds the response bytes in base64. A route outside the SDK
   audience, or a stream, answers status 400. The extension host door uses it too."
  [handler frame]
  (try
    (let [method
          (some-> (get frame "method")
                  str/lower-case
                  keyword)

          uri
          (get frame "route")

          operation
          (when (string? uri) (sdk-operation method uri))]

      (if (or (nil? operation) (= :sse (:response operation)))
        {:status 400 :headers {} :content ""}
        (let [body-json (when (and (= :post method) (= "/v1/events" uri)) (get frame "body_json"))
              json? (or (contains? frame "body") (string? body-json))
              ^String text
              (cond (string? body-json) body-json
                    json? (wire/json-str (get frame "body"))
                    :else "")

              ^bytes bytes
              (if-let [encoded (get frame "content")]
                (.decode (Base64/getDecoder) ^String encoded)
                (.getBytes text java.nio.charset.StandardCharsets/UTF_8))

              request
              {:request-method method
               :uri uri
               :query-string (get frame "query")
               :headers
               (cond-> {"x-vis-protocol" (str contract/protocol-version)
                        "x-vis-min-gateway-protocol" (str contract/minimum-gateway-protocol)
                        "content-type"
                        (if json? "application/json" "application/octet-stream")
                        "content-length" (str (alength bytes))}
                 (string? (get-in frame ["headers" "x-vis-client-id"]))
                 (assoc "x-vis-client-id" (get-in frame ["headers" "x-vis-client-id"])))
               :body (ByteArrayInputStream. bytes)}

              response
              (handler request)]

          (with-open [out (ByteArrayOutputStream.)]
            (body/write-body-to-stream (:body response) response out)
            {:status (:status response)
             :headers (:headers response)
             :content (.encodeToString (Base64/getEncoder) (.toByteArray out))}))))
    (catch Throwable t
      (tel/log! {:level :error :id ::request-failed :data {:route (get frame "route")} :error t}
                "gateway stdio: unhandled request error")
      (let [{:keys [status headers] error-body :body}
            (http/error-response 500 :engine-error (or (ex-message t) (str (class t))))]
        {:status status
         :headers headers
         :content (.encodeToString (Base64/getEncoder)
                                   (.getBytes ^String error-body
                                              java.nio.charset.StandardCharsets/UTF_8))}))))

(defn serve!
  "Serve until stdin EOF. One response per request; results contain base64 bytes.
   Own the same View-to-session bridge as HTTP, so input/live Views are delivered
   to polling SDK clients. A timeout kills the owning process rather than reusing
   an ambiguously aligned pipe. Leaving this loop flushes and removes the bridge."
  [^Reader reader ^Writer writer handler]
  (view/install!)
  (let [owners (atom #{})]
    (try (reply! writer {:protocol contract/protocol-version})
         (loop []

           (when-let [line (read-frame reader)]
             (let [frame (wire/parse-json line)
                   owner (get-in frame ["headers" "x-vis-client-id"])]

               (when (string? owner) (swap! owners conj owner))
               (reply! writer (dispatch handler frame)))
             (recur)))
         (finally (doseq [owner @owners]
                    (client-extensions/detach-owner! owner))
                  (view/uninstall!)))))
