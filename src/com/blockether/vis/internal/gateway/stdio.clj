(ns com.blockether.vis.internal.gateway.stdio
  "Gateway-free NDJSON transport for the Python SDK. Uses the same SDK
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
           [java.util Base64]
           [java.util.concurrent Callable ConcurrentHashMap ExecutorService Executors FutureTask TimeUnit]))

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
  (let [line (str (wire/json-str value) "\n")]
    (locking writer
      (.write writer line)
      (.flush writer))))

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
        (let [body-json (when (or (and (= :post method) (= "/v1/events" uri))
                                 (= :client_call_result (:request-schema operation)))
                          (get frame "body_json"))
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
    (catch InterruptedException t
      (throw t))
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

(defn- submit-frame!
  [^ExecutorService executor ^ConcurrentHashMap requests writer handler id frame]
  (let [work (bound-fn []
               (try (let [response (dispatch handler frame)]
                      (when (.remove requests id)
                        (reply! writer (assoc response :id id))))
                    (catch InterruptedException _ nil)))
        task (FutureTask. ^Callable (reify Callable (call [_] (work))))]
    (when (.putIfAbsent requests id task)
      (throw (ex-info "duplicate stdio request ID" {})))
    (.execute executor task)))

(defn serve!
  "Serve until stdin EOF. Frames with an ID can finish in any order. A cancel
   frame interrupts its request and suppresses its reply if it is still pending.
   Frames without an ID run in order. Own the View bridge until requests stop."
  [^Reader reader ^Writer writer handler]
  (view/install!)
  (let [owners (atom #{})
        requests (ConcurrentHashMap.)
        executor (Executors/newVirtualThreadPerTaskExecutor)]
    (try (reply! writer {:protocol contract/protocol-version :multiplex true})
         (loop []

           (when-let [line (read-frame reader)]
             (let [frame (wire/parse-json line)
                   owner (get-in frame ["headers" "x-vis-client-id"])]
               (when (string? owner) (swap! owners conj owner))
               (if-let [cancel (get frame "cancel")]
                 (when-let [^FutureTask task (.remove requests cancel)]
                   (.cancel task true))
                 (if-let [id (get frame "id")]
                   (submit-frame! executor requests writer handler id frame)
                   (reply! writer (dispatch handler frame)))))
             (recur)))
         (finally (doseq [^FutureTask task (.values requests)]
                    (.cancel task true))
                  (.shutdownNow executor)
                  (.awaitTermination executor 1 TimeUnit/SECONDS)
                  (doseq [owner @owners]
                    (client-extensions/detach-owner! owner))
                  (view/uninstall!)))))
