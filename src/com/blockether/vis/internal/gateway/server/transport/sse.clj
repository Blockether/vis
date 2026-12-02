(ns com.blockether.vis.internal.gateway.server.transport.sse
  "Concrete SSE framing for the gateway's Ring server transport."
  (:require [com.blockether.vis.contract.gateway :as gateway-contract]
            [com.blockether.vis.contract.wire :as wire])
  (:import [java.io BufferedWriter ByteArrayOutputStream OutputStream OutputStreamWriter]
           [java.nio.charset StandardCharsets]))

(def max-frame-bytes gateway-contract/max-sse-frame-bytes)

(defn- frame-bytes
  ^bytes [seq event-name body]
  (.getBytes (str (when (some? seq) (str "id: " seq "\n"))
                  "event: " event-name "\ndata: " body "\n\n")
             StandardCharsets/UTF_8))

(defn- bounded-frame-bytes
  "Write a canonical SSE frame as UTF-8. Return nil when it exceeds the limit."
  ^bytes [seq event-name body]
  (let [out (ByteArrayOutputStream. 256)
        limit (long max-frame-bytes)
        sink (proxy [OutputStream] []
               (write
                 ([b]
                  (if (bytes? b)
                    (let [^bytes b b]
                      (when (> (+ (.size out) (alength b)) limit) (throw (ex-info "SSE frame exceeds its byte limit" {:type ::frame-overflow})))
                      (.write out b 0 (alength b)))
                    (do (when (>= (.size out) limit) (throw (ex-info "SSE frame exceeds its byte limit" {:type ::frame-overflow})))
                        (.write out (int b)))))
                 ([b start length]
                  (when (> (+ (.size out) (long length)) limit) (throw (ex-info "SSE frame exceeds its byte limit" {:type ::frame-overflow})))
                  (.write out ^bytes b (int start) (int length)))))]
    (try (let [writer (BufferedWriter. (OutputStreamWriter. sink StandardCharsets/UTF_8) 128)]
           (when (some? seq)
             (.write writer "id: ")
             (.write writer (str seq))
             (.write writer "\n"))
           (.write writer "event: ")
           (.write writer (str event-name))
           (.write writer "\ndata: ")
           (wire/write-canonical-json! writer body)
           (.write writer "\n\n")
           (.close writer)
           (.toByteArray out))
         (catch clojure.lang.ExceptionInfo e
           (when-not (= ::frame-overflow (:type (ex-data e))) (throw e))))))

(defn- session-frame-bytes
  ^bytes [event]
  (bounded-frame-bytes (when-not (= "fleet" (get event "scope"))
                         (or (get event "seq") (get event "cursor")))
                       (get event "type") event))

(defn encode-frame
  "Encode each body once. Return the bytes to write and whether the body was elided."
  [event]
  (if-let [frame (session-frame-bytes event)]
    {:bytes frame :elided? (= "event.elided" (get event "type"))}
    (let [marker (if (= "event.elided" (get event "type"))
                   event
                   (gateway-contract/elided-event event "frame_size"))
          frame (or (session-frame-bytes marker)
                    (session-frame-bytes (dissoc marker "view_id" "turn_id")))]
      (when-not frame
        (throw (ex-info "SSE repair marker has invalid routing fields" {})))
      {:bytes frame :elided? true})))

(defn sse-frame
  "Render the canonical frame as text. Socket writers use [[encode-frame]]."
  ^String [event]
  (String. ^bytes (:bytes (encode-frame event)) StandardCharsets/UTF_8))

(defn encode-signal-frame
  "Frame a bounded signal whose data is already encoded as JSON."
  ^bytes [json]
  (frame-bytes nil "signal" json))

(defn encode-job-frame
  "Render current job state without a replay cursor. A large job is read by ID."
  ^bytes [^String event-name job]
  (let [job (wire/->wire job)]
    (or (bounded-frame-bytes nil event-name job)
        (bounded-frame-bytes nil event-name (assoc (select-keys job ["id"]) "is_elided" true))
        ;; The subscription already addresses the one job to read.
        (frame-bytes nil event-name "{\"is_elided\":true}"))))

(defn job-sse-frame
  "Render the job frame as text. Socket writers use [[encode-job-frame]]."
  ^String [^String event-name job]
  (String. (encode-job-frame event-name job) StandardCharsets/UTF_8))

(def HEARTBEAT_MS 15000)

(def sse-headers
  "Response headers of EVERY SSE endpoint. `no-transform` + `X-Accel-Buffering`
   are the point: intermediaries (Cloudflare tunnels, nginx) BUFFER a streaming
   body unless told not to, and a buffered stream delivers nothing until
   disconnect — which reads as \"streaming dead until refresh\" in any proxied
   client."
  {"Content-Type" "text/event-stream"
   "Cache-Control" "no-cache, no-transform"
   "X-Accel-Buffering" "no"})
