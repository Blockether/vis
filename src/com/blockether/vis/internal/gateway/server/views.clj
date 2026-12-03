(ns com.blockether.vis.internal.gateway.server.views
  "View routes: gateway capabilities, input and live views, view actions and
   client-extension calls."
  (:require [clojure.string :as str]
            [com.blockether.vis.contract.gateway :as gateway-contract]
            [com.blockether.vis.contract.view :as view-spec]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.attachment.core :as attachments]
            [com.blockether.vis.internal.extension.client :as client-extensions]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.gateway.pairing :as pairing]
            [com.blockether.vis.internal.gateway.push :as push]
            [com.blockether.vis.internal.gateway.runtime :as protocol]
            [com.blockether.vis.internal.gateway.server.http :as http]
            [com.blockether.vis.internal.gateway.server.instance :as instance]
            [com.blockether.vis.internal.gateway.server.sdk :as sdk]
            [com.blockether.vis.internal.gateway.server.transport.sse :as sse]
            [com.blockether.vis.internal.gateway.server.speech :as speech-api]
            [com.blockether.vis.internal.gateway.server.turns :as turns]
            [com.blockether.vis.internal.gateway.state :as state]
            [com.blockether.vis.internal.gateway.view :as gw-view]
            [com.blockether.vis.internal.loop :as lp]
            [com.blockether.vis.internal.speech.core :as speech]
            [com.blockether.vis.internal.util :as util]
            [com.blockether.vis.internal.view.core :as live-view]
            [ring.core.protocols :as ring-protocols])
  (:import [java.io IOException OutputStream]
           [java.nio.charset StandardCharsets]))

(defn- client-extension-handler
  [operation]
  (fn [request]
    (let [sid
          (http/path-sid request)

          owner
          (get-in request [:headers "x-vis-client-id"])

          live?
          #(boolean (instance/live-client? owner))]

      (cond (not (live?))
            (http/public-error-response 403 :client_extension_owner "A live client lease is required")
            (not (and sid (state/soul sid))) (http/session-404 (get-in request [:path-params :sid]))
            :else (try
                    (http/json-response
                      (case operation
                        :register
                        (lp/register-client-extensions! sid owner (http/body-json request) live?)

                        :detach
                        (client-extensions/detach-owned! sid owner)

                        :pending
                        (client-extensions/pending sid owner)

                        :result
                        (client-extensions/complete-request! sid
                                                              owner
                                                              (get-in request [:path-params :call_id])
                                                              (:body request)
                                                              #(turns/call-attachment-rows sid %))

                        :activity
                        (client-extensions/activity! sid
                                                     owner
                                                     (get-in request [:path-params :call_id])
                                                     (http/body-json request))))
                    (catch clojure.lang.ExceptionInfo e
                      (let [{:keys [status code manifest-field]} (ex-data e)]
                        (http/client-extension-error-response (or status 400)
                                                              (or code :invalid_client_extension)
                                                              (ex-message e)
                                                              manifest-field
                                                              nil))))))))

(defn- view-404
  [view-id]
  (http/public-error-response 404 :view-not-found "no such open View" :view_id (str view-id)))

(defn- list-input-views-handler
  "GET /v1/sessions/:sid/views/input — the typed input requests this session is
   BLOCKED on right now.

   The live `view.open` event is the fast path; this is how a client that connected
   later still finds the open form instead of watching a turn that never moves."
  [request]
  (if-let [sid (http/path-sid request)]
    (http/json-response {:requests (gw-view/input-views sid)})
    (http/session-404 (get-in request [:path-params :sid]))))

(defn- action-response
  "Apply the action in the body of `request` to View `view-id`, which the caller
   already found readable, and answer the verdict."
  [view-id request]
  (try (let [{:keys [is-accepted reason] :as outcome} (gw-view/action! view-id
                                                                       (http/body-json request))]
         (if (and (false? is-accepted) (= "unknown" reason))
           (view-404 view-id)
           (http/json-response (cond-> outcome
                                 (and (false? is-accepted) (nil? reason))
                                 (assoc :reason "invalid")))))
       (catch clojure.lang.ExceptionInfo e
         (let [{:keys [type action]} (ex-data e)]
           (if (= :vis/view-action-not-supported type)
             (http/json-response {:is-accepted false
                                  :reason "unsupported"
                                  :view-id view-id
                                  :action action})
             (let [respond (if (= :vis/view-invalid-action type)
                             http/public-error-response
                             http/error-response)]
               (respond 400 (or type :vis/view-action-refused) (ex-message e)
                        :view_id view-id :action (some-> action name))))))))

(defn- view-action-handler
  "POST /v1/sessions/:sid/views/:view-id/actions — apply one closed operator
   action to either View kind.

   The body names `action`: `submit`, `cancel`, `select`, or `interrupt`, with that
   action's payload. Kind is a property of the addressed View, never part of the
   URL. The engine owns validation and capability policy, so every surface receives
   the same verdict."
  [request]
  (let [sid
        (http/path-sid request)

        view-id
        (some-> (get-in request [:path-params :view-id])
                str
                not-empty)

        descriptor
        (when (and sid view-id) (gw-view/view-of sid view-id))]

    (cond (nil? sid) (http/session-404 (get-in request [:path-params :sid]))
          (nil? descriptor) (view-404 view-id)
          :else (action-response view-id request))))

(defn- app-door-response
  "Answer one app door call of an SDK program. A nil `sid` is the global door."
  [sid body]
  (if-not (and (map? body) (map? (get body "envelope")))
    (http/public-error-response 400
                                :invalid-request
                                "the body must be {\"owner\": name, \"envelope\": {...}}")
    (try {:status 200
          :headers {"Content-Type" "application/json"}
          :body
          (live-view/owner-app-json! sid (get body "owner") (wire/json-str (get body "envelope")))}
         (catch clojure.lang.ExceptionInfo e
           (let [{:keys [status type reason]} (ex-data e)]
             (cond
               (= 403 status)
               (http/public-error-response status type "The caller does not own this app.")
               (and reason (contains? #{:vis/view-app-door-refused :vis/view-invalid-live-view
                                        :vis/view-invalid-patch} type))
               (http/public-error-response (or status 400) type reason)
               :else (http/error-response (or status 400)
                                          (or type :vis/view-invalid-live-view)
                                          (ex-message e))))))))

(defn- app-door-handler
  "POST /v1/sessions/:sid/apps — the app door of an SDK program.

   The body is `{\"owner\": name, \"envelope\": <live envelope>}`. The answer is the
   live seam answer. The door opens only apps of this session, and it drives only
   the apps of that owner in this session."
  [request]
  (let [sid
        (http/path-sid request)

        body
        (http/body-json request)]

    (if-not (and sid (state/soul sid))
      (http/session-404 (get-in request [:path-params :sid]))
      (app-door-response (str sid) body))))

(defn- producer-owner [{:keys [owner identity]}]
  (if (= :extension (first identity)) owner (str "sdk-lease/" (second identity))))

(defn- producer-handler [op global?]
  (sdk/with-caller (case op
                     :open "sdk_view_open"
                     :patch "sdk_view_update"
                     :close-with-result "sdk_view_close"
                     :reply "sdk_view_reply"
                     :submission "sdk_view_submission"
                     :validated "sdk_view_validation"
                     :watch "sdk_view_watch"
                     nil)
    (fn [request caller body]
      (let [sid (when-not global? (str (sdk/session (get-in request [:path-params :sid]))))
            id (get-in request [:path-params :view-id])
            owner (producer-owner caller)
            dispatch (fn [envelope]
                       (binding [extension/*current-environment* {:session-id sid}]
                         (wire/parse-json (live-view/live-json! (wire/json-str envelope)
                                                               {:extension owner :context owner}))))]
        (when (and id (not (live-view/owned-live-in? sid owner id)))
          (sdk/refuse! 404 :view-not-found))
        (case op
          :open (let [view (cond-> (dissoc body "session_id" "scope" "channel_ids" "channel_id" "validators")
                             sid (assoc "session_id" sid)
                             global? (assoc "placement" "attachment" "scope" "global")
                             (and sid (contains? #{nil "session"} (get body "placement"))) (assoc "placement" "panel")
                             (nil? (get body "key")) (assoc "key" (str (random-uuid))))]
                  (http/json-response (if global? 201 200) (dispatch {"op" "open" "view" view "validators" (get body "validators")})))
          :patch (http/json-response
                   (select-keys (dispatch (merge {"op" "patch" "view_id" id "validators" (get body "validators")}
                                               (if (contains? body "ops")
                                                 {"patch" (dissoc body "validators")}
                                                 {"nodes" (get body "nodes")})))
                                ["view_id" "is_open" "seq" "result"]))
          (:close :close-with-result)
          (http/json-response (select-keys (dispatch {"op" "close" "view_id" id "ending" (or body {})})
                                           ["view_id" "is_open" "result"]))
          :state (http/json-response (dispatch {"op" "state" "view_id" id}))
          :watch (http/json-response (dispatch (assoc body "op" "watch" "view_id" id)))
          (:watch-result :unwatch)
          (http/json-response (dispatch (cond-> {"op" (name op) "view_id" id
                                                 "watch_id" (get-in request [:path-params :watch-id])}
                                          (= op :watch-result) (assoc "timeout_ms" (sdk/wait-ms request)))))
          (:reply :submission :archive :validated)
          (http/json-response (dispatch (assoc (or body {}) "op" (name op) "view_id" id)))
          :events (let [after (http/query-long request "after")
                        stream? (some #(= "text/event-stream" (-> % (str/split #";" 2) first str/trim))
                                      (str/split (get-in request [:headers "accept"] "") #","))
                        public-only? (not= "true" (get-in request [:query-params "include_validations"]))
                        read-events #(dispatch {"op" "events" "view_id" id "after" %1
                                                "timeout_ms" %2 "public_only" public-only?})]
                    (when (and (get-in request [:query-params "after"]) (not (and after (<= 0 after))))
                      (sdk/refuse! 400 :invalid-request))
                    (if stream?
                      {:status 200 :headers sse/sse-headers
                       :body (reify ring-protocols/StreamableResponseBody
                               (write-body-to-stream [_ _ out]
                                 (try
                                   (loop [cursor (or after 0)]
                                     (let [{:strs [events cursor is_open]} (read-events cursor sse/HEARTBEAT_MS)]
                                       (if (seq events)
                                         (doseq [event events]
                                           (.write ^OutputStream out (sse/encode-job-frame "view.event" event)))
                                         (.write ^OutputStream out (.getBytes ": ping\n\n" StandardCharsets/UTF_8)))
                                       (.flush ^OutputStream out)
                                       (when is_open (recur cursor))))
                                   (catch IOException _ nil))))}
                      (http/json-response (select-keys (read-events (or after 0) (sdk/wait-ms request))
                                                       ["events" "cursor" "is_open" "seq" "result"])))))))))

(def ^:private global-producer (producer-handler :open true))

(defn- global-app-door-handler
  "POST /v1/apps — the global app door of an SDK program. The body is the body of
   the session door. The door opens and drives only the global apps of that owner."
  [request]
  (let [body (http/body-json request)]
    (if (contains? body "envelope")
      (if (:vis.host/exchange request)
        (http/public-error-response 403 :permission-denied "The host uses a live producer request")
        (app-door-response nil body))
      (global-producer (assoc request :body (java.io.ByteArrayInputStream.
                                             (.getBytes ^String (wire/json-str body) StandardCharsets/UTF_8)))))))

(defn- path-view-id
  "The live view id in a file-backed resource path, only when it could BE one."
  [request]
  (some-> (get-in request [:path-params :view-id])
          parse-uuid
          str))

(defn- list-live-views-handler
  "GET /v1/sessions/:sid/views/live — the live views this session is showing
   right now, oldest first, each as the picture a surface paints. Its apps stay
   listed after they close; `archived=true` lists only the archived apps.
   `summary=true` lists each app without its body (view.json `live_view_summary`).

   The `view.open` / `view.patch` / `view.close` events are the fast path; this is
   what a client that connected later reads to recover the current picture."
  [request]
  (let [placement
        (get-in request [:query-params "placement"])

        archived
        (get-in request [:query-params "archived"])

        summary
        (get-in request [:query-params "summary"])]

    (cond (not (or (nil? placement) (contains? view-spec/placements placement)))
          (http/public-error-response 400
                               :invalid-request
                               (str "placement must be one of "
                                    (str/join ", " (sort (keys view-spec/placements)))))
          (not (contains? #{nil "true" "false"} archived))
          (http/public-error-response 400 :invalid-request "archived must be true or false")
          (not (contains? #{nil "true" "false"} summary))
          (http/public-error-response 400 :invalid-request "summary must be true or false")
          (http/path-sid request) (http/json-response {:views (gw-view/live-views
                                                                (http/path-sid request)
                                                                placement
                                                                (= "true" archived)
                                                                (= "true" summary))})
          :else (http/session-404 (get-in request [:path-params :sid])))))

(defn- view-answer
  "The answer of a read of `view`. With `since`, the reader has the view at that
   seq: it gets `patches`, the view deltas after that seq (view.json `view_delta`),
   when the gateway holds them. Else it gets the whole view."
  [request view]
  (let [since (get-in request [:query-params "since"])]
    (cond (nil? since) (http/json-response {:view view})
          (not (re-matches #"\d{1,18}" since))
          (http/public-error-response 400 :invalid-request "since must be a whole number from 0")
          :else (if-let [deltas (gw-view/deltas-since view (parse-long since))]
                  (http/json-response {:patches deltas})
                  (http/json-response {:view view})))))

(defn- live-view-handler
  "GET /v1/sessions/:sid/views/live/:view-id — one live view of this session as
   the picture a surface paints. A closed app answers too, with `is_closed`.
   `since=<seq>` asks for the changes after that seq: see [[view-answer]]."
  [request]
  (let [sid
        (http/path-sid request)

        view
        (some->> (path-view-id request)
                 (gw-view/live-view-of sid))]

    (cond (nil? sid) (http/session-404 (get-in request [:path-params :sid]))
          (nil? view) (view-404 (get-in request [:path-params :view-id]))
          :else (view-answer request view))))

(defn- list-global-apps-handler
  "GET /v1/apps — the global apps, oldest first, each as the picture a surface
   paints. A closed app stays listed; `archived=true` lists only the archived apps.
   `summary=true` lists each app without its body (view.json `live_view_summary`).
   The list is empty while the person turns global apps off. The fleet stream
   carries their `view.open`, `view.patch` and `view.close` frames."
  [request]
  (let [archived
        (get-in request [:query-params "archived"])

        summary
        (get-in request [:query-params "summary"])]

    (cond (not (contains? #{nil "true" "false"} archived))
          (http/public-error-response 400 :invalid-request "archived must be true or false")
          (not (contains? #{nil "true" "false"} summary))
          (http/public-error-response 400 :invalid-request "summary must be true or false")
          :else (http/json-response {:views (gw-view/global-apps (= "true" archived)
                                                                 (= "true" summary))}))))

(defn- global-app-handler
  "GET /v1/apps/:view-id — one global app as the picture a surface paints.
   `since=<seq>` asks for the changes after that seq: see [[view-answer]]."
  [request]
  (if-let [app (some-> (path-view-id request)
                       gw-view/global-app-of)]
    (view-answer request app)
    (view-404 (get-in request [:path-params :view-id]))))

(defn- global-app-action-handler
  "POST /v1/apps/:view-id/actions — apply one operator action to a global app."
  [request]
  (if-let [view-id (some-> (path-view-id request)
                           (#(when (gw-view/global-app-of %) %)))]
    (action-response view-id request)
    (view-404 (get-in request [:path-params :view-id]))))

(defn- live-view-log-handler
  "GET /v1/sessions/:sid/views/live/:view-id/log?node=… — one bounded page.
   `node` names the log node: a query parameter, never a path segment, because
   node ids are free text a surface chose (a Jenkins job is `folder/job`) and a
   `/` inside a path segment is refused before any route matches. `query` is
   literal and case-insensitive; `from` is a zero-based match offset, `limit`
   bounds returned lines. Answers counts and original line numbers from the
   durable record, including after the view has closed."
  [request]
  (let [sid
        (http/path-sid request)

        view-id
        (path-view-id request)

        node-id
        (get-in request [:query-params "node"])]

    (cond (nil? sid) (http/session-404 (get-in request [:path-params :sid]))
          (nil? view-id) (view-404 (get-in request [:path-params :view-id]))
          (str/blank? node-id)
          (http/public-error-response 400 :invalid-request "node must name a log node")
          :else (http/json-response (gw-view/live-log-range sid
                                                            view-id
                                                            node-id
                                                            (http/query-long request "from")
                                                            (http/query-long request "limit")
                                                            (get-in request
                                                                    [:query-params "query"]))))))

(defn- reachable-addresses
  "Every base URL this gateway answers on, most durable first (Tailscale before
   LAN — see [[pairing/candidate-hosts]]), led by the operator's `--advertise`
   address when one was given.

   A pairing QR carries the same list, but only ONCE: a phone paired at home
   picks the LAN address, keeps it, and is stranded the moment it leaves the
   house. Advertising the addresses on a live, token-gated endpoint lets an
   already-paired client discover the tailnet address and move itself, with no
   second QR. The port/scheme come from the request when the bind is unknown, so
   a tunnel sees itself correctly.

   A wildcard bind also answers on loopback, so `http://127.0.0.1:<port>` is
   offered LAST: a client on this same machine can take it instead of routing
   through the host's LAN interface. Other clients must not — there 127.0.0.1
   means themselves — so the companion switches to it only after the gateway at
   that URL reports the identity it is already connected to (#277)."
  [request]
  (let [{:keys [host port advertise]}
        @instance/server-state

        port
        (or port (:server-port request) 7890)

        scheme
        (name (or (:scheme request) :http))

        bind
        (or host "0.0.0.0")]

    (->> (concat [(pairing/advertised-url advertise port)]
                 (->> (pairing/candidate-hosts bind)
                      (remove str/blank?)
                      (map #(str scheme "://" (util/url-host %) ":" port)))
                 (when (pairing/wildcard-bind? bind) [(str scheme "://127.0.0.1:" port)]))
         (remove str/blank?)
         distinct
         vec)))

(defn- capabilities-handler
  "GET /v1/capabilities — stable feature negotiation for remote/native clients.
   Availability describes what THIS gateway can accept; device-side permissions
   remain the client's responsibility. Voice reports the SELECTED engine, every
   engine that is registered, the phase vocabulary a client may be shown, and the
   selected engine's readiness — without starting any download; `speech` answers the
   same questions for the other direction, and adds the voices each engine can speak
   in and the length at which a line becomes a job instead of a WAV on this
   connection. `protocol` carries the VERSION contract ([[protocol/handshake]]) and
   `compatibility` this gateway's verdict on the CALLER, so one request answers both
   \"what can you do\" and \"can we talk\"."
  [request]
  (let [engine
        (try (speech/default-engine :transcribe) (catch Throwable _ nil))

        voice-caps
        (merge {:enabled (boolean engine)
                :transport "audio/wav"
                :transcription "gateway-local"
                ;; the POST returns a JOB, not a transcript: a client that sees this
                ;; STREAMS the job's own progress (`/voice/jobs/:id/events`) instead of
                ;; holding a socket open for a minute or polling for a percentage. That
                ;; stream is NOT the session event log, so `:progress-event` NAMES every
                ;; frame on it — a client filters on a name it was told rather than
                ;; guessing a job from the payload's shape.
                :is-async true
                :progress "sse"
                :progress-event gateway-contract/voice-job-event
                :phases (mapv name (speech/direction-phases :transcribe))
                :model (if engine
                         (speech-api/speech-state->json (speech/readiness engine))
                         {:status "unavailable"})}
               (speech/engines-info :transcribe))

        speech-engine
        (try (speech/default-engine :synthesize) (catch Throwable _ nil))

        speech-caps
        ;; ONE actionable boolean: this machine HAS an engine that can speak. Whether a
        ;; reply is spoken belongs to the surface's voice conversation, never to a flag here.
        (merge {:is-enabled (boolean speech-engine)
                :transport "audio/wav"
                :synthesis "gateway-local"
                :is-async true
                :progress "sse"
                :progress-event gateway-contract/speech-job-event
                :phases (mapv name (speech/direction-phases :synthesize))
                ;; a short line comes back as the audio on this connection and a long one as
                ;; a job: both thresholds are published so a client never has to discover
                ;; either by being refused.
                :inline-max-chars speech-api/speech-inline-max-chars
                :max-chars speech-api/speech-max-chars
                :model (if speech-engine
                         (speech-api/speech-state->json (speech/readiness speech-engine))
                         {:status "unavailable"})}
               (speech/engines-info :synthesize))]

    (http/json-response
      {:version 1
       :protocol (protocol/handshake)
       :addresses (reachable-addresses request)
       :compatibility (protocol/gateway-verdict request)
       :session-runtime-selection true
       :session-create-client-extensions true
       :owner-turn-wait true
       :attachment-update-event gateway-contract/turn-attachment-updated-event
       :features {:chat {:enabled true}
                  :attachments {:enabled true
                                :transport "inline-base64"
                                ;; Derived, never a second list: every document or media
                                ;; type the intake keeps is offered by the picker in the same
                                ;; commit. Documents are human-only; the model receives their
                                ;; names rather than bytes.
                                :media-types (into ["image/jpeg" "image/png" "image/gif"
                                                    "image/webp" "image/bmp" "image/heic"
                                                    "image/heif" "image/avif"]
                                                   (concat (sort attachments/human-only-media-types)
                                                           (sort attachments/video-media-types)
                                                           (sort attachments/audio-media-types)))
                                :video-media-types (vec (sort attachments/video-media-types))
                                ;; A recording rides the same intake as a clip and is kept for
                                ;; the human: the model is told the file is there rather than
                                ;; handed bytes no multimodal wire has a block for.
                                :audio-media-types (vec (sort attachments/audio-media-types))
                                :max-files attachments/max-image-count
                                :max-file-bytes attachments/max-upload-image-bytes
                                :max-video-bytes attachments/max-video-bytes
                                :max-audio-bytes attachments/max-audio-bytes}
                  :voice voice-caps
                  :speech speech-caps
                  :push (push/status)}})))

(def handlers
  "Handlers for this namespace's routes, keyed by the gateway contract's `[method path]`."
  {[:get "/v1/capabilities"] capabilities-handler
   [:put "/v1/sessions/:sid/client-extensions"] (client-extension-handler :register)
   [:delete "/v1/sessions/:sid/client-extensions"] (client-extension-handler :detach)
   [:get "/v1/sessions/:sid/client-calls"] (client-extension-handler :pending)
   [:post "/v1/sessions/:sid/client-calls/:call_id/result"] (client-extension-handler :result)
   [:post "/v1/sessions/:sid/client-calls/:call_id/activity"] (client-extension-handler :activity)
   [:get "/v1/sessions/:sid/views/input"] list-input-views-handler
   [:post "/v1/sessions/:sid/views/live"] (producer-handler :open false)
   [:patch "/v1/sessions/:sid/views/live/:view-id"] (producer-handler :patch false)
   [:delete "/v1/sessions/:sid/views/live/:view-id"] (producer-handler :close false)
   [:get "/v1/sessions/:sid/views/live/:view-id/events"] (producer-handler :events false)
   [:post "/v1/sessions/:sid/views/live/:view-id/watch"] (producer-handler :watch false)
   [:get "/v1/sessions/:sid/views/live/:view-id/watch/:watch-id"] (producer-handler :watch-result false)
   [:delete "/v1/sessions/:sid/views/live/:view-id/watch/:watch-id"] (producer-handler :unwatch false)
   [:post "/v1/sessions/:sid/views/live/:view-id/validated"] (producer-handler :validated false)
   [:post "/v1/sessions/:sid/views/live/:view-id/close"] (producer-handler :close-with-result false)
   [:get "/v1/sessions/:sid/views/live/:view-id/state"] (producer-handler :state false)
   [:post "/v1/sessions/:sid/views/live/:view-id/reply"] (producer-handler :reply false)
   [:post "/v1/sessions/:sid/views/live/:view-id/submission"] (producer-handler :submission false)
   [:post "/v1/sessions/:sid/views/live/:view-id/archive"] (producer-handler :archive false)
   [:patch "/v1/apps/:view-id"] (producer-handler :patch true)
   [:delete "/v1/apps/:view-id"] (producer-handler :close true)
   [:get "/v1/apps/:view-id/events"] (producer-handler :events true)
   [:post "/v1/apps/:view-id/watch"] (producer-handler :watch true)
   [:get "/v1/apps/:view-id/watch/:watch-id"] (producer-handler :watch-result true)
   [:delete "/v1/apps/:view-id/watch/:watch-id"] (producer-handler :unwatch true)
   [:post "/v1/apps/:view-id/validated"] (producer-handler :validated true)
   [:post "/v1/apps/:view-id/close"] (producer-handler :close-with-result true)
   [:get "/v1/apps/:view-id/state"] (producer-handler :state true)
   [:post "/v1/apps/:view-id/reply"] (producer-handler :reply true)
   [:post "/v1/apps/:view-id/submission"] (producer-handler :submission true)
   [:post "/v1/apps/:view-id/archive"] (producer-handler :archive true)
   [:get "/v1/sessions/:sid/views/live"] list-live-views-handler
   [:get "/v1/sessions/:sid/views/live/:view-id"] live-view-handler
   [:get "/v1/sessions/:sid/views/live/:view-id/log"] live-view-log-handler
   [:post "/v1/sessions/:sid/apps"] app-door-handler
   [:post "/v1/sessions/:sid/views/:view-id/actions"] view-action-handler
   [:get "/v1/apps"] list-global-apps-handler
   [:post "/v1/apps"] global-app-door-handler
   [:get "/v1/apps/:view-id"] global-app-handler
   [:post "/v1/apps/:view-id/actions"] global-app-action-handler})
