(ns com.blockether.vis.tui.client
  "HTTP/JSON/SSE client used by the standalone terminal application."
  (:require [babashka.http-client :as http]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.activity :as activity-contract]
            [com.blockether.vis.contract.gateway :as gateway-contract]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.tui.cancellation :as cancellation]
            [com.blockether.vis.tui.config :as config]
            [com.blockether.vis.tui.error :as error]
            [com.blockether.vis.tui.form :as form]
            [com.blockether.vis.tui.format :as fmt]
            [com.blockether.vis.tui.notifications :as notifications]
            [com.blockether.vis.tui.paths :as paths]
            [com.blockether.vis.tui.presentation :as presentation]
            [com.blockether.vis.tui.progress :as progress]
            [com.blockether.vis.tui.toggles :as toggles]
            [com.blockether.vis.tui.tty :as tty]
            [com.blockether.vis.tui.util :as util]
            [taoensso.telemere :as tel])
  (:import
    (java.io BufferedReader File FileOutputStream FilterInputStream InputStream InputStreamReader)
    (java.lang ProcessHandle)
    (java.net URI URLEncoder)
    (java.nio.charset StandardCharsets)
    (java.util.concurrent Semaphore)))

(def ^:private default-host "127.0.0.1")

(def ^:private default-port 7890)

(def ^:private url-env "VIS_GATEWAY_URL")

(def ^:private token-env "VIS_GATEWAY_TOKEN")

(def ^:private client-label "vis-tui")

(def ^:private health-probe-timeout-ms 3000)

(def ^:private channel-read-timeout-ms 5000)

;; The gateway may load the extensions of a project for the first time before it answers.
(def ^:private cold-load-timeout-ms 120000)

(def ^:private activity-export-timeout-ms
  "A whole retained Activity history arrives as ONE streamed text body. The
   page-sized read timeout would abandon a long session's export mid-stream,
   which reads to a user exactly like the loss this export exists to undo."
  120000)

(defonce ^:private http-client
  (delay (http/client {:follow-redirects :normal
                       :connect-timeout 2000
                       :version :http1.1
                       :request {:headers {"accept" "*/*"}}})))

(defonce ^:private target* (atom nil))

(defonce ^:private target-checked? (atom false))

;; Last answer and validator of each revalidated GET, keyed by path.
(defonce ^:private etag-cache* (atom {}))

;; Wall-clock ms of the last event that each session's stream delivered, keyed by sid.
(defonce ^:private stream-seen* (atom {}))

(defonce ^:private client-id (atom nil))

(defonce ^:private slash-cache* (atom []))

(defonce ^:private channel-listeners* (atom {}))

(defonce ^:private title-listeners* (atom {}))

(defonce ^:private release-hook-installed? (atom false))

(defonce ^:private client-finalizing? (atom false))

(defonce ^:private attach-hub
  (atom {:sessions {} :fleet {} :clock 0}))

(defonce ^:private result-waiters (atom {}))

(defn now-ms ^long [] (System/currentTimeMillis))

(defn- release-version
  []
  (or (some-> (io/resource "vis-tui/VERSION")
              slurp
              str/trim
              not-empty)
      "dev"))

(defn- protocol-headers
  []
  {"x-vis-protocol" (str gateway-contract/protocol-version)
   "x-vis-min-gateway-protocol" (str gateway-contract/minimum-gateway-protocol)
   "x-vis-client" client-label
   "x-vis-client-version" (release-version)})

(defn- remote-scheme-port [scheme] (if (= "https" scheme) 443 default-port))

(defn- target-entry
  [url token]
  (let [token
        (or (not-empty (str/trim (str token)))
            (when (nil? url)
              (let [file (io/file (paths/vis-home) "gateway.token")]
                (when (.isFile file) (not-empty (str/trim (slurp file)))))))

        raw
        (not-empty (str/trim (str (or url (str "http://" default-host ":" default-port)))))

        trimmed
        (str/replace raw #"/+$" "")

        absolute
        (if (re-find #"^[A-Za-z][A-Za-z0-9+.-]*://" trimmed) trimmed (str "http://" trimmed))

        ^URI uri
        (try (URI. absolute) (catch Exception _ nil))

        scheme
        (some-> uri
                .getScheme
                str/lower-case)

        host
        (some-> uri
                .getHost
                not-empty)

        declared-port
        (long (if uri (.getPort uri) -1))

        prefix
        (str/replace (str (when uri (.getRawPath uri))) #"/+$" "")]

    (when-not (and host (contains? #{"http" "https"} scheme))
      (throw (ex-info (str "not a gateway address: " (wire/json-str (str url)))
                      {:type :gateway/invalid-url :url (str url) :vis/user-error true})))
    (let [port (if (pos? declared-port) declared-port (remote-scheme-port scheme))]
      {:base-url (str scheme "://" host ":" port prefix)
       :host host
       :port port
       :secret (not-empty (str/trim (str token)))
       :local? (and (contains? #{"127.0.0.1" "localhost" "[::1]" "::1"} host)
                    (= absolute (System/getenv "VIS_TUI_LOCAL_GATEWAY")))})))

(defn configure!
  "Configure the gateway target. Call before any request.
   Flags override environment variables. With neither an explicit URL nor a token,
   authenticate to the default loopback gateway using ~/.vis/gateway.token when
   present. Never infer local credentials for an explicitly selected gateway."
  [{:keys [url token]}]
  (reset! target* (target-entry (or url (System/getenv url-env))
                                (or token (System/getenv token-env))))
  (reset! target-checked? false)
  (reset! etag-cache* {})
  (reset! client-id nil)
  @target*)

(defn- base-url [entry] (:base-url entry))

(defn- enc [x] (URLEncoder/encode (str x) StandardCharsets/UTF_8))

;; The open session's ID. Provider routes resolve project providers through it (#410).
(defonce ^:private context-session* (atom nil))

(defn- with-context-session
  "Add `context_session_id` for the open session, so the gateway finds its project providers."
  [path]
  (if-let [session-id @context-session*]
    (str path (if (str/includes? path "?") "&" "?") "context_session_id=" (enc session-id))
    path))

(defn- connection-failure
  [entry ^java.io.IOException cause]
  (let [endpoint
        (str (.getScheme (URI. ^String (base-url entry))) "://" (:host entry) ":" (:port entry))

        causes
        (take-while some? (iterate ex-cause cause))

        reason
        (cond (some #(or (instance? java.net.UnknownHostException %)
                         (instance? java.nio.channels.UnresolvedAddressException %))
                    causes)
              "The gateway hostname could not be resolved."
              (some #(or (instance? java.net.http.HttpTimeoutException %)
                         (instance? java.net.SocketTimeoutException %))
                    causes)
              "The gateway request timed out."
              (some #(instance? javax.net.ssl.SSLException %) causes)
              "A secure connection could not be established. Check the gateway TLS certificate."
              (some #(instance? java.net.ConnectException %) causes)
              "The connection could not be established."
              :else "Network I/O failed while contacting the gateway.")]

    ;; Transport messages can echo URLs or credentials. Keep every frame and cause
    ;; class in the diagnostic log, but never their untrusted messages.
    (tel/log! {:level :warn
               :id ::transport-failure
               :data {:endpoint endpoint :causes (mapv #(.getName (class %)) causes)}
               :msg (str/join "\n"
                              (cons (str "Gateway transport failure at "
                                         endpoint
                                         " (exception messages omitted for privacy)")
                                    (mapcat (fn [^Throwable t]
                                              (cons (.getName (class t))
                                                    (map #(str "\tat " %) (.getStackTrace t))))
                                            causes)))})
    (ex-info
      (str
        "Could not connect to the Vis gateway at " endpoint
        ".\n" reason
        "\n"
        "Check that the gateway is running. `vis-agent tui` starts a local gateway itself unless "
        "--gateway or VIS_GATEWAY_URL names one to connect to; to start one by hand, use `vis-agent gateway start`.\n"
        "Check --gateway / VIS_GATEWAY_URL and the port; for a remote gateway, check network/VPN access.\n"
        "Diagnostic log: " (paths/log-file))
      {:type :gateway/connection-failed :vis/user-error true :endpoint endpoint}
      cause)))

(defn- gw-send!
  [{:keys [secret] :as entry} method path
   {:keys [body as timeout-ms headers raw-body?] :or {as :string timeout-ms 30000}}]
  (try (http/request
         (cond-> {:client @http-client
                  :method (keyword (str/lower-case method))
                  :uri (str (base-url entry) path)
                  :timeout timeout-ms
                  :throw false
                  :as as
                  :headers (cond-> (merge
                                     (protocol-headers)
                                     headers
                                     {"Accept"
                                      (if (= as :stream) "text/event-stream" "application/json")
                                      ;; Bytes cost only on a network. The gateway that
                                      ;; this terminal started answers on loopback, where
                                      ;; compression only costs time.
                                      "Accept-Encoding" (if (:local? entry) "identity" "gzip")})
                             (seq (str secret))
                             (assoc "Authorization"
                               (str "Bearer " secret) "X-Vis-Gateway-Secret"
                               (str secret))

                             (:local? entry)
                             (assoc "X-Vis-Client-Pid" (str (.pid (ProcessHandle/current)))))}
           (some? body)
           (assoc :body (if raw-body? body (wire/json-str body)))

           (and (some? body) (not raw-body?))
           (assoc-in [:headers "Content-Type"] "application/json")))
       (catch java.io.IOException e (throw (connection-failure entry e)))))

(defn- parse-json-body
  [body]
  (or (wire/parse-json (cond (string? body) body
                             (bytes? body) (String. ^bytes body StandardCharsets/UTF_8)
                             :else (str body)))
      {}))

(defn- checked-json
  "The parsed JSON body of `response`. Throws with `:http-status` on a 4xx or 5xx."
  [response]
  (let [status
        (long (:status response))

        parsed
        (parse-json-body (:body response))

        reason
        (or (get parsed "message") (get-in parsed ["error" "message"]))]

    (when (>= status 400)
      (throw (ex-info (or reason (str "gateway HTTP " status))
                      (assoc parsed
                        :http-status status
                        :vis/user-error true))))
    parsed))

(defn- send-json-with-entry!
  ([entry method path] (send-json-with-entry! entry method path nil nil))
  ([entry method path body] (send-json-with-entry! entry method path body nil))
  ([entry method path body opts]
   (checked-json (gw-send! entry method path (assoc (or opts {}) :body body)))))

(defn- shutdown-subscriptions!
  []
  (let [{:keys [future stream]} @attach-hub]
    (when stream (try (.close ^java.io.Closeable stream) (catch Throwable _ nil)))
    (when future (future-cancel future)))
  nil)

(defn- release-client!
  []
  (when-let [cid @client-id]
    (try (send-json-with-entry! @target* "DELETE" (str "/v1/clients/" (enc cid)))
         (catch Throwable _ nil)
         (finally (reset! client-id nil)))))

(defn- ensure-release-hook!
  []
  (when (compare-and-set! release-hook-installed? false true)
    (.addShutdownHook (Runtime/getRuntime)
                      (Thread. ^Runnable
                               (fn []
                                 (reset! client-finalizing? true)
                                 (shutdown-subscriptions!)
                                 (release-client!))
                               "vis-tui-gateway-shutdown"))))

(def ^:private newer-gateway-notice-ttl-ms
  "How long the header keeps the \"a newer Vis is running the gateway\" notice: long
   enough to survive the first paint after startup, short enough that it clears
   itself instead of waiting for a dismissal nobody asked for."
  60000)

(defn- report-newer-gateway!
  "Raise the header notice when the gateway this app just probed runs a strictly
   NEWER release than this build. Protocols match, so nothing is refused and nothing
   is restarted - this notice is the only sign the human gets that a newer Vis is
   installed and already serving them."
  [{:keys [behind gateway-version client-version]}]
  (when (= "client" behind)
    (notifications/notify! (str "A newer Vis is running the gateway: "
                                gateway-version
                                " (this app runs "
                                (or client-version "an older release")
                                "). Install it with: vis-agent update")
                           :level :warn
                           :ttl-ms newer-gateway-notice-ttl-ms)))

(defn- health-probe
  [entry]
  (let [response (gw-send! entry "GET" "/healthz" {:timeout-ms health-probe-timeout-ms})]
    [(:status response) (parse-json-body (:body response))]))

(defn- check-target!
  ([entry] (check-target! entry nil))
  ([entry probe]
   (when-not @target-checked?
     (locking target-checked?
       (when-not @target-checked?
         (let [[status body] (or probe (health-probe entry))
               handshake (gateway-contract/wire->handshake (get body "protocol"))
               verdict (gateway-contract/verdict {:gateway-protocol (:protocol handshake)
                                                  :gateway-min-client (:min-client handshake)
                                                  :gateway-version (:version handshake)
                                                  :client-protocol gateway-contract/protocol-version
                                                  :client-min-gateway gateway-contract/minimum-gateway-protocol
                                                  :client-version (release-version)
                                                  :client-name client-label})]
           (when-not (and (= 200 status) (= "ok" (get body "status")))
             (throw (ex-info "gateway is unavailable"
                             {:type :gateway/unavailable :http-status status})))
           (when-not (:is-compatible verdict)
             (throw (ex-info "gateway protocol is incompatible"
                             {:type :gateway/incompatible :verdict verdict})))
           (report-newer-gateway! verdict)
           (reset! target-checked? true)))))))

(defn- target!
  []
  (let [entry (or @target* (configure! {}))]
    (check-target! entry)
    entry))

(defn- ensure-client!
  [entry]
  (when-not @client-id
    (locking client-id
      (when-not @client-id
        (let [response
              (send-json-with-entry! entry
                                     "POST"
                                     "/v1/clients"
                                     (cond-> {:kind "tui-client"}
                                       (:local? entry)
                                       (assoc :pid (.pid (ProcessHandle/current)))))

              registered-id
              (get response "client_id")]

          (when-not (seq registered-id)
            (throw (ex-info "gateway client registration returned no client_id"
                            {:type :gateway/invalid-client-registration})))
          (reset! client-id registered-id)
          (ensure-release-hook!)))))
  @client-id)

(defn- send-json!
  ([method path] (send-json! method path nil))
  ([method path body]
   (let [entry (target!)]
     (ensure-client! entry)
     (send-json-with-entry! entry method path body))))

(def ^:private etag-cache-limit 64)

(defn- revalidated-json!
  "GET `path` with the validator of its last answer. A 304 answers that kept body
   again, so an unchanged list costs no transfer and no parse on either side."
  [path]
  (let [entry
        (target!)

        _
        (ensure-client! entry)

        {:keys [etag body]}
        (get @etag-cache* path)

        response
        (gw-send! entry "GET" path {:headers (when etag {"If-None-Match" etag})})

        headers
        (:headers response)]

    (if (and etag (= 304 (:status response)))
      body
      (let [parsed (checked-json response)]
        (when-let [tag (or (get headers "etag") (get headers "ETag"))]
          (swap! etag-cache* (fn [m]
                               (assoc (if (>= (count m) (long etag-cache-limit)) {} m)
                                 path {:etag tag :body parsed}))))
        parsed))))

(defn request!
  ([method path] (request! method path {}))
  ([method path opts]
   (when-not (and (string? path) (str/starts-with? path "/"))
     (throw (ex-info "gateway request path must start with /"
                     {:type :gateway/invalid-request-path :path path})))
   (let [entry (target!)]
     (ensure-client! entry)
     (gw-send! entry
               (str/upper-case (if (keyword? method) (name method) (str method)))
               path
               opts))))

(defn session-usage
  "Read Companion's on-demand usage document. Empty usage is ready, not an error."
  [sid]
  (try (let [response (request! :get
                                (str "/v1/sessions/" (enc sid) "/usage")
                                {:timeout-ms channel-read-timeout-ms})]
         (if (= 200 (:status response))
           {:phase :ready :usage (get (wire/parse-json (:body response)) "usage")}
           {:phase :error}))
       (catch Exception _ {:phase :error})))

(defn capabilities
  "The daemon's capability document, string-keyed, or nil when it cannot answer.
   The attachment contract a channel admits file drops against comes from here."
  []
  (try (let [response (request! :get "/v1/capabilities" {:timeout-ms channel-read-timeout-ms})]
         (when (= 200 (:status response)) (wire/parse-json (:body response))))
       (catch Throwable _ nil)))

(defn session-artifacts
  "Every durable artifact `sid` has produced, string-keyed and in gateway order,
   or nil when the daemon cannot answer. nil is UNAVAILABLE — a channel must
   paint it differently from an index that is genuinely empty."
  [sid]
  (try (let [response (request! :get
                                (str "/v1/sessions/" (enc sid) "/artifacts")
                                {:timeout-ms channel-read-timeout-ms})]
         (when (= 200 (:status response))
           (vec (get (wire/parse-json (:body response)) "artifacts" []))))
       (catch Throwable _ nil)))

(defn save-artifact-text!
  "Save a human text revision under its existing filename; return the new descriptor."
  [sid iteration-id filename media-type text]
  (let [result (send-json!
                 "POST"
                 (str "/v1/sessions/" (enc sid) "/iterations/" (enc iteration-id) "/attachments")
                 {:filename filename
                  :media_type media-type
                  :base64 (.encodeToString (java.util.Base64/getEncoder)
                                           (.getBytes ^String text StandardCharsets/UTF_8))})]
    (when-not (and (integer? (get result "version")) (pos? (long (get result "version"))))
      (throw (ex-info "The artifact revision could not be saved" {})))
    result))

(def ^:private activity-incomplete-export-marker
  "The gateway appends this line to an export whose record changed mid-stream, then
   drops the connection. The bytes already written are a TRUNCATED history, so a
   body ENDING in it is no export at all. Only that exact terminal suffix marks a
   truncated stream: an operation whose own text quotes the sentence is ordinary
   history and must still be copied."
  "\n\nINCOMPLETE EXPORT: Activity changed. Reload and retry.\n")

(defn activity-page
  "ONE page of a form's durable Activity history, string-keyed, or nil when the
   daemon cannot answer. `after` is the EXCLUSIVE sequence cursor the previous
   page returned as `history.next_after`; `limit` is bounded by the contract's
   `max_page_rows`, and `query` searches every RETAINED record of that Activity,
   not the page in hand. `revision` is the revision the caller is already showing:
   the gateway refuses to continue a history that moved underneath it, which
   arrives here as `:activity-changed`. nil is UNAVAILABLE — a channel must paint
   it differently from a page that is genuinely empty."
  [sid activity-id {:keys [after limit query revision]}]
  (try
    (let [response (request! :get
                             (str "/v1/sessions/"
                                  (enc sid)
                                  "/activity/"
                                  (enc activity-id)
                                  "?after="
                                  (long (or after 0))
                                  (when limit (str "&limit=" (long limit)))
                                  (when (seq query) (str "&q=" (enc query)))
                                  (when revision (str "&revision=" (long revision))))
                             {:timeout-ms channel-read-timeout-ms})]
      (condp = (:status response) 200 (wire/parse-json (:body response)) 409 :activity-changed nil))
    (catch Throwable _ nil)))

(defn activity-export
  "The WHOLE retained history of one Activity as plain text, `:activity-changed`
   when the record moved while it streamed, or nil when the daemon cannot answer.
   The gateway streams it in one response, so a reader who asks for everything
   gets everything — never a page loop stitched here, which would race a live
   Activity and hand back a history with holes in it. A body that ends in the
   gateway's incomplete marker is exactly that race, so it is REFUSED rather than
   handed to a caller who asked for the whole record.

   `revision` pins the export to the revision the caller is showing."
  ([sid activity-id] (activity-export sid activity-id nil))
  ([sid activity-id revision]
   (try (let [response (request! :get
                                 (str "/v1/sessions/" (enc sid)
                                      "/activity/" (enc activity-id)
                                      "/export" (when revision (str "?revision=" (long revision))))
                                 {:timeout-ms activity-export-timeout-ms})]
          (condp = (:status response)
            200 (let [body (:body response)]
                  (if (str/ends-with? (str body) activity-incomplete-export-marker)
                    :activity-changed
                    body))
            409 :activity-changed
            nil))
        (catch Throwable _ nil))))

(defn- settings-query
  [target]
  (when target
    (str "scope="
         (enc (:scope target))
         (when-let [id (:target-id target)]
           (str "&target_id=" (enc (str id)))))))

(defn change-setting!
  "Apply an atomic action to a setting owned by the selected gateway target. The
   `value` action takes the chosen `value`."
  ([id action target] (send-json! "POST" "/v1/settings" (merge target {:id id :action action})))
  ([id action target value]
   (send-json! "POST" "/v1/settings" (merge target {:id id :action action :value value}))))

(defn toggle-setting!
  "Atomically flip one boolean setting in the gateway and return its refreshed
   string-keyed settings row. The gateway owns both persistence and live runtime
   fan-out; clients must not mutate a process-local toggle registry instead."
  ([id] (toggle-setting! id nil))
  ([id target] (send-json! "POST" "/v1/settings" (merge target {:id id :action "toggle"}))))

(defn setting
  "Read one gateway-owned setting, including its current value."
  ([id] (setting id nil))
  ([id target]
   (send-json! "GET"
               (str "/v1/settings/" (enc id) (when target (str "?" (settings-query target)))))))

(defn set-setting-value!
  "Set an explicit value in the gateway and return its refreshed row."
  ([id value] (set-setting-value! id value nil))
  ([id value target]
   (send-json! "POST" "/v1/settings" (merge target {:id id :action "value" :value value}))))

(defn inherit-setting!
  "Remove only this target's override; never edit its parent."
  [id target]
  (send-json! "POST" "/v1/settings" (merge target {:id id :action "inherit"})))

(defn settings
  "Every settings group the gateway serves for `channel`, in ITS order — the same
   payload the companion app renders. Clients project this catalog instead of
   re-deriving one from a process-local registry copy, which drifts the moment the
   engine or an extension registers a toggle this binary never heard of.

   With `context-session-id`, the gateway marks each row that a more specific
   scope decides for that session with `overridden_by`."
  ([] (settings :tui))
  ([channel] (settings channel nil))
  ([channel target] (settings channel target nil))
  ([channel target context-session-id]
   (send-json! "GET"
               (str "/v1/settings?channel="
                    (enc (name channel))
                    (when target (str "&" (settings-query target)))
                    (when context-session-id
                      (str "&context_session_id=" (enc (str context-session-id))))))))

(defn reload-extensions!
  "Execute trusted extension files where this target runs, then report load counts.
   A nil target reloads machine extensions only. Reading settings never executes code."
  ([] (reload-extensions! nil))
  ([target]
   (let [entry (target!)]
     (ensure-client! entry)
     (send-json-with-entry! entry
                            "POST"
                            "/v1/extensions/reload"
                            (or target {:scope "global"})
                            {:timeout-ms 120000}))))

(defn available-runtimes
  "List the runtimes this gateway can start. Return nil for a gateway without a catalog."
  []
  (let [response (request! :get "/v1/runtimes" {:timeout-ms channel-read-timeout-ms})]
    (when-not (= 404 (:status response))
      (filterv #(true? (get % "available")) (get (checked-json response) "runtimes")))))

;; The idempotency key of each create that got no answer, by its options.
(defonce ^:private unanswered-creates (atom {}))

(defn create-session!
  "POST a new session. The gateway may load the extensions of its project for the first
   time before it answers, so the request uses the cold-load timeout (#493).

   A create that got no answer can still make its session. The same create again sends
   the same idempotency key, and the gateway answers with that session, not with a
   second one. Only one retry takes the key, so two creates at the same time stay two
   sessions."
  [opts]
  (let [entry
        (target!)

        [unanswered]
        (swap-vals! unanswered-creates dissoc opts)

        idempotency-key
        (or (get unanswered opts) (str "tui:" (random-uuid)))]

    (ensure-client! entry)
    (try (send-json-with-entry! entry
                                "POST"
                                (cond-> "/v1/sessions" (:include-resume? opts) (str "?include=resume"))
                                (assoc (dissoc opts :include-resume?) :idempotency-key idempotency-key)
                                {:timeout-ms cold-load-timeout-ms})
         (catch Throwable t (swap! unanswered-creates assoc opts idempotency-key) (throw t)))))

(defn session-slashes
  "GET the gateway-owned slash catalog for `sid` and `channel`. The first call may
   initialize Python extensions in the gateway, so it uses the cold-load timeout."
  ([sid] (session-slashes sid :web))
  ([sid channel]
   (let [entry
         (target!)

         path
         (str "/v1/sessions/" (enc sid) "/slashes?channel=" (enc (name channel)))]

     (ensure-client! entry)
     (vec (get (send-json-with-entry! entry "GET" path nil {:timeout-ms cold-load-timeout-ms})
               "commands")))))

(defn session-keybindings
  "GET the C-x key bindings of the extensions of `sid`, in gateway order, each as
   `{:key :command|:action :label :group :extension}`. A gateway without the route
   answers 404, and then this answers an empty list."
  [sid]
  (try (mapv wire/->engine
             (get (send-json! "GET" (str "/v1/sessions/" (enc sid) "/keybindings")) "keybindings"))
       (catch clojure.lang.ExceptionInfo e (if (= 404 (:http-status (ex-data e))) [] (throw e)))))

(defn run-session-keybinding
  "POST one extension run binding of `sid`: `run` is the `{:extension :group :key}`
   that `keymap/merge-keybindings` keeps. Answers the function's result,
   `{:status \"ok\"|\"error\" :title :body}`."
  [sid {:keys [extension group key]}]
  (wire/->engine (send-json! "POST"
                             (str "/v1/sessions/" (enc sid) "/keybindings/run")
                             (cond-> {:extension extension :key key}
                               group
                               (assoc :group group)))))

(defn soul
  ([sid] (soul sid nil))
  ([sid include]
   (try (send-json! "GET" (cond-> (str "/v1/sessions/" (enc sid))
                           include (str "?include=" (name include))))
        (catch clojure.lang.ExceptionInfo e
          (when-not (= 404 (:http-status (ex-data e))) (throw e))))))

(defn- session-window-path
  "The path of ONE window of the session list.

   `opts` names the cut: `:limit` rows, `:after` the cursor of the last row already held,
   `:root` one project's column, `:project-id` one project's tab set, `:id-prefix` the
   session a short id names, `:ids` exactly the rows those ids name, `:grouped` `:aside`
   the gateway's own split between a project's GROUPS and the loose sessions under them.
   `:dirty` names this terminal's unsent composer drafts, including empty sessions.
   `:shelf-limit` is the number of rows of ONE group shelf that the reader paints: the
   gateway then sends only those rows of each shelf and counts the rest in `grouped_rest`.
   The gateway owns the ordering, so a caller that wants ten rows asks for ten instead of
   downloading the fleet to slice it locally - and a read that names no cut and no limit
   is answered with the head window, never the fleet."
  [{:keys [limit after root project-id id-prefix ids dirty grouped archived group-limit
           group-offset shelf-limit]}]
  (let [qs (->> [(when limit (str "limit=" (enc limit)))
                 (when (seq (str after)) (str "after=" (enc after)))
                 (when (seq (str root)) (str "root=" (enc root)))
                 (when (seq (str project-id)) (str "project_id=" (enc project-id)))
                 (when (seq (str id-prefix)) (str "id_prefix=" (enc id-prefix)))
                 (when (seq ids) (str "ids=" (enc (str/join "," (map str ids)))))
                 (when (seq dirty) (str "dirty=" (enc (str/join "," (sort (map str dirty))))))
                 (when grouped (str "grouped=" (enc (name grouped))))
                 (when archived (str "archived=" (enc (name archived))))
                 (when group-limit (str "group_limit=" (enc group-limit)))
                 (when group-offset (str "group_offset=" (enc group-offset)))
                 (when shelf-limit (str "shelf_limit=" (enc shelf-limit)))]
                (remove nil?)
                (str/join "&"))]
    (cond-> "/v1/sessions"
      (seq qs)
      (str "?" qs))))

(defn list-sessions
  "The ROWS of one window of the session list, in the gateway's own order. `opts` names
   the cut - see `session-window-path`."
  [opts]
  (get (send-json! "GET" (session-window-path opts)) "sessions"))

(defn- session-group-page
  [body]
  {:groups (vec (get body "groups"))
   :total (long (or (get body "total") 0))
   :session-total (long (or (get body "session_total") 0))
   :has-more (boolean (get body "has_more"))})

(defn list-sessions-page
  "One window of the session list WITH the walk that continues it:
   `{:sessions rows :grouped rows :next-cursor str-or-nil :has-more bool :total n}`.

   `opts` names the cut (`session-window-path`). A surface that pages - the session picker
   - holds this window and asks for the next one with `:after` `:next-cursor`, so a list of
   a thousand sessions is read a screen at a time instead of downloaded whole.

   With `:grouped :aside` the sessions a human FILED in a group leave that window and come
   back COMPLETE under `:grouped`, while `:total`, `:next-cursor` and `:has-more` describe
   the loose sessions alone. A group is a shelf a surface paints whole, however deep in the
   fleet its rows sit. A project head also carries `:session-group-page` when the gateway
   supplies it. Without `:grouped :aside`, `:grouped` is empty.

   With `:shelf-limit` each shelf holds only its first rows, and `:grouped-rest` holds the
   wire counts (`group_id`, `sessions`, `live`, `awaiting`, `unread`, `stopped`) of the
   rows that each longer shelf did not send."
  [opts]
  (let [body (revalidated-json! (session-window-path opts))]
    {:sessions (vec (get body "sessions"))
     :grouped (vec (get body "grouped"))
     :grouped-rest (vec (get body "grouped_rest"))
     :session-group-page (some-> (get body "session_group_page") session-group-page)
     :awaiting (vec (get body "awaiting"))
     :next-cursor (get body "next_cursor")
     :has-more (boolean (get body "has_more"))
     :total (get body "total")}))

(defn- session-match
  "A row's wire `match` in engine keys, tagged with the row's `id`."
  [id m]
  {:id id
   :rank (long (or (get m "rank") 0))
   :in-title? (boolean (get m "is_in_title"))
   :in-request? (boolean (get m "is_in_request"))
   :in-reply? (boolean (get m "is_in_reply"))
   :in-thinking? (boolean (get m "is_in_thinking"))
   :request-snippet (get m "request_snippet")
   :reply-snippet (get m "reply_snippet")
   :hits (mapv (fn [h]
                 {:side (keyword (or (get h "side") "reply"))
                  :request-kind (some-> (get h "request_kind") keyword)
                  :council (get h "council")
                  :snippet (get h "snippet")
                  :at (get h "at")})
               (or (get m "hits") []))})

(defn search-sessions
  "GET /v1/sessions/actions/search - THE session search, one answer for every surface:
   `{:sessions rows :matches [match ...] :total n :next-cursor str-or-nil :has-more bool}`.

   A blank `query` answers the RECENTS: every listed session, freshest content first. A
   query answers the sessions whose title or transcript matches it, in that same order.
   `:sessions` are list rows exactly as `list-sessions-page` answers them, so a surface
   paints a hit without fetching it first. `:matches` follows the rows, one per matched
   row: `{:id str :rank 0-3 :in-title? bool :in-request? bool :in-reply? bool
   :in-thinking? bool :request-snippet str :reply-snippet str
   :hits [{:side :request|:reply|:thinking :snippet str :at ms}]}`. `:rank` (0 best)
   says WHERE the query hit; it is never the order. `opts`: `:limit` rows, `:after` the
   `:next-cursor` of the previous answer, `:archived` `:exclude`, `:include` or `:only`.
   `:root`, `:project-id` and `:group-ids` restrict the search before paging. Group ids
   select their union, nil means every group and an empty collection selects nothing.
   `:dirty` includes and prioritizes this terminal's unsent composer drafts."
  ([query] (search-sessions query {}))
  ([query {:keys [limit after archived root project-id group-ids dirty]}]
   (let [qs
         (->> [(str "q=" (enc (str/trim (str query)))) (when limit (str "limit=" (enc limit)))
               (when (seq (str after)) (str "after=" (enc after)))
               (when archived (str "archived=" (enc (name archived))))
               (when (some? root) (str "root=" (enc root)))
               (when (some? project-id) (str "project_id=" (enc project-id)))
               (when (some? group-ids) (str "group_ids=" (enc (str/join "," (sort group-ids)))))
               (when (seq dirty) (str "dirty=" (enc (str/join "," (sort (map str dirty))))))]
              (remove nil?)
              (str/join "&"))

         body
         (send-json! "GET" (str "/v1/sessions/actions/search?" qs))

         rows
         (vec (get body "sessions"))]

     {:sessions rows
      :matches (into []
                     (keep (fn [row]
                             (some->> (get row "match")
                                      (session-match (get row "id")))))
                     rows)
      :total (get body "total")
      :next-cursor (get body "next_cursor")
      :has-more (boolean (get body "has_more"))})))

(defn close-session! [sid] (send-json! "DELETE" (str "/v1/sessions/" (enc sid))))

;; --- Projects (cross-channel) + movable project sessions + ownership (V6/V7) ---

(defn list-projects
  "GET /v1/projects — projects are CROSS-CHANNEL. `opts`: :owner (string),
   :archived (`:exclude` (the default), `:include` or `:only` — the gateway's
   one archive vocabulary). Returns the :projects vector."
  ([] (list-projects nil))
  ([{:keys [owner archived]}]
   (let [qs
         (->> [(when owner (str "owner=" (enc owner)))
               (when (and archived (not= :exclude archived)) (str "archived=" (name archived)))]
              (remove nil?)
              (str/join "&"))

         path
         (cond-> "/v1/projects"
           (seq qs)
           (str "?" qs))]

     (get (send-json! "GET" path) "projects"))))

(defn project-search-catalog
  "The projects and their groups for search, including the archive. Older gateways omit groups."
  []
  (let [body (send-json! "GET" "/v1/projects?archived=include&include=groups")]
    {:projects (vec (get body "projects"))
     :session-groups (get body "session_groups")}))

(defn projects-overview
  "GET /v1/projects/overview — every project with its counts plus the gateway's
   totals, in one answer (`state/projects-overview`). `:dirty` names local unsent drafts."
  ([] (projects-overview {}))
  ([{:keys [dirty]}]
   (revalidated-json! (str "/v1/projects/overview"
                           (when (seq dirty)
                             (str "?dirty=" (enc (str/join "," (sort (map str dirty))))))))))

(defn create-project! [opts] (send-json! "POST" "/v1/projects" opts))

(defn ensure-project-for-root!
  "POST /v1/projects/actions/ensure — get-or-create the project bound to canonical
   workspace `root` (a project IS a TUI tab set). `name` seeds a fresh project.
   Returns the project."
  ([root] (ensure-project-for-root! root nil))
  ([root name]
   (send-json! "POST"
               "/v1/projects/actions/ensure"
               (cond-> {:root (str root)}
                 (not-empty (str name))
                 (assoc :name (str name))))))

(defn update-project! [pid opts] (send-json! "PATCH" (str "/v1/projects/" (enc pid)) opts))

(defn delete-project!
  "DELETE /v1/projects/:pid. Default: member sessions scatter back to
   project-less. With `{:is-recursive? true}` every member session is deleted
   too, and the response names the deleted ids."
  ([pid] (delete-project! pid nil))
  ([pid {:keys [is-recursive?]}]
   (send-json! "DELETE"
               (cond-> (str "/v1/projects/" (enc pid))
                 is-recursive?
                 (str "?is_recursive=true")))))

(defn assign-project!
  "Assign a session to a project (nil clears / removes from project). Returns the soul."
  [sid pid]
  (send-json! "PATCH" (str "/v1/sessions/" (enc sid)) {:project_id (when pid (str pid))}))

(defn set-session-favorite!
  "Star or unstar a session. The GATEWAY owns the mark: it allocates the rank
   (`session_soul.favorite_rank`) and echoes the soul, so this terminal and the
   app cannot disagree about which sessions a human starred. Returns the soul."
  [sid is-favorite]
  (send-json! "PATCH" (str "/v1/sessions/" (enc sid)) {:is_favorite (boolean is-favorite)}))

(defn set-session-title!
  "Rename a saved session. The gateway rejects empty names and returns the updated soul."
  [sid title]
  (send-json! "PATCH" (str "/v1/sessions/" (enc sid)) {:title title}))

(defn set-session-tools!
  "Replace the tool list of a saved session. The gateway validates the names against the
   project of the session and returns the updated soul."
  [sid tools]
  (send-json! "PATCH" (str "/v1/sessions/" (enc sid)) {:tools (vec tools)}))

(defn set-session-archived!
  "Archive or unarchive a saved session; the gateway refuses busy turns and echoes the soul."
  [sid archived?]
  (send-json! "PATCH" (str "/v1/sessions/" (enc sid)) {:archived (boolean archived?)}))

(defn reorder-project-sessions!
  "Persist a project's manual session order in one gateway call. Loose named
   sessions are adopted atomically; guests owned by another project are not moved."
  [pid session-ids]
  (send-json! "PATCH" (str "/v1/projects/" (enc pid) "/sessions") {:order (mapv str session-ids)}))

;; --- Session groups: named, coloured divisions inside one project ---

(defn list-session-groups
  "GET /v1/session-groups - the groups of ONE project, in the order a human put
   them in. `opts` names the project by :project-id, or by the workspace :root a
   client already holds (a read never creates a project). Returns the :groups
   vector; a project without groups simply has none."
  [{:keys [project-id root owner archived]}]
  (let [qs (->> [(when project-id (str "project=" (enc project-id)))
                 (when (and (nil? project-id) root) (str "root=" (enc root)))
                 (when owner (str "owner=" (enc owner)))
                  (when archived (str "archived=" (enc (name archived))))]
                (remove nil?)
                (str/join "&"))]
    (get (send-json! "GET"
                     (cond-> "/v1/session-groups"
                       (seq qs)
                       (str "?" qs)))
         "groups")))

(defn list-session-groups-page
  "One stored-order window of the project's groups, including the archive view."
  [{:keys [project-id root archived limit offset]}]
  (let [qs
        (->> [(when project-id (str "project=" (enc project-id)))
              (when (and (nil? project-id) root) (str "root=" (enc root)))
              (when archived (str "archived=" (enc (name archived))))
              (when limit (str "limit=" (enc limit)))
              (when (some? offset) (str "offset=" (enc offset)))]
             (remove nil?)
             (str/join "&"))

        body
        (revalidated-json! (str "/v1/session-groups?" qs))]

    (session-group-page body)))

(defn create-session-group!
  "POST /v1/session-groups - create a group inside a project named by :project-id
   or :root. :name is required and unique within the project; :color is a palette
   TOKEN, never a hex string. Returns the group."
  [{:keys [name color project-id root]}]
  (send-json! "POST"
              "/v1/session-groups"
              (cond-> {:name name}
                color
                (assoc :color color)

                project-id
                (assoc :project_id (str project-id))

                (and (nil? project-id) root)
                (assoc :root root))))

(defn update-session-group!
  "PATCH /v1/session-groups/:gid - rename, recolour or archive one group."
  [gid {:keys [name color] :as fields}]
  (send-json! "PATCH"
              (str "/v1/session-groups/" (enc gid))
              (cond-> {}
                name
                (assoc :name name)

                color
                (assoc :color color)

                (contains? fields :archived)
                (assoc :archived (boolean (:archived fields))))))

(defn delete-session-group!
  "DELETE /v1/session-groups/:gid - drop a group. `mode` says what becomes of its
   members: `:detach` (the default) sends them back to the project's ungrouped
   rows; `:with-sessions` deletes them together with the group."
  ([gid] (delete-session-group! gid :detach))
  ([gid mode]
   (send-json!
     "DELETE"
     (str "/v1/session-groups/" (enc gid) (when (= :with-sessions mode) "?sessions=delete")))))

(defn assign-session-group!
  "PUT /v1/sessions/:sid/group - file a session under a group; a nil `gid` leaves
   it ungrouped inside its project. Returns the refreshed soul."
  [sid gid]
  (send-json! "PUT" (str "/v1/sessions/" (enc sid) "/group") {:group_id (when gid (str gid))}))

(defn mark-session-read!
  "PUT /v1/sessions/:sid/read - report that every answer this session has
   produced has been seen. The gateway keeps the mark, so the same read
   clears what every other surface calls new."
  [sid]
  (send-json! "PUT" (str "/v1/sessions/" (enc sid) "/read") {}))

(defn release-session-runtime!
  "Best-effort release of one session runtime through the configured gateway."
  [sid]
  (when sid
    (try (send-json! "POST" (str "/v1/sessions/" (enc sid) "/release")) (catch Throwable _ nil))))

(defn release-session!
  "Release one session runtime and this app's gateway lease."
  [sid]
  (release-session-runtime! sid)
  (release-client!))

(defn get-turn
  [sid tid]
  (try (send-json! "GET" (str "/v1/sessions/" (enc sid) "/turns/" (enc tid)))
       (catch clojure.lang.ExceptionInfo e
         (when-not (= 404 (:http-status (ex-data e))) (throw e)))))

(defn queued-turns
  "Read the current queue and its pause state without loading turn history."
  [sid]
  (send-json! "GET" (str "/v1/sessions/" (enc sid) "/turns?status=queued")))

(defn list-turns [sid] (get (send-json! "GET" (str "/v1/sessions/" (enc sid) "/turns")) "turns"))

(defn transcript
  "Every turn of `sid`, hydrated. UNBOUNDED — the whole session is listed AND
   hydrated, which on a long session is seconds of work and megabytes of JSON.
   Prefer `transcript-page` for anything interactive."
  [sid]
  (get (send-json! "GET" (str "/v1/sessions/" (enc sid) "/transcript")) "turns"))

(defn transcript-page
  "Read one transcript window. `:descriptors-only?` leaves media bytes in the store."
  [sid {:keys [limit offset descriptors-only?]}]
  (let [qs (cond-> []
             (some? limit)
             (conj (str "limit=" (enc limit)))

             (some? offset)
             (conj (str "offset=" (enc offset)))

             descriptors-only?
             (conj "attachments=descriptors"))]
    (send-json! "GET"
                (str "/v1/sessions/" (enc sid)
                     "/transcript" (when (seq qs) (str "?" (str/join "&" qs)))))))

(defn turn-trace
  "Canonical wire iterations of ONE persisted turn (nil when the id is
   unknown to the daemon)."
  [sid tid]
  (get (send-json! "GET" (str "/v1/sessions/" (enc sid) "/turns/" (enc tid) "/trace"))
       "iterations"))

(defn- pref<-wire
  "Project the wire model pref `{\"provider\" \"model\"}` into the engine-shaped
   `{:provider :model}` map every channel's model UI consumes — the ONE exit
   where this wire value becomes engine data."
  [m]
  (when m {:provider (get m "provider") :model (get m "model")}))

(defn- session-model-answer
  "One `GET /v1/sessions/:sid/model` round-trip as `{:pick :default}`: the
   session's own pinned pref, and the default pair that its turns use without a
   pin. The default follows the project's `.vis/config.yml` overlay, which the
   global router default does not show (issue #311)."
  [sid]
  (let [answer (send-json! "GET" (str "/v1/sessions/" (enc sid) "/model"))]
    {:pick (pref<-wire (get answer "model")) :default (pref<-wire (get answer "default"))}))

(defn session-model [sid] (:pick (session-model-answer sid)))

(defonce ^:private session-model-cache (atom {}))

(defonce ^:private session-model-refreshing (atom #{}))

(defn refresh-session-model!
  "Single-flight background read of the model pref of `sid` into the cache. The
   daemon round-trip blocks, so it never runs on the render thread. Errors keep
   the last-known value. Call it when a session stream opens or reconnects, and
   after an extension reload."
  [sid]
  (let [k
        (str sid)

        [old _]
        (swap-vals! session-model-refreshing conj k)]

    (when-not (contains? old k)
      (future (try (let [{:keys [pick default]} (session-model-answer sid)]
                     (swap! session-model-cache assoc k {:at (now-ms) :val pick :default default}))
                   (catch Throwable _ nil)
                   (finally (swap! session-model-refreshing disj k)))))))

(defn session-model-cached
  "Footer-frequency read of the session's model pref, a pure cache read that
   never sends a request (issue #29). Paint must not send HTTP: a TTL refresh
   from paint sent about 72 reads a minute while a turn streamed.
   `refresh-session-model!` fills the entry when the stream opens or reconnects.
   `set-session-model!` and `note-session-model!` write through, so a pick from
   any client shows on the next frame."
  [sid]
  (some->> sid
           str
           (get @session-model-cache)
           :val))

(defn note-session-model!
  "Write a `session.model_updated` pref of `sid` through into the cache. A nil
   pref clears the pin, so the footer falls back to the default."
  [sid pref]
  (swap! session-model-cache update (str sid) assoc :at (now-ms) :val pref)
  nil)

(defn session-default-model-cached
  "The default `{:provider :model}` that the turns of session `sid` use without
   a pin, or nil before the first refresh. A project `.vis/config.yml` overlay
   can set this default, and the global router default does not show it
   (issue #311).

   A pure cache read without a refresh: it shares the `session-model-cached`
   entry, which `refresh-session-model!` fills."
  [sid]
  (some->> sid
           str
           (get @session-model-cache)
           :default))
(defn mcp-app-url
  "The address that opens MCP App attachment `idx` of iteration `iid` in session
   `sid` full screen in the web app. The fragment has a one-time launch code, so
   the browser connects to the gateway without a saved token, and the route of the
   app. A browser never sends the fragment to a server."
  [sid iid idx]
  (let [entry
        (target!)

        body
        (send-json! "POST" "/v1/web/launches")

        code
        (some-> (get body "code")
                str
                not-empty)

        gateway-id
        (some-> (get body "gateway_id")
                str
                not-empty)]

    (when-not (and code gateway-id)
      (throw (ex-info "the gateway gave no web launch code" {:type :gateway/no-web-launch})))
    (str (base-url entry)
         "/#launch=" (enc code)
         "&gw=" (enc gateway-id)
         ;; The web app reads the session path with `decodeURIComponent`, which
         ;; keeps a `+`: a space in the path is `%20`.
         "&open=" (enc (str "#/s/" (str/replace (enc sid) "+" "%20")
                            "?app=" (enc (str iid "/" idx)))))))

(defn iteration-attachment-bytes
  "Raw bytes (a byte-array) of ONE outbound artifact — iteration `iid`, its 0-based
   `idx` in the iteration's ordered attachment list — fetched from the daemon's
   attachment byte endpoint, or nil (404 / no bytes). The lazy-fetch companion to
   a live `iteration.completed` attachment descriptor: a client sees `{:index
   :media_type …}` on the frame, then pulls the bytes here. HISTORY resolves the
   same way (the trace iteration's `:id` + attachment index)."
  [sid iid idx]
  (let [entry
        (target!)

        _
        (ensure-client! entry)

        path
        (str "/v1/sessions/" (enc sid) "/iterations/" (enc iid) "/attachments/" idx)

        response
        (gw-send! entry "GET" path {:as :bytes})]

    (when (< (long (:status response)) 400) (:body response))))

(defn iteration-attachment-to-file!
  "Stream ONE attachment of iteration `iid`, at 0-based `idx`, into the local file
   `target` in 64 KiB chunks. Returns true when the file is complete, false when the
   gateway answers 4xx or 5xx. Use it for a reference attachment (#450): the gateway
   streams that file from its disk, and it can be larger than the memory of this process.
   A failed copy deletes `target`, so a partial file never looks complete."
  [sid iid idx ^File target]
  (let [entry
        (target!)

        _
        (ensure-client! entry)

        path
        (str "/v1/sessions/" (enc sid) "/iterations/" (enc iid) "/attachments/" idx)

        response
        (gw-send! entry "GET" path {:as :stream})]

    (with-open [^InputStream in (:body response)]
      (if (< (long (:status response)) 400)
        (try (with-open [out (FileOutputStream. target)]
               (io/copy in out :buffer-size 65536))
             true
             (catch Throwable t (.delete target) (throw t)))
        false))))

(defn local-gateway?
  "True when the gateway runs on this machine: `vis-agent tui` started it on loopback.
   A path that the gateway reports then names a file that this process can open."
  []
  (boolean (:local? @target*)))

(defn set-session-model!
  "PATCH the session's model pref in the daemon. Writes the returned pref
   straight through into the `session-model-cached` snapshot so the footer
   chip flips on the very next frame instead of waiting out the cache TTL."
  [sid provider model]
  (let [answer
        (send-json! "PATCH"
                    (str "/v1/sessions/" (enc sid) "/model")
                    {:provider provider :model model})

        pref
        (pref<-wire (get answer "model"))]

    (swap! session-model-cache assoc
      (str sid)
      {:at (now-ms) :val pref :default (pref<-wire (get answer "default"))})
    pref))

;; ── Headless provider OAuth ────────────────────────────────────────────────
;; These mirror `POST /v1/providers/:id/auth/{start,complete,poll,cancel}` and
;; `/logout`. Every one of them is a THIN pass-through: the daemon owns the
;; PKCE verifier, the device code, the token exchange, and the credential file.
;; A client only ever sees what it must SHOW the user (URL, user code) and the
;; verdict. This is what lets a remote client — the companion app, or a TUI
;; attached to a gateway on another machine — sign a provider in
;; WITHOUT the provider extension on its own classpath.

(defn provider-auth-start!
  "Begin OAuth for `provider-id`. Returns the string-keyed wire flow
   (`flow_id`, `kind`, `url`, `user_code`, `verification_uri`, `interval_ms`,
   `instructions`) or nil when the daemon refused."
  [provider-id]
  (send-json! "POST"
              (with-context-session (str "/v1/providers/" (enc (name provider-id)) "/auth/start"))))

(defn provider-auth-complete!
  "Finish a `pkce` flow with the redirect URL the user pasted back."
  [provider-id flow-id redirect-url]
  (send-json! "POST"
              (str "/v1/providers/" (enc (name provider-id)) "/auth/complete")
              {:flow_id flow-id :redirect_url redirect-url}))

(defn provider-auth-submit-key!
  "Finish an `api-key` flow: hand the key the user typed to the DAEMON, which
   persists it in ITS OWN config. The calling process never writes the
   credential — same boundary as OAuth."
  [provider-id flow-id api-key]
  (send-json! "POST"
              (str "/v1/providers/" (enc (name provider-id)) "/auth/complete")
              {:flow_id flow-id :api_key api-key}))

(defn provider-auth-poll!
  "Read a `device` flow's verdict: `pending`, `ok`, or `error`. Never blocks."
  [provider-id flow-id]
  (send-json! "POST"
              (str "/v1/providers/" (enc (name provider-id)) "/auth/poll")
              {:flow_id flow-id}))

(defn provider-auth-cancel!
  "Forget an abandoned flow. Idempotent."
  [provider-id flow-id]
  (send-json! "POST"
              (str "/v1/providers/" (enc (name provider-id)) "/auth/cancel")
              {:flow_id flow-id}))

(defn provider-logout!
  "Clear `provider-id`'s persisted credentials IN THE DAEMON."
  [provider-id]
  (send-json! "POST"
              (with-context-session (str "/v1/providers/" (enc (name provider-id)) "/logout"))))

(defn provider-remove!
  "DELETE /v1/providers/:id — drop `provider-id` from the fleet IN THE DAEMON,
   credential included. Removal is the daemon's to do because it owns BOTH the
   config file and the token file: a row dropped while its credential stays on
   disk comes straight back as an authenticated preset. Idempotent — `is_removed`
   is false when the id was not in the persisted fleet."
  [provider-id]
  (send-json! "DELETE" (str "/v1/providers/" (enc (name provider-id)))))

;; ── MCP servers ────────────────────────────────────────────────────────────────
;; MCP is configured and RUN on the gateway: it owns the connection pool, the
;; child processes, and the OAuth tokens. A channel only inspects that inventory,
;; toggles/kills a server, and drives the headless auth legs — exactly the same
;; boundary as provider auth above.

(defn mcp-servers
  "Sanitized MCP inventory (string-keyed rows: `name`, `transport`, `enabled`,
   `is_connected`, `is_managed`, `is_killed`, `tools`, `is_authorized`, …)."
  ([] (mcp-servers nil))
  ([target]
   (vec (get (send-json! "GET"
                         (str "/v1/mcp/servers" (when target (str "?" (settings-query target)))))
             "servers"))))

(defn mcp-save-server!
  "Create or replace a gateway-managed server. `spec` is the string-keyed wire
   spec (`transport`, `command`/`args`/`cwd`/`env`, or `url`/`headers`, plus the
   optional `enabled` and `timeout_ms`). The DAEMON validates it, persists it in
   its own machine state, and reconnects — nothing is written on this side, so a
   TUI attached to a REMOTE gateway adds servers exactly like the app does.

   Secrets survive an omitting save: see `mcp.core/with-preserved-secrets`.
   Returns the saved sanitized row."
  ([server spec] (mcp-save-server! server spec nil))
  ([server spec target]
   (send-json! "POST" "/v1/mcp/servers" (merge target {:name server :server spec}))))

(defn mcp-test-server!
  "Connect a CANDIDATE spec without saving it and return `{name, is_connected,
   tools}`. The gateway opens and closes the connection, so a bad command or an
   unreachable endpoint is reported before it is ever persisted."
  ([server spec] (mcp-test-server! server spec nil))
  ([server spec target]
   (send-json! "POST" "/v1/mcp/servers/actions/test" (merge target {:name server :server spec}))))

(defn mcp-kill-server!
  "Stop a server NOW and hold it down until it is started again. Runtime only —
   nothing in the user's config changes."
  [server]
  (send-json! "POST" (str "/v1/mcp/servers/" (enc server) "/actions/kill")))

(defn mcp-start-server!
  "Release a kill and connect the server again."
  [server]
  (send-json! "POST" (str "/v1/mcp/servers/" (enc server) "/actions/start")))

(defn mcp-set-server-enabled!
  "Persist a server's on/off switch in the gateway's own state."
  ([server enabled] (mcp-set-server-enabled! server enabled nil))
  ([server enabled target]
   (send-json! "POST"
               (str "/v1/mcp/servers/" (enc server) "/actions/enable")
               (merge target {:enabled (boolean enabled)}))))

(defn mcp-delete-server!
  ([server] (mcp-delete-server! server nil))
  ([server target]
   (send-json!
     "DELETE"
     (str "/v1/mcp/servers/" (enc server) (when target (str "?" (settings-query target)))))))

(defn mcp-auth-start!
  "Begin headless OAuth for an HTTP MCP server. Returns the wire flow
   (`flow_id`, `kind`, `url`, `redirect_uri`, `expires_at_ms`, `status`)."
  ([server] (mcp-auth-start! server nil))
  ([server target]
   (send-json! "POST" (str "/v1/mcp/servers/" (enc server) "/auth/start") target)))

(defn mcp-auth-complete!
  "Finish a flow with the redirect URL the user pasted back (or a bare code)."
  [server flow-id input]
  (send-json! "POST"
              (str "/v1/mcp/servers/" (enc server) "/auth/complete")
              {:flow_id flow-id :input input}))

(defn mcp-auth-poll!
  "Read a flow's verdict without blocking: `pending`, `ok`, or `error`."
  [server flow-id]
  (send-json! "POST" (str "/v1/mcp/servers/" (enc server) "/auth/poll") {:flow_id flow-id}))

(defn mcp-auth-cancel!
  [server flow-id]
  (send-json! "POST" (str "/v1/mcp/servers/" (enc server) "/auth/cancel") {:flow_id flow-id}))

(defn mcp-auth-logout!
  "Forget the gateway's persisted OAuth tokens for a server."
  ([server] (mcp-auth-logout! server nil))
  ([server target]
   (send-json! "POST" (str "/v1/mcp/servers/" (enc server) "/auth/logout") target)))

(defn- decode-workspace
  "The gateway serves the workspace in THE canonical string-keyed wire shape
   (`wire/canonical`) on BOTH transports, so the remote client passes it through
   VERBATIM — one representation, no re-hydration."
  [w]
  w)

(defn session-workspace-info
  [sid]
  (decode-workspace (get (send-json! "GET" (str "/v1/sessions/" (enc sid) "/workspace"))
                         "workspace")))

(defn fork-points
  "Lean, oldest-first turn rows at which `sid` can be forked. `:answer` is the start
   of the turn's answer as Markdown, cut by the gateway, or nil."
  [sid]
  (mapv (fn [index row]
          {:id (get row "turn_id")
           :position (inc (long index))
           :user-request (get row "request")
           :request-kind (some-> (get row "request_kind") keyword)
           :council (get row "council")
           :created-at (get row "created_at")
           :answer (get row "answer")})
        (range)
        (get (send-json! "GET" (str "/v1/sessions/" (enc sid) "/forks")) "turns")))

(defn fork-session!
  "Fork `sid` through `turn-id`; nil means the whole session."
  ([sid] (fork-session! sid nil))
  ([sid turn-id]
   (get (send-json! "POST"
                    (str "/v1/sessions/" (enc sid) "/forks")
                    (cond-> {}
                      turn-id
                      (assoc :through_turn_id (str turn-id))))
        "session")))

(defn submit-turn!
  [sid opts]
  (let [res (send-json! "POST" (str "/v1/sessions/" (enc sid) "/turns") opts)]
    (if (get res "turn_id") {:turn res} res)))

(defn mark-queued-turn!
  "Set the delivery mode of ONE queued turn: `next_iteration` sends it into the
   running turn at its next step, `turn_end` (the default) keeps it for the turn
   end. The gateway answers 409 for a slash or bang command."
  [sid tid deliver]
  (send-json! "PATCH" (str "/v1/sessions/" (enc sid) "/turns/" (enc tid)) {:deliver deliver}))

(defn move-queued-turn!
  "Move one turn to its 1-based position in the session queue."
  [sid tid position]
  (send-json! "PATCH" (str "/v1/sessions/" (enc sid) "/turns/" (enc tid)) {:queue-position position}))

(defn send-queue-now!
  "Mark EVERY markable queued turn of `sid` for the next step of the running turn.
   Returns `{\"marked\" [...] \"skipped\" [...]}`; commands are skipped."
  [sid]
  (send-json! "POST" (str "/v1/sessions/" (enc sid) "/queue/send-now")))

(defn delete-queued-turn!
  [sid tid]
  (send-json! "DELETE" (str "/v1/sessions/" (enc sid) "/turns/" (enc tid))))

(defn turn-attachments
  "The full attachments (`filename`/`media_type`/`base64`) of ONE turn. A queued row
   mirrored from another channel holds no bytes; while it is queued the gateway is
   their only source."
  ([sid tid] (turn-attachments sid tid false))
  ([sid tid metadata-only?]
   (vec (get (send-json! "GET" (str "/v1/sessions/" (enc sid) "/turns/" (enc tid) "/attachments"
                                   (when metadata-only? "?transcription_only=true")))
             "attachments"))))

(defn turn-attachment-bytes
  "Read one persisted attachment, without a JSON wrapper."
  [sid tid aid]
  (let [response (request! :get (str "/v1/sessions/" (enc sid) "/turns/" (enc tid)
                                     "/attachments/" (enc aid)) {:as :bytes})]
    (when (= 200 (:status response)) (:body response))))

(defn cancel-turn!
  [sid tid]
  (send-json! "POST" (str "/v1/sessions/" (enc sid) "/turns/" (enc tid) "/cancel")))

(defn cancel-current-turn!
  "Tid-less cancel: kill the turn currently holding `sid`'s `:current-turn` slot
   in the daemon, iff THIS caller submitted it under `owner-key` (the
   `idempotency_key` it sent). For callers that lost (or never learned) the
   gateway turn id. A session is shared, so an unaddressed cancel would kill
   whatever another channel happens to be running. Returns the parsed body
   (`{\"status\" \"cancelling\", \"turn_id\" tid}`); throws on HTTP error (409 when
   the running turn is someone else's). An idle session returns `accepted: false`."
  [sid owner-key]
  (send-json! "POST"
              (str "/v1/sessions/" (enc sid) "/cancel-current")
              {:idempotency-key owner-key}))

(defn drain-idle! [sid] (send-json! "POST" (str "/v1/sessions/" (enc sid) "/drain-queue")))

;; --- Input Views (a run in the DAEMON blocked on the operator) ---
;;
;; `internal.view.core` parks the extension thread that raised the request and
;; publishes it on the in-process channel bus. That bus never leaves the JVM, so
;; a client process — the TUI attached to a serve daemon — can only reach the
;; input View over these routes.

(defn input-views
  "Pending input Views for `sid` IN THE DAEMON, oldest first, in
   canonical wire shape. The live `view.open` event is the fast path;
   this is how a client that attached LATER still finds the open form instead of
   watching a turn that never moves."
  [sid]
  (vec (get (send-json! "GET" (str "/v1/sessions/" (enc sid) "/views/input")) "requests")))

(defn live-views
  "The live views session `sid` is SHOWING in the daemon right now, oldest first,
   in canonical wire shape. The `view.*` events with `kind=live` are the fast path; this
   is how a client that attached MID-RUN paints the whole picture at once instead
   of waiting for the next patch to tell it a view exists. An app comes without its
   body (view.json `live_view_summary`): the read of the app gives the body one time."
  [sid]
  (vec (get (send-json! "GET" (str "/v1/sessions/" (enc sid) "/views/live?summary=true")) "views")))

(defn app-views
  "The app attachments of session `sid`, oldest first, in canonical wire shape.
   With `archived?`, archived apps come too."
  ([sid] (app-views sid false))
  ([sid archived?]
   (vec (get (send-json! "GET"
                         (str "/v1/sessions/" (enc sid)
                              "/views/live?placement=attachment" (when archived? "&archived=true")))
             "views"))))

(defn app-summaries
  "The app attachments of session `sid`, oldest first, in canonical wire shape, each
   without its body (view.json `live_view_summary`): the state and the seq of an app."
  [sid]
  (vec (get (send-json!
              "GET"
              (str "/v1/sessions/" (enc sid) "/views/live?placement=attachment&summary=true"))
            "views")))

(defn app-read
  "A read of app `view-id` of `sid`, or of a global app without `sid`, also when it
   is closed, in canonical wire shape. Without `since`, the answer has the whole app
   in `view`. With `since`, the seq of the copy that the client holds, it has
   `patches`: the frames after that seq (view.json `view_delta`). The gateway
   answers `view` when it does not hold those frames or when they are not shorter
   than the view."
  [sid view-id since]
  (send-json! "GET"
              (str (if sid (str "/v1/sessions/" (enc sid) "/views/live/") "/v1/apps/")
                   (enc view-id)
                   (when since (str "?since=" (long since))))))

(defn global-apps
  "The global apps, oldest first, in canonical wire shape, each without its body
   (view.json `live_view_summary`): the picker shows only the name and the state of
   an app, and the app surface reads the app that the person opens. A closed app
   stays listed. The list is empty while the person turns global apps off."
  []
  (vec (get (send-json! "GET" "/v1/apps?summary=true") "views")))

(defn- post-app-action!
  "POST app `action` to `path`. Never throws; see [[app-action!]]."
  [path sid view-id action]
  (try (let [response
             (request! :post
                       path
                       {:body (update action
                                      :action
                                      #(some-> %
                                               name))})

             body
             (wire/->engine (parse-json-body (:body response)))]

         (assoc body
           :http-status (long (:status response))
           :is-accepted (and (= 200 (:status response)) (true? (:is-accepted body)))))
       (catch clojure.lang.ExceptionInfo e
         (let [offline? (= :gateway/connection-failed (:type (ex-data e)))]
           (tel/log! {:level :warn
                      :id ::app-action-failed
                      :error e
                      :data {:session-id sid :view-id view-id :action (:action action)}
                      :msg "App action did not reach the gateway"})
           {:is-accepted false :reason (if offline? "offline" "failed") :message (ex-message e)}))
       (catch java.io.IOException e
         (tel/log! {:level :warn
                    :id ::app-action-offline
                    :error e
                    :data {:session-id sid :view-id view-id :action (:action action)}
                    :msg "App action transport failed"})
         {:is-accepted false :reason "offline" :message (ex-message e)})))

(defn app-action!
  "Send one app action (`draft`, `submit` or `change`) to view `view-id` of `sid`.
   Never throws: answers the parsed outcome with `:http-status`, or
   `{:reason \"offline\"}` when the gateway is out of reach. A save or a send
   counts only when `:is-accepted` is true."
  [sid view-id action]
  (post-app-action! (str "/v1/sessions/" (enc sid) "/views/" (enc view-id) "/actions")
                    sid
                    view-id
                    action))

(defn global-app-action!
  "Send one app action to global app `view-id`. It answers as [[app-action!]]."
  [view-id action]
  (post-app-action! (str "/v1/apps/" (enc view-id) "/actions") nil view-id action))

(defn live-view-log
  "One page of a retained log, searched literally without case sensitivity.
   `from` counts matches; the wire response includes original line numbers.
   The node rides the query string: a surface keys its logs by free text (a
   Jenkins job is `folder/job`), and a `/` in a path segment never reaches a route."
  [sid view-id node-id from limit query]
  (send-json! "GET"
              (str "/v1/sessions/" (enc sid)
                   "/views/live/" (enc view-id)
                   "/log?node=" (enc node-id)
                   "&from=" from
                   "&limit=" limit
                   "&query=" (enc query))))

(defn view-action!
  "Apply one operator action to the DAEMON-side View `view-id` of `sid`.

   `action` is the closed View map: `{:action :submit :values …}`,
   `{:action :cancel}`, `{:action :select :node-id … :item-ids …}`, or
   `{:action :activate :node-id …}`, or `{:action :interrupt :note …}`. Kind is resolved by the daemon from the View,
   never encoded into this route. Returns the engine's canonical action outcome."
  [sid view-id action]
  (when-not (map? action)
    (throw (ex-info "View action must be a map" {:type :vis/view-invalid-action})))
  (let [action-name
        (some-> (:action action)
                name)

        _
        (when-not action-name
          (throw (ex-info "View action needs :action" {:type :vis/view-invalid-action})))

        res
        (send-json! "POST"
                    (str "/v1/sessions/" (enc sid) "/views/" (enc view-id) "/actions")
                    (assoc action :action action-name))]

    (cond-> {:action (keyword (get res "action" action-name))
             :view-id (get res "view_id" (str view-id))
             :is-accepted (boolean (get res "is_accepted"))}
      (contains? res "errors")
      (assoc :errors (get res "errors"))

      (contains? res "reason")
      (assoc :reason (get res "reason"))

      (contains? res "node_id")
      (assoc :node-id (get res "node_id"))

      (contains? res "item_ids")
      (assoc :item-ids (vec (get res "item_ids"))))))

(defn reconcile-running-turns!
  "Clients do not sweep. Only the daemon may reconcile its own startup orphans."
  []
  nil)

(defn ensure-gateway-serving!
  "Return the configured gateway; never starts or replaces it.

   The request itself reports a missing route as its HTTP status. A probe before
   each request sent every provider read twice, and `GET /v1/router` asks each
   provider live, so a startup or a PATCH paid that probe again."
  ([path] (ensure-gateway-serving! path nil))
  ([_path _opts] (target!)))

(defn provider-status
  [provider-id]
  (let [path
        (str "/v1/providers/" (enc (name provider-id)) "/status")

        entry
        (ensure-gateway-serving! path)]

    (ensure-client! entry)
    ;; Canonical wire shape: the status map keeps its snake_case STRING keys
    ;; (`is_authenticated`, `source`, …) exactly as it crossed the wire — NO
    ;; keyword restoration. Consumers read `(get status "is_authenticated")`.
    (get (send-json-with-entry! entry "GET" (with-context-session path)) "status")))

(defn- wire-enum [x] (if (string? x) (keyword x) x))

(defn- provider-limit-window<-wire
  [window]
  (when (map? window)
    (cond-> {:kind (wire-enum (get window "kind"))}
      (some? (get window "unit"))
      (assoc :unit (wire-enum (get window "unit")))

      (some? (get window "size"))
      (assoc :size (get window "size"))

      (some? (get window "resets_at_ms"))
      (assoc :resets-at-ms (get window "resets_at_ms")))))

(defn- provider-limit-row<-wire
  [row]
  (when (map? row)
    (cond-> {:id (wire-enum (get row "id"))
             :label (get row "label")
             :scope (wire-enum (get row "scope"))
             :kind (wire-enum (get row "kind"))
             :precision (wire-enum (get row "precision"))
             :source (wire-enum (get row "source"))
             :is-unlimited (get row "is_unlimited")}
      (some? (get row "subject"))
      (assoc :subject (get row "subject"))

      (some? (get row "window"))
      (assoc :window (provider-limit-window<-wire (get row "window")))

      (some? (get row "used"))
      (assoc :used (get row "used"))

      (some? (get row "limit"))
      (assoc :limit (get row "limit"))

      (some? (get row "remaining"))
      (assoc :remaining (get row "remaining"))

      (some? (get row "note"))
      (assoc :note (get row "note")))))

(defn- provider-limit-error<-wire
  [error]
  (when (map? error)
    (cond-> {:type (wire-enum (get error "type")) :message (get error "message")}
      (some? (get error "data"))
      (assoc :data (get error "data")))))

(defn- provider-reset-credits<-wire
  [credits]
  (when (map? credits)
    (cond-> {:status (wire-enum (get credits "status"))}
      (some? (get credits "available_count"))
      (assoc :available-count (get credits "available_count"))

      (some? (get credits "account_id"))
      (assoc :account-id (get credits "account_id"))

      (some? (get credits "message"))
      (assoc :message (get credits "message")))))

(defn consume-provider-reset-credit!
  "Consume the reset confirmed for this account. The caller keeps the same
   idempotency key until a recognized outcome is received. No route probing or
   daemon restart is appropriate for a mutation."
  [provider-id account-id idempotency-key]
  (let [entry (target!)]
    (ensure-client! entry)
    (let [result (send-json-with-entry!
                   entry
                   "POST"
                   (str "/v1/providers/" (enc (name provider-id)) "/reset-credits/consume")
                   {:account_id account-id :idempotency_key idempotency-key})
          outcome (get result "outcome")]

      (if (contains? #{"reset" "nothing_to_reset" "no_credit" "already_redeemed"} outcome)
        {:outcome outcome}
        (throw (ex-info "Could not confirm the reset. Retry the same attempt." {}))))))

(defn- legacy-footer-cell
  "Show the reported quota value and short note without gateway presentation."
  [row]
  (let [{:strs [label kind limit remaining used is_unlimited note]}
        row

        suffix
        (when (number? limit) (str "/" limit))

        value
        (cond is_unlimited "unlimited"
              (and (number? remaining) (= "rate" kind) (number? limit) (== 100.0 (double limit)))
              (str remaining "% left")
              (number? remaining) (str remaining suffix " left")
              (number? used) (str used suffix " used"))

        short-note
        (when (string? note)
          (let [text (str/trim note)]
            (when (<= 1 (count text) 24) text)))]
    (when (and label (or value short-note))
      {:text (str label " " (str/join " · " (remove nil? [value short-note])))
       :has-number? (and (not is_unlimited) (or (number? remaining) (number? used)))
       :resets-at-ms (get-in row ["window" "resets_at_ms"])})))

(defn- provider-footer-cells<-wire
  [limits]
  (->> limits
       (keep (fn [row]
               (when-let [cell (get-in row ["presentation" "footer"])]
                 {:rank (get cell "rank")
                  :text (get cell "text")
                  :group-label (get cell "group_label")
                  :grouped-text (get cell "grouped_text")
                  :resets-at-ms (get-in row ["window" "resets_at_ms"])})))
       (sort-by :rank)
       vec))

(defn- provider-limits<-wire
  "Restore the gateway provider-limits report to the engine/TUI shape using the
  explicit provider-limits schema only. Do not generic-walk gateway data here:
  this boundary knows the few string/snake_case fields it accepts and rewrites
  only those fields."
  [report]
  (when (map? report)
    (let [static
          (or (get report "static") {})

          dynamic
          (or (get report "dynamic") {})

          limits
          (get dynamic "limits")

          error
          (get report "error")]

      (cond-> {:provider-id (wire-enum (get report "provider_id"))
               :status (wire-enum (get report "status"))
               :fetched-at-ms (get report "fetched_at_ms")
               :static (cond-> {}
                         (some? (get static "rpm"))
                         (assoc :rpm (get static "rpm"))

                         (some? (get static "tpm"))
                         (assoc :tpm (get static "tpm")))
               :dynamic (cond-> {:limits (mapv provider-limit-row<-wire (or limits []))
                                 :footer-cells (provider-footer-cells<-wire limits)}
                          (and (seq limits) (not-any? #(get % "presentation") limits))
                          (assoc :legacy-footer-cells (into [] (keep legacy-footer-cell) limits))

                          (some? (get dynamic "reset_credits"))
                          (assoc :reset-credits
                            (provider-reset-credits<-wire (get dynamic "reset_credits")))

                          (some? (get dynamic "note"))
                          (assoc :note (get dynamic "note")))}
        (some? error)
        (assoc :error (provider-limit-error<-wire error))))))

(defn provider-limits
  [provider-id]
  (let [path
        (str "/v1/providers/" (enc (name provider-id)) "/limits")

        entry
        (ensure-gateway-serving! path)]

    (ensure-client! entry)
    (provider-limits<-wire (get (send-json-with-entry! entry "GET" (with-context-session path))
                                "report"))))

(defn provider-models
  "GET /v1/providers/:id/models — the LIVE model catalog resolved DAEMON-side,
   where the gateway owns OAuth token resolution. A thin client NEVER builds a
   token-resolving svar router to list models; it asks the daemon, which runs
   the `svar/models!` probe (and any token refresh) against its own credential.
   Returns the engine-shaped `{:models [id …] :hidden-count n}`."
  [provider-id show-all?]
  (let [path
        (str "/v1/providers/" (enc (name provider-id)) "/models" (when show-all? "?show_all=true"))

        entry
        (ensure-gateway-serving! path)

        resp
        (do (ensure-client! entry) (send-json-with-entry! entry "GET" (with-context-session path)))]

    {:models (vec (get resp "models")) :hidden-count (long (or (get resp "hidden_count") 0))}))

(defn router
  "GET /v1/router — the unified router dialog payload assembled by the gateway:
   `{\"providers\" [{\"id\" … \"label\" … \"base_url\" … \"models\" [...]
   \"status\" {\"is_authenticated\" …} \"limits\" {…}} …]}`. Returned VERBATIM with
   snake_case STRING keys — NO keyword restoration. Consumers read the string
   keys directly (`(get status \"is_authenticated\")`).

   `{:probe :changed}` asks live only the providers whose verdict is not current (#393)."
  ([] (router nil))
  ([{:keys [probe]}]
   (let [path
         (cond-> "/v1/router"
           (= :changed probe)
           (str "?probe=changed"))

         entry
         (ensure-gateway-serving! path)]

     (ensure-client! entry)
     (get (send-json-with-entry! entry "GET" (with-context-session path)) "providers"))))

(defn- patch-router!
  "PATCH /v1/router with `body`, returning the raw snake_case answer (both tags)."
  [body]
  (let [path
        "/v1/router"

        entry
        (ensure-gateway-serving! path)]

    (ensure-client! entry)
    (send-json-with-entry! entry "PATCH" path body)))

(defn- router-selection
  "One tag from a `/v1/router` answer as `{:provider-id … :model …}`, nil when the
   role carries no provider."
  [response provider-key model-key]
  (when-let [provider (get response provider-key)]
    {:provider-id (keyword provider) :model (get response model-key)}))

(defn set-router-default!
  "PATCH /v1/router — tag the PRIMARY provider/model pair (the router root every
   turn starts on). Returns `{:provider-id … :model …}`."
  [provider-id model]
  (-> (patch-router! {"role" "primary" "provider" (name provider-id) "model" (str model)})
      (router-selection "default_provider" "default_model")))

(defn set-router-fallback!
  "PATCH /v1/router — tag the FALLBACK provider/model pair: the router's second
   root, on a provider the primary does NOT use (the daemon refuses the primary's
   own with a 400). Zero args, or a nil provider, CLEARS the tag. Returns the
   resulting `{:provider-id … :model …}`, or nil once cleared."
  ([] (set-router-fallback! nil nil))
  ([provider-id model]
   (-> (patch-router! (cond-> {"role" "fallback"}
                        provider-id
                        (assoc "provider"
                          (name provider-id) "model"
                          (str model))))
       (router-selection "fallback_provider" "fallback_model"))))

(def ^:private shown-apps-only
  "The stream options that leave out the body of a large app: its patch (view.json
   `patch_event` `is_elided`) and its view in `view.open` (view.json `open_event`,
   a summary). The terminal then reads only the changed part of an app that it
   shows. An older gateway ignores an option and sends the whole frame."
  "&app_patches=elided&app_opens=summary")

(def ^:private sse-idle-timeout-ms
  "Close the client SSE stream when NOTHING — not even the daemon's ~15s
   heartbeat frame (gateway.server.transport.sse/HEARTBEAT_MS) — has arrived for this long.
   A wedged / half-dead daemon (GC pause, deadlock, dead heartbeat over a
   half-open TCP) otherwise leaves `.readLine` parked FOREVER (OS TCP keepalive
   is ~2h), silently freezing the turn. Closing the body `InputStream` kicks
   the parked read with an IOException. Attach opens a new connection and sends
   the last applied position for each complete session."
  60000)

(defn- start-sse-idle-watchdog!
  "Daemon thread that closes `in` once `last-line-ns*` is staler than
   `sse-idle-timeout-ms`, unblocking a parked `.readLine`. `alive?*` is flipped
   false by the reader on normal exit so the watchdog stops touching the stream.
   Returns the Thread (interrupt it to stop early)."
  [^InputStream in last-line-ns* alive?*]
  (let [check-ms
        (-> (long sse-idle-timeout-ms)
            (quot 4)
            (max 250)
            (min 5000))

        runnable
        (fn []
          (loop []

            (when @alive?*
              (let [idle-ms (long (/ (- (System/nanoTime) (long @last-line-ns*)) 1000000))]
                (if (>= idle-ms (long sse-idle-timeout-ms))
                  (when @alive?* (try (.close in) (catch Throwable _ nil)))
                  (do (try (Thread/sleep check-ms) (catch InterruptedException _ nil))
                      (recur)))))))]

    (doto (Thread. ^Runnable runnable "vis-gateway-sse-idle-watchdog") (.setDaemon true) (.start))))

(def ^:private sse-reconnect-backoff-ms 250)

(defn- sse-data-line
  "The payload of ONE `data:` line, or nil when the line is not a data field.

   Per the SSE spec the single space after the colon is OPTIONAL, so both
   `data: {…}` and `data:{…}` are legal frames. Comments (`: ping`, the proxy pad) and any
   other field (`id:`, `event:`) yield nil and are skipped."
  [^String line]
  (when (str/starts-with? line "data:")
    (let [rest' (subs line 5)]
      (if (str/starts-with? rest' " ") (subs rest' 1) rest'))))

(defn- as-it-arrives
  "Stream `in` for a line reader that gives each line when it arrives. A gzip stream
   always says that a byte waits; a line reader then blocks until its buffer is full,
   and a small frame comes late. This stream says that no byte waits."
  ^InputStream [^InputStream in]
  (proxy [FilterInputStream] [in] (available [] 0)))

(defn- read-sse-frames!
  "Read JSON frames until EOF or until `handle` returns a value."
  [^InputStream in handle stop?]
  (with-open [rdr (BufferedReader. (InputStreamReader. (as-it-arrives in) StandardCharsets/UTF_8))]
    (let [last-line-ns* (atom (System/nanoTime))
          alive?* (atom true)
          watchdog (start-sse-idle-watchdog! in last-line-ns* alive?*)]
      (try (loop [data-lines []]
             (or (when stop? (stop?))
                 (if-let [line (.readLine rdr)]
                   (do (reset! last-line-ns* (System/nanoTime))
                       (if (str/blank? line)
                         (let [data (str/join "\n" data-lines)
                               event (when (seq data) (wire/parse-json data))]
                           (if-not event (recur []) (or (handle event) (recur []))))
                         (if-let [d (sse-data-line line)]
                           (recur (conj data-lines d))
                           (recur data-lines))))
                   [:closed])))
           (finally (reset! alive?* false)
                    (.interrupt ^Thread watchdog))))))

(def ^:private ^:const speech-model-poll-ms 400)

(defn- response-text
  [body]
  (cond (string? body) body
        (bytes? body) (String. ^bytes body StandardCharsets/UTF_8)
        :else (str body)))

(defn- parsed-response!
  [response]
  (let [body (wire/parse-json (response-text (:body response)))]
    (when-not (< (long (:status response)) 400)
      (throw (ex-info (or (get-in body ["error" "message"])
                          (str "gateway HTTP " (:status response)))
                      {:http-status (:status response) :body body})))
    body))

(defn- task-path
  [sid id]
  (str "/v1/sessions/" (enc sid) "/tasks/" (enc id)))

(defn cancel-task!
  "Return the gateway's acceptance or refusal for a Task stop."
  [sid id]
  (parsed-response! (request! :post (str (task-path sid id) "/cancel"))))

(defn task-log
  "Read the output lines of a Task, oldest first. Nil when the Task keeps no output."
  [sid id]
  (get (parsed-response! (request! :get (str (task-path sid id) "/log"))) "lines"))

(defn get-task
  "Read one Task row, or return nil when it no longer exists."
  [sid id]
  (try (get (parsed-response! (request! :get (task-path sid id))) "task")
       (catch clojure.lang.ExceptionInfo e
         (when-not (= "task-not-found" (get-in (ex-data e) [:body "error" "type"]))
           (throw e)))))

(def ^:private session-export-timeout-ms
  "A whole session arrives as ONE body. The page-sized read timeout would stop the
   export of a long session before its end."
  120000)

(def ^:private session-export-routes
  "The gateway route of each export format, after `/v1/sessions/<sid>`."
  {:html "/transcript.html" :md "/transcript.md" :atif "/trajectory.json" :snapshot "/snapshot"})

(defn session-export
  "The bytes of session `sid` in the export format `fmt`: `:html` is the standalone
   page, `:md` is the Markdown digest, `:atif` is the trajectory JSON and `:snapshot`
   is the `.vissnap` file. Throws `ex-info` with the gateway's message on a non-2xx."
  ^bytes [sid fmt]
  (let [entry
        (target!)

        _
        (ensure-client! entry)

        response
        (gw-send! entry
                  "GET"
                  (str "/v1/sessions/" (enc sid) (session-export-routes fmt))
                  {:as :bytes :timeout-ms session-export-timeout-ms})]

    (when-not (< (long (:status response)) 400) (parsed-response! response))
    (:body response)))

(defn import-session!
  "Import a snapshot or ATIF `file` as a new session and return its soul. With
   `:group-id` the session goes into that group and its project. Without it, the
   session belongs to the workspace `:root`. `:key` makes a repeated import give the
   same session. Throws `ex-info` with the gateway's message on a refusal."
  [file {:keys [root group-id key]}]
  (let [query (str/join "&"
                        (for [[k v] [["root" root] ["group_id" group-id] ["key" key]]
                              :when (seq (str v))]

                          (str k "=" (enc v))))]
    (with-open [in (io/input-stream (io/file file))]
      (parsed-response! (request! :post
                                  (str "/v1/sessions/actions/import"
                                       (when (seq query) (str "?" query)))
                                  {:body in
                                   :raw-body? true
                                   :headers {"Content-Type" "application/octet-stream"}
                                   :timeout-ms session-export-timeout-ms})))))

(defn- speech-query
  [engine-id voice-id]
  (let [parts (cond-> []
                engine-id
                (conj (str "engine=" (enc engine-id)))

                voice-id
                (conj (str "voice_id=" (enc voice-id))))]
    (when (seq parts) (str "?" (str/join "&" parts)))))

(defn prepare-speech-model!
  "Prepare one gateway-owned speech engine and wait until it is ready. `direction`
   is `:transcribe` or `:synthesize`; `on-progress` receives the gateway's
   string-keyed model state. No model or native runtime is initialized here."
  [direction {:keys [engine-id voice-id on-progress]}]
  (let [kind
        (if (= :transcribe direction) "voice" "speech")

        path
        (str "/v1/" kind "/model" (speech-query engine-id voice-id))]

    (loop [method :post]
      (let [model (parsed-response! (request! method path {:timeout-ms 120000}))
            status (get model "status")]

        (when on-progress (on-progress model))
        (case status
          "ready"
          model

          "failed"
          (throw (ex-info (or (get model "error") "speech model preparation failed")
                          {:type :gateway/speech-model-failed :model model}))

          (do (Thread/sleep (long speech-model-poll-ms)) (recur :get)))))))

(defn- speech-job-path
  [sid direction job-id suffix]
  (str "/v1/sessions/"
       (enc sid)
       "/"
       (if (= :transcribe direction) "voice" "speech")
       "/jobs/"
       (enc job-id)
       suffix))

(defn- await-speech-job!
  [sid direction job-id on-progress]
  (let [response (request! :get
                           (speech-job-path sid direction job-id "/events")
                           {:as :stream :timeout-ms 600000})]
    (when-not (= 200 (:status response)) (parsed-response! response))
    (with-open [^InputStream in (:body response)]
      (let [job (read-sse-frames! in
                                  (fn [event]
                                    (let [job (if (true? (get event "is_elided"))
                                                (parsed-response! (request! :get (speech-job-path sid direction job-id "")))
                                                event)]
                                      (when on-progress (on-progress job))
                                      (when (true? (get job "is_done")) job)))
                                  nil)]
        (when-not (map? job)
          (throw (ex-info "speech job stream closed before completion"
                          {:type :gateway/speech-stream-closed :job-id job-id})))
        (when-let [error (get job "error")]
          (throw (ex-info error {:type :gateway/speech-job-failed :job job})))
        job))))

(defn transcribe-audio!
  "Upload a WAV to the gateway-owned transcription engine, stream its progress,
   and return the transcript. `audio-path` is read by this client only; Sherpa and
   its model live solely in the gateway process."
  [sid audio-path {:keys [engine-id on-progress]}]
  (prepare-speech-model! :transcribe {:engine-id engine-id :on-progress on-progress})
  (let [query
        (speech-query engine-id nil)

        path
        (str "/v1/sessions/" (enc sid) "/voice" query)]

    (with-open [in (io/input-stream (io/file (str audio-path)))]
      (let [job (parsed-response! (request! :post
                                            path
                                            {:body in
                                             :raw-body? true
                                             :headers {"Content-Type" "audio/wav"}
                                             :timeout-ms 120000}))
            job-id (get job "id")]

        (try (get (await-speech-job! sid :transcribe job-id on-progress) "text")
             (finally (request! :delete (speech-job-path sid :transcribe job-id ""))))))))

(defn- write-temp-audio!
  ^File [body]
  (let [file (File/createTempFile "vis-gateway-speech" ".wav")]
    (with-open [out (io/output-stream file)]
      (.write out ^bytes body))
    file))

(defn synthesize-speech!
  "Ask the gateway-owned speech engine to synthesize `text` and return a temporary
   WAV file owned by the caller. Progress is streamed for asynchronous jobs."
  [sid text {:keys [engine-id voice-id on-progress]}]
  (prepare-speech-model! :synthesize
                         {:engine-id engine-id :voice-id voice-id :on-progress on-progress})
  (let [query
        (speech-query engine-id nil)

        path
        (str "/v1/sessions/" (enc sid) "/speech" query)

        response
        (request! :post
                  path
                  {:body (cond-> {:text text}
                           voice-id
                           (assoc :voice voice-id))
                   :as :bytes
                   :timeout-ms 600000})]

    (cond (= 200 (:status response)) (write-temp-audio! (:body response))
          (= 202 (:status response))
          (let [job-id (get (parsed-response! response) "id")]
            (try (await-speech-job! sid :synthesize job-id on-progress)
                 (let [audio (request! :get
                                       (speech-job-path sid :synthesize job-id "/audio")
                                       {:as :bytes :timeout-ms 120000})]
                   (when-not (= 200 (:status audio)) (parsed-response! audio))
                   (write-temp-audio! (:body audio)))
                 (finally (request! :delete (speech-job-path sid :synthesize job-id "")))))
          :else (do (parsed-response! response) nil))))

(defn- note-stream-seen! [sid] (swap! stream-seen* assoc (str sid) (now-ms)) nil)

(defn session-stream-seen-ms
  "Wall-clock ms of the last event that the stream of `sid` delivered, or nil.
   The turn liveness probe asks the gateway only after this goes quiet."
  [sid]
  (get @stream-seen* (str sid)))

(defn- signal-controls!
  [{:keys [changes]}]
  (when changes (.release ^Semaphore changes)))

(defn- wanted-sessions
  [{:keys [sessions foreground max-sessions]}]
  (->> sessions
       (sort-by (fn [[sid {:keys [recent]}]] [(not= sid foreground) (- (long recent)) sid]))
       (take max-sessions)
       (mapv key)))

(def ^:private attach-snapshot-timeout-ms 70000)
(def ^:private attach-snapshot-miss-limit 3)

(defn- attach-snapshot-wait-ms
  [unknown-outcomes]
  (min 120000 (* (long attach-snapshot-timeout-ms) (bit-shift-left 1 (min 7 (long (or unknown-outcomes 0)))))))

(defn- attach-backoff-ms
  [failures]
  (min 5000 (* (long sse-reconnect-backoff-ms) (bit-shift-left 1 (min 5 (long failures))))))

(defn- attach-pause!
  [ms]
  (Thread/sleep (long ms)))

(defn- prior-registration?
  [{:keys [phase token attach-id]} prior-token]
  (and (= :attached phase) (some? attach-id) prior-token (identical? token prior-token)))

(defn- retire-attach
  [{:keys [pending-attach requested-recovery] :as tab}]
  (cond-> (dissoc tab :phase :attach-id :generation :attach-boundary? :pending-attach
                  :attach-retry-at :attach-failures :attach-unknown? :unknown-outcomes :snapshot-misses)
    (and (:recovery pending-attach) (not requested-recovery))
    (assoc :requested-recovery (:recovery pending-attach))))

(defn- prepare-attach
  [tab prior-token attach-id]
  (cond-> (-> tab
              (dissoc :requested-recovery :attach-retry-at)
              (assoc :pending-attach {:id attach-id :recovery (:requested-recovery tab)
                                      :due (+ (now-ms) (long (attach-snapshot-wait-ms (:unknown-outcomes tab))))}))
    (not (prior-registration? tab prior-token))
    (-> (dissoc :attach-id :generation) (assoc :phase :attaching))))

(defn- attach-plan
  "Plan the replacement before the POST. Keep the prior registration live."
  [{:keys [sessions remote next-id detach-retry-at] :as hub}]
  (let [now (now-ms)
        sessions (update-vals sessions
                              (fn [{:keys [requested-recovery pending-attach attach-retry-at] :as tab}]
                                (let [recovery (or requested-recovery (when attach-retry-at (:recovery pending-attach)))]
                                  (cond-> (dissoc tab :requested-recovery)
                                    (and recovery ((:needed? recovery))) (assoc :requested-recovery recovery)))))
        hub (assoc hub :sessions sessions)
        wanted (wanted-sessions hub)
        wanted? (set wanted)
        detach (if (and detach-retry-at (> (long detach-retry-at) now))
                 [] (into [] (remove wanted?) (keys remote)))
        ;; A new attach ID replaces the old watch without a detach.
        ready (remove (fn [sid]
                        (let [{:keys [token missing? requested-recovery pending-attach attach-retry-at attach-unknown?]}
                              (get sessions sid)]
                          (or missing?
                              (if attach-retry-at (> (long attach-retry-at) now) pending-attach)
                              (and (not attach-unknown?) (not requested-recovery)
                                   (identical? token (get remote sid))))))
                      wanted)
        ordinary (remove #(get-in sessions [% :attach-unknown?]) ready)
        ;; Do not put an unproved registration ahead of another session again.
        isolated (when-not (or (seq ordinary) (seq detach))
                   (first (sort-by #(get-in sessions [% :attach-retry-at] 0) ready)))
        add (if isolated [isolated] ordinary)
        requests (mapv (fn [sid id]
                         (let [{:keys [epoch applied-seq can-resume? sink requested-recovery]} (get sessions sid)
                               incomplete? (:unresolved-elision? (meta sink))]
                           (cond-> {:session_id sid :attach_id id}
                             (and can-resume? epoch (some? applied-seq) (not requested-recovery)
                                  (not (and incomplete? (incomplete?))))
                             (assoc :after applied-seq :epoch epoch))))
                       add (iterate inc (inc (long next-id))))]
    [(-> hub
         (update :sessions
                 (fn [tabs]
                   (reduce-kv (fn [tabs sid {:keys [token requested-recovery attach-unknown? pending-attach] :as tab}]
                                (cond
                                  (and (not (wanted? sid)) (not (contains? remote sid)))
                                  (assoc tabs sid (retire-attach tab))

                                  (and (wanted? sid) (not (or requested-recovery attach-unknown? pending-attach))
                                       (identical? token (get remote sid)))
                                  (assoc tabs sid (dissoc tab :attach-retry-at))

                                  :else tabs))
                              tabs tabs)))
         (assoc :next-id (+ (long next-id) (count requests)))
         (update :remote #(apply dissoc % detach))
         (as-> h (reduce (fn [h {:keys [session_id attach_id]}]
                           (-> h
                               (assoc-in [:remote session_id] (get-in h [:sessions session_id :token]))
                               (update-in [:sessions session_id] prepare-attach (get remote session_id) attach_id)))
                         h requests)))
     {:attach requests :detach detach}]))

(defn- wait-end-event
  [event]
  (let [type (get event "type")
        reason (get gateway-contract/turn-wait-event-reasons type)]
    (cond (contains? gateway-contract/turn-terminal-event-types type) event
          (= "turn-deleted" reason) event
          (contains? gateway-contract/turn-settled-statuses reason)
          (assoc event "type" "turn.completed" "status" reason))))

(defn- wake-waiters!
  [sid event]
  (doseq [[[session-id turn-id] waiters] @result-waiters
          :when (= sid session-id)
          :let [terminal (when (= turn-id (get event "turn_id")) (wait-end-event event))]
          :when (or terminal
                    (= "session.deleted" (get event "type"))
                    (and (= "session.attached" (get event "type"))
                         (not= turn-id (get-in event ["turn" "turn_id"])))
                    (and (= "event.elided" (get event "type"))
                         (= turn-id (get event "turn_id"))
                         (contains? gateway-contract/turn-terminal-event-types (get event "event_type"))))
          [_ notify] waiters]
    (notify terminal)))

(defn- decode-activity!
  [forms event]
  (let [[next-forms decoded] (activity-contract/decode-stream-event
                               @forms event gateway-contract/turn-terminal-event-types)]
    (vreset! forms next-forms)
    decoded))

(defn- notify-tab-disconnected!
  [sink]
  (try (sink {"type" "gateway.disconnected"}) (catch Exception _ nil)))

(defn- mark-attach-not-live!
  [hub sid]
  (let [path [:sessions sid]
        {:keys [sink attach-not-live?]} (get-in @hub path)]
    (when (and sink (not attach-not-live?))
      (swap! hub assoc-in (conj path :attach-not-live?) true)
      (notify-tab-disconnected! sink))))

(defn- apply-attach-frame!
  [hub forms event]
  (locking hub
    (let [sid (get event "session_id")
          type (get event "type")
          seq (get event "seq")
          {:keys [sink phase attach-id applied-seq epoch pending-attach attach-boundary?]} (get-in @hub [:sessions sid])
          frame-id (get event "attach_id")]
      (cond
        (= "fleet" (get event "scope"))
        (doseq [[_ sink] (:fleet @hub)]
          (try (sink event) (catch Exception _ nil)))

        (and sink (not attach-boundary?) (= "session.deleted" type))
        (do (sink event) (wake-waiters! sid event))

        (= "session.attached" type)
        (cond
          (and sink pending-attach (= frame-id (:id pending-attach)))
          (do
            (vswap! forms #(into {} (remove (fn [[[session-id] _]] (= sid session-id))) %))
            (doseq [frame (get-in event ["turn" "frames"])]
              (decode-activity! forms frame))
            (let [reset? (true? (get event "reset"))
                  generation (Object.)
                  current? #(identical? generation (get-in @hub [:sessions sid :generation]))
                  complete! (when reset?
                              (fn []
                                (locking hub
                                  (when (current?)
                                    (swap! hub assoc-in [:sessions sid :can-resume?] true)))))
                  event (if (and (not reset?) (= epoch (get event "epoch")) (number? applied-seq))
                          (update event "missed" #(filterv (fn [frame] (> (long (get frame "seq")) (long applied-seq))) %))
                          event)]
              (swap! hub update-in [:sessions sid]
                     #(cond-> (-> % (dissoc :pending-attach)
                                  (assoc :attach-id frame-id :generation generation :can-resume? (not reset?)))
                        (identical? (get-in pending-attach [:recovery :token]) (get-in % [:requested-recovery :token]))
                        (dissoc :requested-recovery)))
              (sink (with-meta event {:complete-reset! complete! :current-reset? current?
                                      :recovery (get-in pending-attach [:recovery :token])}))
              (when (current?)
                (swap! hub (fn [h]
                             (let [h (update-in h [:sessions sid]
                                                #(-> % (dissoc :attach-failures :attach-retry-at :attach-unknown? :attach-not-live?
                                                               :attach-boundary? :unknown-outcomes :snapshot-misses)
                                                     (assoc :phase :attached :applied-seq seq :epoch (get event "epoch"))))]
                               ;; A healthy sibling does not end a reconnect for a tab that still needs a snapshot.
                               (cond-> h
                                 (and (:reconnect-failures h)
                                      (every? (fn [sid]
                                                (let [{:keys [phase missing? attach-not-live?]} (get-in h [:sessions sid])]
                                                  (or (and (= :attached phase) (not attach-not-live?)) missing?)))
                                              (wanted-sessions h)))
                                 (dissoc :reconnect-failures))))))
              (signal-controls! @hub)
              (note-stream-seen! sid)
              (doseq [missed (get event "missed")] (wake-waiters! sid missed))
              (wake-waiters! sid event))
            (.notifyAll ^Object hub))

          (and sink (number? frame-id) (number? attach-id) (> (long frame-id) (long attach-id)))
          ;; The following ordinary frames belong to this unproved generation.
          (do (swap! hub assoc-in [:sessions sid :attach-boundary?] true)
              (mark-attach-not-live! hub sid)))

        (= "session.detail" type)
        (when (and sink (= :attached phase) (not attach-boundary?) (= frame-id attach-id)) (sink event))

        (and sink (= :attached phase) (not attach-boundary?)
             (number? seq) (number? applied-seq) (> (long seq) (long applied-seq)))
        (do (sink (decode-activity! forms event))
            (when (= attach-id (get-in @hub [:sessions sid :attach-id]))
              (swap! hub assoc-in [:sessions sid :applied-seq] seq))
            (note-stream-seen! sid)
            (wake-waiters! sid event))))))

(defn- close-attach-body!
  [body]
  (when body (try (.close ^InputStream body) (catch Exception _ nil))))

(defn- send-attach-control!
  [stream-id body]
  ;; Do not report the control URL. Its last part is a secret.
  (checked-json (request! :post (str "/v1/attach/" (enc stream-id)) {:body body})))

(defn- recheck-recoveries!
  [hub before body]
  (let [needed? (fn [{:keys [session_id attach_id]}]
                  (let [path [:sessions session_id]
                        {:keys [pending-attach] :as tab} (get-in @hub path)
                        recovery (:recovery pending-attach)]
                    (if (and (= attach_id (:id pending-attach)) recovery (not ((:needed? recovery))))
                      (if (and (not (:attach-unknown? tab))
                               (prior-registration? tab (get-in before [:remote session_id])))
                        (do (swap! hub update-in path dissoc :pending-attach)
                            false)
                        (do (swap! hub update-in (conj path :pending-attach) dissoc :recovery) true))
                      true)))]
    (update body :attach #(filterv needed? %))))

(defn- attach-blocked-message
  [error]
  (let [{:keys [http-status type]} (ex-data error)]
    (cond
      (#{401 403} http-status) "The gateway refused authentication. Check the gateway token and permissions."
      (or (= 426 http-status) (= :gateway/incompatible type))
      "The gateway protocol is incompatible. Update Vis and the gateway.")))

(defn- block-attach!
  [hub message]
  (when-not (:attach-blocked @hub)
    (swap! hub assoc :attach-blocked message)
    (notifications/notify! message :level :error)
    (.notifyAll ^Object hub)))

(defn- delay-attach!
  [hub sid outcome]
  (let [path [:sessions sid]
        {:keys [pending-attach attach-failures snapshot-misses unknown-outcomes]} (get-in @hub path)
        failures (long (or attach-failures 0))
        misses (if (= :deadline outcome) (inc (long (or snapshot-misses 0))) 0)
        unknowns (if (= :refused outcome) 0 (min 7 (inc (long (or unknown-outcomes 0)))))
        retry-at (+ (now-ms) (long (attach-backoff-ms failures)))
        ;; A transport timeout does not cancel registration at the gateway.
        retry-at (if (= :timeout outcome)
                   (max retry-at (+ (long (:due pending-attach))
                                    (- (long (attach-snapshot-wait-ms unknowns))
                                       (long (attach-snapshot-wait-ms unknown-outcomes)))))
                   retry-at)]
    (when (>= misses (long attach-snapshot-miss-limit))
      (throw (ex-info "No attach snapshots arrived." {})))
    (swap! hub update-in path
           #(cond-> (-> % (update :pending-attach dissoc :due)
                        (assoc :attach-retry-at retry-at :unknown-outcomes unknowns
                               :attach-failures (inc failures) :snapshot-misses misses))
              (and (:recovery pending-attach) (not (:requested-recovery %)))
              (assoc :requested-recovery (:recovery pending-attach))

              (= :refused outcome) (dissoc :pending-attach)
              (not= :refused outcome) (assoc :attach-unknown? true)))))

(defn- expire-attach-controls!
  [hub]
  (let [now (now-ms)]
    (doseq [sid (wanted-sessions @hub)
            :let [due (get-in @hub [:sessions sid :pending-attach :due])]
            :when (and due (<= (long due) now))]
      (mark-attach-not-live! hub sid)
      (delay-attach! hub sid :deadline))))

(defn- next-attach-due
  [{:keys [detach-retry-at remote] :as hub}]
  (let [wanted (wanted-sessions hub)
        wanted? (set wanted)]
    (reduce (fn [due sid]
              (let [{:keys [pending-attach attach-retry-at]} (get-in hub [:sessions sid])
                    next (or (:due pending-attach) attach-retry-at)]
                (if next (if due (min (long due) (long next)) next) due)))
            (when (some (complement wanted?) (keys remote)) detach-retry-at) wanted)))

(defn- await-attach-control-slot!
  [hub ^Semaphore changes]
  (if-let [due (locking hub (next-attach-due @hub))]
    (.tryAcquire changes (max 0 (- (long due) (now-ms))) java.util.concurrent.TimeUnit/MILLISECONDS)
    (.acquire changes)))

(defn- finish-attach-control!
  [hub before {:keys [attach detach]} response]
  (let [status (:http-status (ex-data response))
        failed? (instance? Exception response)
        refused? (#{400 409 413} status)
        timed-out? (and failed? (some #(or (instance? java.net.http.HttpTimeoutException %)
                                          (instance? java.net.SocketTimeoutException %))
                                      (take-while some? (iterate ex-cause response))))]
    (if failed?
      (when (seq detach)
        ;; Track possible watches until an idempotent detach succeeds.
        (let [n (long (:detach-failures @hub 0))]
          (swap! hub #(-> % (update :remote merge (select-keys (:remote before) detach))
                         (assoc :detach-failures (inc n) :detach-retry-at (+ (now-ms) (long (attach-backoff-ms n)))))))
        (when-not refused?
          (doseq [sid detach :when (get-in @hub [:sessions sid])]
            (swap! hub assoc-in [:sessions sid :attach-unknown?] true)
            (mark-attach-not-live! hub sid))))
      (when (seq detach)
        (swap! hub dissoc :detach-retry-at :detach-failures)
        (doseq [sid detach :when (get-in @hub [:sessions sid])]
          (swap! hub update-in [:sessions sid] retire-attach))))
    (doseq [{:keys [session_id attach_id]} attach
            :let [path [:sessions session_id]
                  tab (get-in @hub path)]
            :when (= attach_id (get-in tab [:pending-attach :id]))]
      (cond
        refused?
        (let [token (get-in before [:remote session_id])]
          (swap! hub update :remote #(if token (assoc % session_id token) (dissoc % session_id)))
          (when-not (prior-registration? tab token) (mark-attach-not-live! hub session_id))
          (delay-attach! hub session_id :refused))

        failed?
        (do (mark-attach-not-live! hub session_id)
            (delay-attach! hub session_id (if timed-out? :timeout :unknown)))

        (some #{session_id} (get response "missing"))
        (do (mark-attach-not-live! hub session_id)
            (swap! hub #(-> % (update :remote dissoc session_id)
                            (update-in path (fn [tab]
                                              (assoc (retire-attach tab) :phase :detached :missing? true))))))))
    (.notifyAll ^Object hub)))

(defn- run-attach-controls!
  [hub ^Semaphore changes in stream-id]
  (try (loop []
         (await-attach-control-slot! hub changes)
         (.drainPermits changes)
         (when-let [[before body]
                    (locking hub
                      (when (identical? changes (:changes @hub))
                        (expire-attach-controls! hub)
                        (let [before @hub
                              [next body] (attach-plan before)]
                          (reset! hub next)
                          [before (recheck-recoveries! hub before body)])))]
           (when (or (seq (:attach body)) (seq (:detach body)))
             (let [response (try (send-attach-control! stream-id body)
                                 (catch InterruptedException e (throw e))
                                 (catch Exception e e))]
               (when (or (= 404 (:http-status (ex-data response))) (attach-blocked-message response))
                 (throw response))
               (locking hub
                 (when (identical? changes (:changes @hub))
                   (finish-attach-control! hub before body response)))))
           (recur)))
       (catch InterruptedException _ nil)
       (catch Exception e
         (when-let [message (attach-blocked-message e)]
           (locking hub
             (when (identical? changes (:changes @hub)) (block-attach! hub message))))
         (close-attach-body! in))))

(defn- attach-ready!
  [hub changes in ready]
  (let [limit (get ready "max_sessions")
        stream-id (get ready "stream_id")]
    (when-not (and (= "stream.ready" (get ready "type"))
                   (pos-int? limit) (string? stream-id))
      (throw (ex-info "Expected stream.ready" {})))
    (locking hub
      (swap! hub assoc :max-sessions limit :changes changes :next-id 0 :remote {})
      (doseq [[_ sink] (:fleet @hub)]
        (try (sink {"type" "gateway.connected"}) (catch Exception _ nil)))
      (signal-controls! @hub))
    (future (run-attach-controls! hub changes in stream-id))))

(defn- attach-stream-lost!
  [hub]
  (locking hub
    (swap! hub (fn [h]
                 (-> h
                     (dissoc :stream :changes :remote :detach-retry-at :detach-failures)
                     (update :sessions update-vals
                              (fn [{:keys [pending-attach requested-recovery] :as tab}]
                                (cond-> (dissoc tab :phase :attach-id :generation :attach-boundary? :missing? :pending-attach :snapshot-misses)
                                  (and (:recovery pending-attach) (not requested-recovery))
                                  (assoc :requested-recovery (:recovery pending-attach))))))))
    (doseq [[_ {:keys [sink]}] (:sessions @hub)]
      (notify-tab-disconnected! sink))
    (.notifyAll ^Object hub)))

(defn- read-attach-stream!
  [hub]
  (let [response (request! :get (str "/v1/attach?fleet=true" shown-apps-only) {:as :stream})
        changes (Semaphore. 0)
        control (volatile! nil)
        forms (volatile! {})]
    (with-open [^InputStream in (:body response)]
      (when-not (= 200 (:status response))
        (throw (ex-info "Cannot open the attach stream" {:http-status (:status response)})))
      (locking hub (swap! hub assoc :stream in))
      (try (read-sse-frames! in
                             (fn [event]
                               (if @control
                                 (apply-attach-frame! hub forms event)
                                 (vreset! control (attach-ready! hub changes in event)))
                               nil)
                             #(when @client-finalizing? [:stopped]))
           (finally (when-let [f @control] (future-cancel f)))))))

(defn- run-attach-stream!
  [hub]
  (loop []
    (when (locking hub
            (if (or @client-finalizing? (:attach-blocked @hub))
              (do (swap! hub dissoc :future) false)
              true))
      (try (read-attach-stream! hub)
           (catch Exception e
             (when-let [message (attach-blocked-message e)]
               (locking hub (block-attach! hub message))))
           (finally (attach-stream-lost! hub)))
      (when-not (or @client-finalizing? (:attach-blocked @hub))
        (let [[before _] (swap-vals! hub update :reconnect-failures (fnil inc 0))]
          (attach-pause! (attach-backoff-ms (:reconnect-failures before 0)))))
      (recur))))

(defn- ensure-attach-stream!
  []
  (when-not (or @client-finalizing? (:future @attach-hub))
    (ensure-release-hook!)
    (swap! attach-hub assoc :future (future (run-attach-stream! attach-hub)))))

(defn resync-attach!
  "Try the attach stream again after an access or protocol refusal."
  []
  (locking attach-hub
    (when (:attach-blocked @attach-hub)
      (reset! target-checked? false)
      (reset! client-id nil)
      (swap! attach-hub dissoc :attach-blocked)
      (ensure-attach-stream!))))

(defn focus-session!
  "Give the foreground tab the first attach slot."
  [sid]
  (locking attach-hub
    (let [sid (some-> sid str)]
      (when-not (= sid (:foreground @attach-hub))
        (swap! attach-hub (fn [hub]
                            (let [clock (inc (long (:clock hub)))]
                              (cond-> (assoc hub :foreground sid :clock clock)
                                (get-in hub [:sessions sid]) (assoc-in [:sessions sid :recent] clock)))))
        (signal-controls! @attach-hub)))))

(defn subscribe-tab!
  "Read attach snapshots and live frames for an open tab. Stop with the returned function."
  [sid sink]
  (let [sid (str sid)
        token (Object.)]
    (locking attach-hub
      (swap! attach-hub (fn [{:keys [clock] :as hub}]
                          (let [clock (inc (long clock))]
                            (-> hub
                                (assoc :clock clock)
                                (assoc-in [:sessions sid] {:sink sink :recent clock :token token})))))
      (ensure-attach-stream!)
      (signal-controls! @attach-hub)
      (.notifyAll ^Object attach-hub))
    (fn []
      (locking attach-hub
        (when (identical? token (get-in @attach-hub [:sessions sid :token]))
          (swap! attach-hub update :sessions dissoc sid)
          (signal-controls! @attach-hub)
          (.notifyAll ^Object attach-hub)))
      (swap! stream-seen* dissoc sid)
      nil)))

(defn refresh-tab-attach!
  "Request a fresh snapshot on the shared stream. Do not send a resume cursor."
  [sid token needed?]
  (let [path [:sessions (str sid)]]
    (locking attach-hub
      (when (and (get-in @attach-hub path) (needed?))
        (swap! attach-hub assoc-in (conj path :requested-recovery) {:token token :needed? needed?})
        (signal-controls! @attach-hub)))))

(defn fleet-subscribe!
  "Read the fleet feed on the same connection as the tabs."
  [sink]
  (let [id (Object.)]
    (locking attach-hub
      (swap! attach-hub assoc-in [:fleet id] sink)
      (ensure-attach-stream!)
      (when (:changes @attach-hub) (sink {"type" "gateway.connected"})))
    (fn [] (swap! attach-hub update :fleet dissoc id) nil)))

(defn await-tab-attach!
  "Wait off the UI thread for the tab snapshot before submitting a turn."
  [sid]
  (let [sid (str sid)
        deadline (+ (now-ms) 30000)]
    (locking attach-hub
      (loop []
        (let [tab (get-in @attach-hub [:sessions sid])
              remaining (- deadline (now-ms))]
          (cond (:attach-blocked @attach-hub)
                (throw (ex-info (:attach-blocked @attach-hub) {:vis/user-error true}))
                (and (= :attached (:phase tab)) (not (:attach-not-live? tab))) true
                (or (:missing? tab) (not (pos? remaining)))
                (throw (ex-info "The session tab is not attached." {}))
                :else (do (.wait ^Object attach-hub remaining) (recur))))))))

(defn await-turn-result!
  "Read the stored result. The shared stream wakes this wait at settlement."
  [sid tid]
  (let [path [(str sid) (str tid)]
        id (Object.)
        wake (Semaphore. 0)
        terminal (volatile! nil)
        notify #(do (when % (vreset! terminal %)) (.release wake))]
    (swap! result-waiters update path assoc id notify)
    (try (loop []
           (let [event (or @terminal
                           (try (let [row (get-turn sid tid)]
                                  (if row
                                    (gateway-contract/settled-turn-event row tid)
                                    {"type" "turn.queued.deleted" "turn_id" tid}))
                                (catch Exception _ nil)))]
             (if event
               (gateway-contract/terminal-turn-result event tid (fn [_ tid] (get-turn sid tid)))
               (do (.tryAcquire wake 5 java.util.concurrent.TimeUnit/SECONDS) (recur)))))
         (finally (swap! result-waiters (fn [m]
                                          (let [waiters (dissoc (get m path) id)]
                                            (if (seq waiters) (assoc m path waiters) (dissoc m path)))))))))

(defn suggest-files
  "Rank wire file rows in the gateway workspace of `sid`, capped at `limit`."
  [sid query {:keys [limit] :or {limit 20}}]
  (send-json! "GET"
              (str "/v1/sessions/" (enc sid)
                   "/suggest?kind=file&q=" (enc (or query ""))
                   "&limit=" (long limit))))

(defn browse-directories
  "The directories inside `path` on the GATEWAY HOST, straight from `GET /v1/fs`:
   a workspace root belongs to the machine the daemon runs on, not to the one
   the terminal runs on. A blank `path` means that machine's home."
  [path]
  (send-json! "GET" (str "/v1/fs?path=" (enc (or path "")))))

(defn create-directory!
  "Create a folder on the gateway host in `path`; the returned entry owns its full path."
  [path name]
  (send-json! "POST" "/v1/fs/actions/mkdir" {:path path :name name}))

;; Names consumed by the terminal application. The transport API itself keeps route-oriented names.
(def gateway-assign-project! assign-project!)

(def gateway-assign-session-group! assign-session-group!)

(def gateway-browse-directories browse-directories)

(def gateway-cancel-current-turn! cancel-current-turn!)

(def gateway-cancel-turn! cancel-turn!)

(def gateway-capabilities capabilities)

(def gateway-close-session! close-session!)

(def gateway-create-project! create-project!)

(def gateway-create-directory! create-directory!)

(def gateway-create-session-group! create-session-group!)

(def gateway-create-session! create-session!)

(def gateway-set-session-tools! set-session-tools!)

(def gateway-set-setting-value! set-setting-value!)

(def gateway-settings settings)

(def gateway-reload-extensions! reload-extensions!)

(def gateway-delete-queued-turn! delete-queued-turn!)

(def gateway-turn-attachments turn-attachments)

(def gateway-mark-queued-turn! mark-queued-turn!)
(def gateway-move-queued-turn! move-queued-turn!)

(def gateway-send-queue-now! send-queue-now!)

(def gateway-delete-session-group! delete-session-group!)

(def gateway-delete-project! delete-project!)

(def gateway-drain-idle! drain-idle!)

(def gateway-ensure-project-for-root! ensure-project-for-root!)

(def gateway-fleet-subscribe! fleet-subscribe!)

(def gateway-input-views input-views)

(def gateway-iteration-attachment-bytes iteration-attachment-bytes)

(def gateway-iteration-attachment-to-file! iteration-attachment-to-file!)

(def gateway-local? local-gateway?)

(def gateway-list-projects list-projects)

(def gateway-project-search-catalog project-search-catalog)

(def gateway-list-session-groups list-session-groups)

(def gateway-list-session-groups-page list-session-groups-page)

(def gateway-list-sessions list-sessions)

(def gateway-list-sessions-page list-sessions-page)

(def gateway-list-turns list-turns)

(def gateway-get-turn get-turn)

(def gateway-live-views live-views)

(def gateway-app-views app-views)

(def gateway-app-summaries app-summaries)

(def gateway-app-read app-read)

(def gateway-app-action! app-action!)

(def gateway-global-apps global-apps)

(def gateway-global-app-action! global-app-action!)

(def gateway-mark-session-read! mark-session-read!)

(def gateway-mcp-auth-cancel! mcp-auth-cancel!)

(def gateway-mcp-auth-complete! mcp-auth-complete!)

(def gateway-mcp-auth-logout! mcp-auth-logout!)

(def gateway-mcp-auth-poll! mcp-auth-poll!)

(def gateway-mcp-auth-start! mcp-auth-start!)

(def gateway-mcp-delete-server! mcp-delete-server!)

(def gateway-mcp-kill-server! mcp-kill-server!)

(def gateway-mcp-save-server! mcp-save-server!)

(def gateway-mcp-servers mcp-servers)

(def gateway-mcp-set-server-enabled! mcp-set-server-enabled!)

(def gateway-mcp-start-server! mcp-start-server!)

(def gateway-mcp-test-server! mcp-test-server!)

(def gateway-projects-overview projects-overview)

(def gateway-provider-auth-cancel! provider-auth-cancel!)

(def gateway-provider-auth-complete! provider-auth-complete!)

(def gateway-provider-auth-poll! provider-auth-poll!)

(def gateway-provider-auth-start! provider-auth-start!)

(def gateway-provider-auth-submit-key! provider-auth-submit-key!)

(def gateway-provider-limits provider-limits)

(def gateway-provider-model-options provider-models)

(def gateway-provider-remove! provider-remove!)

(def gateway-provider-status provider-status)

(def gateway-reconcile-running-turns! reconcile-running-turns!)

(def gateway-release-session! release-session!)

(def gateway-release-session-runtime! release-session-runtime!)

(def gateway-reorder-project-sessions! reorder-project-sessions!)

(def gateway-router-fleet router)

(def gateway-search-sessions search-sessions)

(def gateway-session-artifacts session-artifacts)

(def gateway-session-default-model-cached session-default-model-cached)

(def gateway-session-model session-model)

(def gateway-session-model-cached session-model-cached)

(def gateway-session-slashes session-slashes)

(def gateway-session-keybindings session-keybindings)

(def gateway-run-session-keybinding run-session-keybinding)

(def gateway-session-workspace session-workspace-info)

(def gateway-set-router-default! set-router-default!)

(def gateway-set-router-fallback! set-router-fallback!)

(def gateway-set-session-favorite! set-session-favorite!)

(def gateway-set-session-title! set-session-title!)

(def gateway-set-session-archived! set-session-archived!)

(def gateway-set-session-model! set-session-model!)

(def gateway-soul soul)

(def gateway-submit-turn! submit-turn!)

(def gateway-synthesize-speech! synthesize-speech!)

(def gateway-toggle-setting! toggle-setting!)

(def gateway-transcribe-audio! transcribe-audio!)

(def gateway-transcript transcript)

(def gateway-transcript-page transcript-page)

(def gateway-turn-trace turn-trace)

(def gateway-update-project! update-project!)

(def gateway-update-session-group! update-session-group!)

(def gateway-view-action! view-action!)

;; App-facing projections over the gateway's string-keyed provider payload.
(defonce ^:private router-cache* (atom nil))

(def ^:private router-cache-ttl-ms 30000)

(defn- invalidate-router-cache!
  []
  ;; Keep the displayed rows, but revoke any in-flight refresh's publication rights.
  (swap! router-cache* dissoc :at))

(defn set-context-session!
  "Send `session-id` with provider requests. Nil sends none. A change refreshes the router cache."
  [session-id]
  (let [session-id
        (some-> session-id
                str
                not-empty)

        [before _]
        (reset-vals! context-session* session-id)]

    (when (not= before session-id) (invalidate-router-cache!))))

(defonce ^:private reset-inflight* (atom {}))

(defn- reset-attempt-path
  [provider-id account-id]
  ["provider_reset_attempts" (:base-url (or @target* (configure! {}))) (name provider-id)
   account-id])

(defn pending-provider-reset?
  "An uncertain reset retains its non-secret attempt ID across TUI restarts."
  [provider-id account-id]
  (boolean (get-in (config/load-raw) (reset-attempt-path provider-id account-id))))

(defn reset-provider-limits!
  "Submit a confirmed reset, or retry the same durable account/gateway-scoped attempt.
   Concurrent callers share one result. A failed local save never sends a mutation."
  [provider-id account-id]
  (let [path
        (reset-attempt-path provider-id account-id)

        [pending owner?]
        (locking reset-inflight*
          (if-let [pending (get @reset-inflight* path)]
            [pending false]
            (let [pending (promise)]
              (swap! reset-inflight* assoc path pending)
              [pending true])))]

    (when owner?
      (try (let [saved
                 (config/update! #(if (get-in % path) % (assoc-in % path (str (random-uuid)))))

                 result
                 (consume-provider-reset-credit! provider-id account-id (get-in saved path))]

             (config/update! #(update-in % (pop path) dissoc (peek path)))
             (deliver pending {:result result}))
           (catch Exception e (deliver pending {:error e}))
           (finally (invalidate-router-cache!)
                    (locking reset-inflight* (swap! reset-inflight* dissoc path)))))
    (let [{:keys [result error]} @pending]
      (if error (throw error) result))))

(defn- router-cached
  "Render-frequency read: return the last snapshot immediately, even when cold.
   One background fetch refreshes stale data. Failures retain the snapshot and
   back off for the TTL; invalidation cannot let an older request win."
  []
  (let [now
        (now-ms)

        cached
        @router-cache*]

    (when (and (not (:refreshing? cached))
               (or (nil? (:at cached)) (>= (- now (long (:at cached))) (long router-cache-ttl-ms))))
      (let [pending (assoc cached
                      :at now
                      :refreshing? true)]
        (when (compare-and-set! router-cache* cached pending)
          (future (let [result (try {:rows (vec (router {:probe :changed}))} (catch Exception _ {}))
                        completed-at (now-ms)]

                    (swap! router-cache* (fn [current]
                                           (if (identical? pending current)
                                             (merge (dissoc current :refreshing?)
                                                    result
                                                    {:at completed-at})
                                             ;; Config changed while fetching. Release the single flight,
                                             ;; preserving the invalidation or newer authoritative rows.
                                             (dissoc current :refreshing?)))))))))
    (:rows cached)))

(defn watch-router!
  "Call listener (no arguments) when fresh router rows change. Never on cache misses."
  [id listener]
  (add-watch router-cache*
             id
             (fn [_ _ before after]
               (when (not= (:rows before) (:rows after)) (listener)))))

(defn unwatch-router! [id] (remove-watch router-cache* id))

(defn- model-entry
  [model]
  (if (map? model)
    (cond-> {:name (get model "name")}
      (contains? model "is_reasoning_effort_configurable")
      (assoc :reasoning-effort? (boolean (get model "is_reasoning_effort_configurable")))

      (contains? model "verbosity_style")
      (assoc :verbosity-style
        (some-> (get model "verbosity_style")
                keyword))

      (contains? model "thinking_display_style")
      (assoc :thinking-display-style
        (some-> (get model "thinking_display_style")
                keyword))

      ;; Exact rungs for the reasoning picker, weakest first; [] when none.
      (contains? model "reasoning_effort_options")
      (assoc :reasoning-effort-options (vec (get model "reasoning_effort_options"))))
    {:name (str model)}))

(defn- provider-entry
  [row]
  (let [models (mapv model-entry (or (get row "model_details") (get row "models") []))]
    (cond-> {:id (keyword (get row "id"))
             :label (get row "label")
             :models models
             :status (or (get row "status") {})
             :is-default (boolean (get row "is_default"))
             :default-model (get row "default_model")
             :is-fallback (boolean (get row "is_fallback"))
             :fallback-model (get row "fallback_model")}
      (get row "reasoning_level")
      (assoc :reasoning-level (get row "reasoning_level"))

      (get row "reasoning_effort")
      (assoc :reasoning-effort (get row "reasoning_effort"))

      (get row "base_url")
      (assoc :base-url (get row "base_url"))

      (contains? row "is_managed")
      (assoc :is-managed (boolean (get row "is_managed")))

      (get row "auth_kind")
      (assoc :auth-kind (keyword (get row "auth_kind"))))))

(defn configured-providers
  "Explicit startup/dialog fetch. Seed the renderer's snapshot with the response."
  ([] (configured-providers nil))
  ([opts]
   (let [rows (vec (router opts))]
     (swap! router-cache* assoc :at (now-ms) :rows rows)
     (mapv provider-entry rows))))

;; The footer reads the providers several times in every full frame. The rows change only when a
;; router read lands, so the entries are converted once for each rows value.
(defonce ^:private provider-entries* (atom nil))

(defn configured-providers-cached
  []
  (let [rows
        (router-cached)

        cached
        @provider-entries*]

    (if (and cached (identical? rows (:rows cached)))
      (:entries cached)
      (let [entries (mapv provider-entry rows)]
        (reset! provider-entries* {:rows rows :entries entries})
        entries))))

(defn authenticated-preset-providers [] [])

(defn picker-fleet [] (configured-providers-cached))

(defn get-router [] {:providers (configured-providers-cached)})

(defn model-name
  [model]
  (some-> (if (map? model) (:name model) model)
          str))

(defn- provider-model
  [provider requested-model]
  (let [models
        (:models provider)

        wanted
        (some-> requested-model
                str)

        selected
        (or (some #(when (= wanted (model-name %)) %) models)
            (some #(when (= (:default-model provider) (model-name %)) %) models)
            (first models)
            (when wanted {:name wanted}))]

    (when selected (assoc selected :provider (:id provider)))))

(defn resolve-effective-model
  ([router]
   (let [providers
         (:providers router)

         provider
         (or (some #(when (:is-default %) %) providers) (first providers))]

     (when provider (provider-model provider (:default-model provider)))))
  ([router _routing] (resolve-effective-model router)))

(defn resolve-model-info
  [router provider-id model]
  (let [providers
        (:providers router)

        provider
        (or (some #(when (= (some-> provider-id
                                    keyword)
                            (:id %))
                     %)
                  providers)
            (some #(when (:is-default %) %) providers)
            (first providers))]

    (when provider (provider-model provider model))))

(defn resolve-session-default-model
  "Resolved model map for the default that session `sid` routes to without a
   pin. A project `.vis/config.yml` overlay can set that default (issue #311),
   so the session's own gateway answer comes first. The global router default is
   the fallback before that answer arrives.

   The answer names an exact pair. A project can define a provider or a model that
   the global fleet does not list. Such a pair keeps its own names, without
   capability data. It never changes to another listed model."
  [router sid]
  (let [{:keys [provider model]}
        (some-> sid
                gateway-session-default-model-cached)

        provider-id
        (some-> provider
                keyword)

        wanted
        (some-> model
                str
                not-empty)]

    (if (and provider-id wanted)
      (let [entry (some #(when (= provider-id (:id %)) %) (:providers router))]
        (assoc (or (some #(when (= wanted (model-name %)) %) (:models entry)) {:name wanted})
          :provider provider-id))
      (resolve-effective-model router))))

(defn reasoning-effort-configurable? [model] (not (false? (:reasoning-effort? model))))

(defn verbosity-configurable? [model] (some? (:verbosity-style model)))

(defn thinking-display-configurable? [model] (some? (:thinking-display-style model)))

(defn- nearest-reasoning-effort
  "The rung of `options` that a turn sends for `wanted`, as svar's
   `nearest-reasoning-effort` picks it: `wanted` when offered, else the strongest
   offered rung below it, else the weakest. `ladder` orders every rung."
  [ladder options wanted]
  (let [rank (zipmap ladder (range))]
    (cond (some #{wanted} options) wanted
          (and (seq options) (contains? rank wanted))
          (or (last (filter #(< (long (get rank % -1)) (long (get rank wanted))) options))
              (first options)))))

(defn reasoning-choices
  "What the reasoning picker offers for `model` under the session `settings`:
   `{:id setting-id :label title :choices [...] :current choice}`, choices
   lightest first.

   Simplified thinking modes offer `reasoning_level`. With them off, a model that
   offers exact rungs offers those rungs, and `:current` is the rung that the next
   turn sends for the saved `reasoning_effort`. A model without rungs keeps
   `reasoning_level`. The `*-choices` and `*-label` keys hold the choices and the
   label of each setting row."
  [model settings]
  (let [options (vec (:reasoning-effort-options model))]
    (if (and (false? (:simplified-thinking-modes settings)) (seq options))
      {:id "reasoning_effort"
       :label (:reasoning-effort-label settings)
       :choices options
       :current (some->> (:reasoning-effort settings)
                         name
                         (nearest-reasoning-effort (:reasoning-effort-choices settings) options))}
      {:id "reasoning_level"
       :label (or (:reasoning-level-label settings)
                  (:label (toggles/toggle-spec "reasoning_level")))
       :choices (mapv name
                      (or (not-empty (:reasoning-level-choices settings))
                          (:choices (toggles/toggle-spec "reasoning_level"))))
       :current (some-> (:reasoning-level settings)
                        name)})))

(defn router-initialized?
  "A successful router snapshot is present and has not been invalidated."
  []
  (let [cached @router-cache*]
    (boolean (and (:at cached) (contains? cached :rows)))))

(defn set-provider-thinking!
  "PATCH /v1/router role `thinking`: set the default `setting` of `provider-id`, either
   `reasoning_level` or `reasoning_effort`. Sessions without their own value use it.
   A nil `value` removes the default."
  [provider-id setting value]
  (patch-router! {"role" "thinking" "provider" (name provider-id) "setting" setting "value" value})
  (invalidate-router-cache!)
  nil)

(defn rebuild-router! [& _] (invalidate-router-cache!) (get-router))

(defn refresh-cached-routers! [& _] (invalidate-router-cache!) nil)

(defn reload-config! [] (invalidate-router-cache!) nil)

(defn load-config-raw [] (config/load-raw))

(defn update-machine-config! [f] (config/update! f))

(defn load-config
  "The router fleet and both tags. `opts` passes to [[router]]."
  ([] (load-config nil))
  ([opts]
   (let [providers
         (configured-providers opts)

         primary
         (or (some #(when (:is-default %) %) providers) (first providers))

         fallback
         (some #(when (:is-fallback %) %) providers)]

     {:providers providers
      :default-provider (some-> primary
                                :id
                                name)
      :default-model (or (:default-model primary)
                         (some-> primary
                                 :models
                                 first
                                 model-name))
      :fallback-provider (some-> fallback
                                 :id
                                 name)
      :fallback-model (:fallback-model fallback)})))

(defn resolve-default-selection
  [_config fleet]
  (when-let [provider (or (some #(when (:is-default %) %) fleet) (first fleet))]
    {:provider-id (:id provider)
     :model (or (:default-model provider)
                (some-> provider
                        :models
                        first
                        model-name))}))

(defn provider-presets
  []
  (mapv (fn [row]
          (cond-> {:id (keyword (get row "id"))
                   :label (get row "label")
                   :models (mapv model-entry (get row "models"))
                   :auth-kind (some-> (get row "auth_kind")
                                      keyword)
                   :is-local (boolean (get row "is_local"))}
            (get row "base_url")
            (assoc :base-url (get row "base_url"))

            (get row "api_style")
            (assoc :api-style (keyword (get row "api_style")))))
        (get (send-json! "GET" "/v1/provider-presets") "presets")))

(defn gateway-add-provider!
  [provider-id base-url]
  (let [answer (send-json! "POST"
                           "/v1/providers"
                           (cond-> {:id (name provider-id)}
                             (not (str/blank? (str base-url)))
                             (assoc :base_url base-url)))]
    (invalidate-router-cache!)
    answer))

(def provider-local-no-auth-ids #{:ollama :lm-studio})

(defn provider-default-model-configs [provider] (vec (:models provider)))

(defn provider-default-model-names [provider] (mapv model-name (:models provider)))

(defn provider-config-with-models [provider models] (assoc provider :models (vec models)))

(defn provider-command-minted? [provider] (some? (:api-key-command provider)))

(defn provider-by-id
  [provider-id]
  (some #(when (= (keyword provider-id) (:id %)) %) (configured-providers-cached)))

(defn display-label
  "The gateway `label` of `provider-id`: the catalog brand, else the id as its author wrote it."
  [provider-id]
  (or (some-> (provider-by-id provider-id)
              :label
              not-empty)
      (some-> provider-id
              name
              not-empty)
      "Provider"))

(defn provider-reset-summary
  "Human-readable reset allowance. Missing or failed reads never mean zero."
  [credits]
  (case (:status credits)
    :ok
    (str (:available-count credits)
         (if (= 1 (:available-count credits)) " limit reset available" " limit resets available"))

    :unsupported
    "Limit resets are not available for this account."

    "Available resets could not be checked."))

(defn provider-status-md
  [provider status limits]
  (str "# "
       (display-label (:id provider))
       "

"
       (if (get status "is_authenticated") "Authenticated" "Not authenticated")
       (when (= "openai-codex" (name (:id provider)))
         (str "\n\n" (provider-reset-summary (get-in limits [:dynamic :reset-credits]))))
       (when-let [message (or (get status "error") (:message (:error limits)))]
         (str "

" message))))

(defn structurally-silent? [block] (boolean (:vis/structurally-silent? block)))

;; Pure client-side projections and process-local UI state.
(def abbreviate-home paths/abbreviate-home)

(defn workspace-normalize-root [path] (.getCanonicalPath (io/file (str path))))

(def format-date fmt/format-date)

(def format-duration fmt/format-duration)

(def format-meta-line fmt/format-meta-line)

(def meta-fallback-note fmt/meta-fallback-note)

(def meta-summary-line fmt/meta-summary-line)

(def display-model-name fmt/display-model-name)

(def markdown->ast presentation/markdown->ast)

(def reasoning->ast presentation/reasoning->ast)

(def council->ast presentation/council->ast)

(def url-spans presentation/url-spans)

(def reasoning-preview-line-limit presentation/reasoning-preview-line-limit)

(def reasoning-collapse-min-hidden presentation/reasoning-collapse-min-hidden)

(def parse-block-display presentation/parse-block-display)

(def extract-text presentation/extract-text)

(def result-card form/result-card)

(def form->display form/->display)

(def form-with-display form/with-display)

(def form<-wire form/<-wire)

(def non-blank util/non-blank)

(def utf8 util/utf8)

(def wire-key wire/wire-key)

(def wire->engine wire/->engine)

(def error-message error/error-message)

(def format-error error/format-error)

(def make-progress-tracker progress/make-progress-tracker)

(def worker-future cancellation/worker-future)

(def cancellation-token cancellation/cancellation-token)

(def cancellation-set-future! cancellation/cancellation-set-future!)

(def cancellation? cancellation/cancellation?)

(def cancel! cancellation/cancel!)

(def notifications notifications/notifications)

(def notify! notifications/notify!)

(def dismiss-notification! notifications/dismiss!)

(def show-notifications! notifications/show!)

(def page-notifications! notifications/page!)

(def watch-notifications! notifications/watch!)

(def unwatch-notifications! notifications/unwatch!)

(def register-toggle! toggles/register-toggle!)

(def registered-toggles toggles/registered-toggles)

(def toggles-for-channel toggles/toggles-for-channel)

(def toggle-spec toggles/toggle-spec)

(def toggle-value toggles/value-of)

(def toggle-enabled? toggles/enabled?)

(def toggle-set-value! toggles/set-value!)

(def toggle-cycle-value! toggles/cycle-value!)

(def toggle-reset-to-default! toggles/reset-to-default!)

(def toggle-add-listener! toggles/add-listener!)

(defn registered-slashes [] @slash-cache*)

(defn slash-parse
  [text]
  (when-let [command (some-> (str text)
                             str/trim
                             (str/split #"\s+")
                             first)]
    (when (str/starts-with? command "/")
      {:path (->> (str/split (subs command 1) #"/")
                  (remove str/blank?)
                  vec)})))

(defn publish-channel-event!
  [channel event]
  (doseq [[_ listener] (get @channel-listeners* channel)]
    (try (listener event) (catch Throwable _ nil)))
  event)

(defn add-channel-event-listener!
  [channel id listener]
  (swap! channel-listeners* assoc-in [channel id] listener)
  id)

(defn remove-channel-event-listener!
  [channel id]
  (swap! channel-listeners* update channel dissoc id)
  nil)

(defn add-title-listener!
  [sid listener]
  (swap! title-listeners* assoc-in [(str sid) :settled] listener)
  listener)

(defn remove-title-listener!
  [sid _listener]
  (swap! title-listeners* update (str sid) dissoc :settled)
  nil)

(defn add-title-pending-listener!
  [sid listener]
  (swap! title-listeners* assoc-in [(str sid) :pending] listener)
  listener)

(defn remove-title-pending-listener!
  [sid _listener]
  (swap! title-listeners* update (str sid) dissoc :pending)
  nil)

;; The real terminal and the real stdout belong to `tui.tty`; every consumer
;; reaches them through this namespace, so keep these as plain aliases.
(def tty-in tty/tty-in)

(def tty-out tty/tty-out)

(def original-stdout tty/original-stdout)

(def ^:private format-log-signal (tel/format-signal-fn))

(defn- log-line
  "Telemere text line without the host name, and without the kind of a plain
   `log!` signal: the same line as the engine's diagnostic logs."
  [signal]
  (format-log-signal (cond-> (dissoc signal :host)
                       (= :log (:kind signal))
                       (dissoc :kind))))

(defn- add-file-handler!
  "Install the one file sink at `min-level`; a second call replaces the first sink.
   A bounded dropping queue keeps diagnostic IO off the input and render threads."
  [min-level]
  (tel/add-handler! :file/tui
                    (tel/handler:file {:path (paths/log-file)
                                       :output-fn log-line
                                       :interval :daily
                                       :max-file-size 8000000
                                       :max-num-parts 8
                                       :max-num-intervals 14
                                       :gzip-archives? true})
                    {:min-level min-level :async {:mode :dropping :buffer-size 2048 :n-threads 1}}))

(defn init!
  "The standalone client owns its file sink; no engine init runs in this process."
  []
  (add-file-handler! :info)
  (tel/log! {:level :info
             :id ::diagnostics-ready
             :msg "TUI diagnostics enabled: all frames, input stalls, and terminal events"})
  true)

(defn debug-logs!
  "Write debug signals to the log file too. The terminal is the screen, so `--debug`
   has no console here."
  []
  (tel/set-min-level! :debug)
  (add-file-handler! :debug)
  true)

(defn shutdown!
  []
  (reset! client-finalizing? true)
  (try (shutdown-subscriptions!) (release-client!) (finally (tel/remove-handler! :file/tui)))
  true)
