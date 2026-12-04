(ns com.blockether.vis.internal.gateway.client
  "HTTP/SSE client for the long-lived gateway daemon.

   Interactive channels call this facade instead of `gateway.state` directly. It
   discover-or-starts the one daemon for the current DB, then speaks the same
   HTTP/SSE API every other client uses. This is the thin-client half of the
   gateway-daemon plan: token refresh, turn execution, and live streaming happen
   in ONE process.

   WHICH daemon is a policy of this namespace: normally the one this machine
   manages for the current DB, or — through `connect-remote!` (the `--gateway`
   flag / `VIS_GATEWAY_URL`) — a gateway on another machine, attached to over HTTP
   and never spawned, restarted or stopped from here."
  (:require [babashka.http-client :as http]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.activity :as activity-contract]
            [com.blockether.vis.contract.gateway :as gateway-contract]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.gateway.discovery :as discovery]
            [com.blockether.vis.internal.gateway.diagnostics :as diagnostics]
            [com.blockether.vis.internal.gateway.runtime :as protocol]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.util :as util])
  (:import (java.io BufferedInputStream BufferedReader File InputStream InputStreamReader)
           (java.lang ProcessBuilder$Redirect)
           (java.net InetAddress NetworkInterface URI URLEncoder)
           (java.nio.charset StandardCharsets)
           (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)
           (java.util.concurrent TimeUnit)
           (java.util.concurrent.locks ReentrantLock)))

(def ^:private DEFAULT_PORT 7890)

(def ^:private DEFAULT_HOST "127.0.0.1")

(def ^:private health-probe-timeout-ms 1500)

;; A cold CPython initialization exceeded 40 seconds on the reported WSL host. The
;; catalog request runs off the UI thread, but its transport must survive that first load.
;; A session create waits for the same first load of the extensions of its project (#493).
(def cold-load-timeout-ms 120000)

(def ^:private occupied-port-registry-wait-ms 3000)

(defonce ^:private http-client
  (delay
    ;; HTTP/1.1 + NO default accept-encoding on purpose: the loopback daemon streams
    ;; plain `text/event-stream`; gzip or HTTP/2 framing would buffer the SSE
    ;; body and defeat BOTH the line reader and the idle watchdog in
    ;; `open-sse-events!`. Same babashka.http-client stack svar and every
    ;; provider already use — one HTTP client library across the codebase.
    (http/client {:follow-redirects :normal
                  :connect-timeout 2000
                  :version :http1.1
                  :request {:headers {"accept" "*/*"}}})))

(defonce ^:private oauth-http-client
  ;; OAuth never follows a gateway redirect: even a one-use code stays on the
  ;; paired origin. Keep the shared client for unrelated transports such as SSE.
  (delay (http/client {:follow-redirects :never :connect-timeout 2000 :version :http1.1})))

(defonce ^:private cached-entry (atom nil))

(defonce ^:private ensure-locks
  ;; One slow-path lock per canonical DB. A process normally touches one DB;
  ;; retaining the lock ensures no waiter can race a newly-created replacement.
  (atom {}))

(defn- ensure-lock-for
  ^ReentrantLock [db]
  (let [key (discovery/registry-key db)]
    (get (swap! ensure-locks update key #(or % (ReentrantLock.))) key)))

(defn- call-with-ensure-lock
  [db f]
  (let [^ReentrantLock lock (ensure-lock-for db)]
    (.lock lock)
    (try (f) (finally (.unlock lock)))))

;; Freshness debounce: `ensure-gateway!` verifies the daemon with a full HTTP
;; GET /healthz probe on EVERY call. The TUI footer/poll loop calls it dozens of
;; times a second, so that doubled every gateway request (probe + real call) and
;; dominated client-side allocation (reflective interop around the old raw
;; transport response and futures) on the render JVM. The JSON layer is charred
;; (reflection-free); transport interop was the churn. We keep the belt-and-suspenders probe but only re-run it once per
;; `entry-probe-ttl-ms`; within the window a cheap pid-liveness check suffices.
(def ^:private entry-probe-ttl-ms 4000)

(defonce ^:private entry-fresh-until-ns (atom 0))

(defonce ^:private client-id (atom nil))

(defonce ^:private release-hook-installed? (atom false))

(defonce ^:private client-finalizing? (atom false))

;; Multiplexed subscription: ONE SSE connection for MANY sessions.
;;
;; A channel watching N sessions previously opened N SSE sockets (+N client
;; futures +N server heartbeat threads). `mux-subscribe!` instead folds every
;; watched session down a SINGLE process-wide connection to `/v1/events?sids=…`,
;; demuxed by each event's `:session_id`. Opening/closing a tab just edits the
;; session set and reconnects (resuming each session from its advanced cursor).

(defonce ^:private mux
  ;; {:subs {sid {:sinks {sub-id fn} :cursor-atom atom<long>}}
  ;;  :epoch long :future f :stream in}
  (atom {:subs {} :epoch 0 :future nil :stream nil}))

(def ^:private client-label
  "How this process names itself in the version handshake — what the mismatch
   panel prints as the client half."
  "vis")

(defonce ^:private gateway-handshake*
  ;; The daemon's advertised {:protocol :min-client :min-gateway :version},
  ;; captured from the /healthz probe every attach already pays for. nil until
  ;; the first probe; all-nil fields when the daemon is too old to advertise.
  (atom nil))

(defonce ^:private stale-bounce-attempted?
  ;; One version-driven restart per process, ever: see [[bounce-stale-daemon!]].
  (atom false))

(defonce ^:private newer-daemon-reported?
  ;; One notice per process, ever: see [[report-newer-daemon!]].
  (atom false))

(defn- db-target [] (config/resolve-db-spec))

(defn- enc [x] (URLEncoder/encode (str x) StandardCharsets/UTF_8))

(def ^:private REMOTE_URL_ENV "VIS_GATEWAY_URL")

(def ^:private REMOTE_TOKEN_ENV "VIS_GATEWAY_TOKEN")

(defonce ^:private remote-gateway*
  ;; The gateway this process drives INSTEAD of the daemon it manages for the
  ;; local DB, or nil for that daemon. `::unset` means the environment has not
  ;; been read yet: `remote-gateway` runs on every `ensure-gateway!` (dozens of
  ;; times a second under the TUI), so the env lookup resolves exactly once.
  (atom ::unset))

(defn- remote-scheme-port
  "Port for a `--gateway` value that named none: the HTTPS default for a TLS
   endpoint (a tunnel or reverse proxy), else the standard gateway port."
  [scheme]
  (if (= "https" scheme) 443 DEFAULT_PORT))

(defn- remote-entry
  "The daemon entry for gateway `url`, or nil when `url` is blank.

   `url` is a host (`10.0.0.5`), a host:port (`10.0.0.5:7890`) or a full
   `http(s)://host[:port][/prefix]`; a bare value is plain HTTP on the standard
   port. `token` is that gateway's bearer token, and nil is legitimate: a daemon
   bound to loopback runs auth-free, so an SSH tunnel needs the host alone."
  [url token]
  (when-let [raw (not-empty (str/trim (str url)))]
    (let [trimmed (str/replace raw #"/+$" "")
          absolute
          (if (re-find #"^[A-Za-z][A-Za-z0-9+.-]*://" trimmed) trimmed (str "http://" trimmed))
          ^URI uri (try (URI. absolute) (catch Exception _ nil))
          scheme (when uri
                   (some-> (.getScheme uri)
                           str/lower-case))
          host (when uri (not-empty (.getHost uri)))
          declared-port (long (if uri (.getPort uri) -1))
          prefix (str/replace (str (when uri (.getRawPath uri))) #"/+$" "")]

      (when-not (and host (contains? #{"http" "https"} scheme))
        (throw (ex-info (str "not a gateway address: "
                             (wire/json-str (str url))
                             ". Use HOST, HOST:PORT or http(s)://HOST[:PORT].")
                        {:type :gateway/invalid-remote-url :url (str url) :vis/user-error true})))
      (let [port (if (pos? declared-port) declared-port (remote-scheme-port scheme))]
        {:base-url (str scheme "://" host ":" port prefix)
         :host host
         :port port
         :secret (not-empty (str/trim (str token)))
         :remote? true}))))

(defn connect-remote!
  "Aim EVERY gateway call in this process at the gateway at `url` (the `--gateway`
   flag, `VIS_GATEWAY_URL`) instead of the daemon this machine manages: attach over
   HTTP, and never spawn, restart or stop it — a gateway on another machine is not
   ours to run. Returns the target entry, or nil when `url` is blank (stay local)."
  [{:keys [url token]}]
  (reset! remote-gateway* (remote-entry url token)))

(defn remote-gateway
  "The remote gateway target for this process, or nil when the locally managed
   daemon owns the work. `connect-remote!` wins; otherwise `VIS_GATEWAY_URL` and
   `VIS_GATEWAY_TOKEN` are read exactly once."
  []
  (let [current @remote-gateway*]
    (if (identical? ::unset current)
      (reset! remote-gateway* (remote-entry (System/getenv REMOTE_URL_ENV)
                                            (System/getenv REMOTE_TOKEN_ENV)))
      current)))

(defn- base-url
  [{:keys [host port] :as entry}]
  (or (:base-url entry)
      (str "http://" (util/url-host (or host DEFAULT_HOST)) ":" (or port DEFAULT_PORT))))

(def ^:private startup-max-wait-ms
  "Longest wait for a managed gateway that is still starting. A cold JVM start
   compiles the engine from source and a first start may prepare extensions, so a
   slow machine can need minutes; a daemon that exits ends the wait at once."
  600000)

(defn- send-http!
  "Perform a babashka.http-client request against gateway `entry`. `method` is a
   verb string (\"GET\"/\"POST\"/\"PATCH\"/\"DELETE\"/…); `opts` may carry `:body`
   (serialized to JSON unless `:raw-body?` is true) and `:as` ∈
   #{:string :bytes :stream} (default :string). `:throw false`, so 4xx/5xx come
   back as a response map. A stream request asks for `text/event-stream` with
   compression disabled so the SSE body stays byte-live. Any other request to a
   gateway on another machine asks for gzip; the HTTP client inflates the answer.
   A loopback exchange stays plain: compression pays only over a network."
  [{:keys [secret remote?] :as entry} method path
   {:keys [body as timeout-ms headers raw-body?] :or {as :string timeout-ms 30000}}]
  (let [oauth?
        (boolean (re-matches
                   #"/v1/(?:providers|mcp/servers)/[^/]+/auth/(?:start|complete|poll|cancel)"
                   path))

        uri
        (URI. ^String (base-url entry))

        loopback?
        (contains? #{"127.0.0.1" "localhost" "::1" "[::1]"} (.getHost uri))]

    (when (and oauth? (not loopback?) (or (not= "https" (.getScheme uri)) (str/blank? secret)))
      (throw (ex-info "OAuth requires a paired HTTPS gateway or a loopback tunnel."
                      {:type :gateway/insecure-oauth :vis/user-error true})))
    (http/request
      (cond-> {:client (if oauth? @oauth-http-client @http-client)
               :method (keyword (str/lower-case method))
               :uri (str (base-url entry) path)
               :timeout timeout-ms
               :throw false
               :as as
               :headers (cond-> (merge (protocol/client-headers client-label)
                                       headers
                                       {"Accept"
                                        (if (= as :stream) "text/event-stream" "application/json")})
                          (not remote?)
                          (assoc "X-Vis-Client-Pid" (str (discovery/current-pid)))

                          (some? @client-id)
                          (assoc "X-Vis-Client-Id" (str @client-id))

                          (seq (str secret))
                          (assoc "Authorization"
                            (str "Bearer " secret) "X-Vis-Gateway-Secret"
                            (str secret))

                          (= as :stream)
                          (assoc "Accept-Encoding" "identity")

                          (and remote? (not= as :stream))
                          (assoc "Accept-Encoding" "gzip"))}
        (some? body)
        (assoc :body (if raw-body? body (wire/json-str body)))

        oauth?
        (assoc-in [:headers "Cache-Control"] "no-store")

        (and (some? body) (not raw-body?))
        (assoc-in [:headers "Content-Type"] "application/json")))))

(defn- parse-json-body [^String body] (or (wire/parse-json body) {}))

(defn- await-store-ready!
  [entry timeout-ms]
  (let [deadline (+ (System/nanoTime) (.toNanos TimeUnit/MILLISECONDS
                                               (min (long startup-max-wait-ms) (long timeout-ms))))]
    (loop []
      (let [remaining (.toMillis TimeUnit/NANOSECONDS (- deadline (System/nanoTime)))]
        (when (pos? remaining)
          (let [{:keys [status]} (send-http! entry "GET" "/readyz"
                                             {:timeout-ms (min remaining (long health-probe-timeout-ms))})]
            (cond
              (= 200 status) true
              (= 503 status) (do (Thread/sleep (min remaining 100)) (recur))
              :else false)))))))

(defn- start-error-body
  "Read the short startup error without consuming an unrelated streaming response."
  [body]
  (cond
    (instance? BufferedInputStream body)
    (let [^BufferedInputStream in body]
      (.mark in 1024)
      (let [prefix (.readNBytes in 1024)]
        (.reset in)
        (String. prefix StandardCharsets/UTF_8)))
    (bytes? body) (String. ^bytes body StandardCharsets/UTF_8)
    :else body))

(defn- send-replayable!
  [entry method path {:keys [timeout-ms] :as opts}]
  (let [{:keys [status body] :as response} (send-http! entry method path opts)]
    (if (and (= 503 status) (not= "/readyz" path))
      (let [stream? (instance? InputStream body)
            body (if stream? (BufferedInputStream. ^InputStream body) body)]
        (if (and (= "store-starting" (get-in (wire/parse-json (start-error-body body)) ["error" "type"]))
                 (await-store-ready! entry (or timeout-ms startup-max-wait-ms)))
          ;; The server refused the first request before dispatching it.
          (do (when stream? (.close ^InputStream body))
              (send-http! entry method path opts))
          (assoc response :body body)))
      response)))

(defn- gw-send!
  [entry method path {:keys [raw-body? body] :as opts}]
  (if (and raw-body? (instance? InputStream body))
    ;; The HTTP client consumes the stream. Stage it once to replay it without
    ;; keeping the entire upload in memory.
    (with-open [^InputStream in body]
      (let [file (Files/createTempFile (.toPath (paths/temp-dir))
                                       "vis-gateway-upload" ".bin" (make-array FileAttribute 0))]
        (try (with-open [out (io/output-stream (.toFile file))] (io/copy in out))
             (send-replayable! entry method path (assoc opts :body file))
             (finally (Files/deleteIfExists file)))))
    (send-replayable! entry method path opts)))

(defn- note-handshake!
  "Record the daemon's advertised version contract from a `/healthz` body — the
   probe EVERY attach already pays for, so compatibility costs no extra round
   trip. A daemon without a `protocol` block records all-nils and is rejected.
   Returns the body unchanged."
  [body]
  (reset! gateway-handshake* (gateway-contract/wire->handshake (get body "protocol")))
  body)

(defn compatibility
  "This client's verdict on the daemon it last probed — the SAME pure comparison
   the gateway runs on us ([[gateway-contract/verdict]]), so the two halves never
   disagree about which one is out of date."
  []
  (protocol/client-verdict client-label @gateway-handshake*))

(defn- lifecycle-protocol-headers
  "Let local status/stop cross ONLY a gateway-too-old boundary.

   `/healthz` already identified the peer and remains protocol-open. Its advertised
   protocol is safe to echo as this request's minimum for two lifecycle routes: the
   status shape is read fail-closed by [[daemon-idle?]], and stop either follows that
   idle proof or an explicit human command. Session data still goes through the real
   minimum and is refused. This narrow bridge is what lets a freshly updated runtime
   release the old gateway instead of failing the update on its safety query."
  []
  (let [{:keys [reason gateway-protocol]} (compatibility)]
    (when (and (= "gateway-too-old" reason) gateway-protocol)
      {"x-vis-min-gateway-protocol" (str gateway-protocol)})))

(defn- newer-daemon-line
  "The stderr line for a daemon running a strictly NEWER release than this build, or
   nil when this build is not the half that is behind. Pure, so the copy is read in a
   test without capturing a process stream."
  [{:keys [behind gateway-version client-version]}]
  (when (= "client" behind)
    (str "vis-agent: gateway is running Vis "
         gateway-version
         " - this build is "
         (or client-version "older")
         ". Install it here with: vis-agent update")))

(defn- report-newer-daemon!
  "Say that line ONCE per process. Nothing is refused and nothing is restarted - the
   protocols match, and a client never pulls a fresh daemon back to its own code
   ([[bounce-stale-daemon!]]) - so without it the human is never told that a newer Vis
   is already installed and serving them. Returns the line it said, nil for silence.
   Never throws."
  [verdict]
  (when-let [line (newer-daemon-line verdict)]
    (when (compare-and-set! newer-daemon-reported? false true)
      (try (.println ^java.io.PrintStream System/err line) (catch Throwable _ nil))
      line)))

(defn- assert-compatible!
  "Refuse to drive a daemon whose wire protocol this build cannot speak, with the
   rendered mismatch screen attached. Returns `entry` when compatible - reporting a
   compatible daemon that is simply a newer release ([[report-newer-daemon!]])."
  [entry]
  (let [v (compatibility)]
    (when-not (:is-compatible v) (throw (protocol/incompatible-ex v)))
    (report-newer-daemon! v)
    entry))

(defn- send-json-with-entry!
  ([entry method path] (send-json-with-entry! entry method path nil nil))
  ([entry method path body] (send-json-with-entry! entry method path body nil))
  ([entry method path body opts]
   (let [response
         (gw-send! entry method path (assoc (or opts {}) :body body))

         status
         (long (:status response))

         parsed
         (parse-json-body (:body response))

         ;; `error-response` nests the reason under `error.message`; older routes
         ;; answer a flat `message`. Read BOTH, or a rejected request surfaces as a
         ;; bare "gateway HTTP 400" and the caller's dialog explains nothing.
         reason
         (or (get parsed "message") (get-in parsed ["error" "message"]))]

     (when (>= status 400)
       (throw
         (if (= status 401)
           (ex-info
             (str
               "could not authenticate to the gateway (HTTP 401: "
               (or reason "unauthorized")
               "). It demands a bearer token and this client presented "
               "none, or the wrong one. "
               (if (:remote? entry)
                 "Pass the token that gateway printed at startup: --gateway-token TOKEN (or VIS_GATEWAY_TOKEN)."
                 "Run the client on the SAME machine as the gateway (it reads the token from ~/.vis), or reach it with --gateway HOST --gateway-token TOKEN."))
             (assoc parsed
               :http-status status
               :vis/user-error true))
           ;; Any other 4xx is the gateway refusing THIS request with a sentence for
           ;; the person (unknown MCP server, invalid configuration, ...); a 5xx is a fault.
           (ex-info (or reason (str "gateway HTTP " status))
                    (cond-> (assoc parsed :http-status status)
                      (< status 500)
                      (assoc :vis/user-error true))))))
     parsed)))

(defn- probe-entry?
  [{:keys [secret remote?] :as entry}]
  (let [healthy? (try (let [response
                            (gw-send! entry "GET" "/healthz" {:timeout-ms health-probe-timeout-ms})
                            body (note-handshake! (parse-json-body (:body response)))]

                        (boolean (and (= 200 (:status response))
                                      (= "ok" (get body "status"))
                                      ;; A local daemon must prove our registry secret matched.
                                      (or (true? (get body "secret_match"))
                                          (and remote? (str/blank? (str secret)))))))
                      (catch Throwable _ false))]
    (diagnostics/observe-probe! entry healthy?)
    healthy?))

(defn- port-free?
  "True when nothing is accepting TCP connections on host:port — i.e. a previous
   daemon has fully released it, so a respawn on the same port won't bind-race."
  [^String host port]
  (try (with-open [sock (java.net.Socket.)]
         (.connect sock (java.net.InetSocketAddress. host (int port)) 200)
         false)
       (catch Throwable _ true)))

(defn- await-port-free!
  "Block (bounded) until nothing is listening on host:port. True when the port was
   released, false on timeout."
  [host port timeout-ms]
  (util/poll (+ (util/now-ms) (long timeout-ms))
             50
             #(if (port-free? (str host) port) (reduced true) false)))

(defn- retire-loopback-orphan!
  "Stop a registry-less standard loopback gateway before replacing it.

   The stable token and `/healthz` prove that this is Vis and that it owns `db`,
   but a missing registry means the daemon's launch environment is unknown. Never
   reattach to it: shut it down, wait for its port to close, then let discovery
   launch this process's gateway."
  [db host port]
  (when (and (= DEFAULT_HOST host) (nil? (discovery/read-registry db)))
    (try
      (let [token-file
            (discovery/default-token-file)

            secret
            (when (.exists token-file)
              (some-> (slurp token-file)
                      str/trim
                      not-empty))

            candidate
            (when secret {:host host :port port :secret secret})

            response
            (when candidate
              ;; Health normally repairs a missing registry. Keep this diagnostic probe
              ;; side-effect-free so we can retire only a genuine orphan.
              (gw-send! candidate
                        "GET"
                        "/healthz"
                        {:timeout-ms health-probe-timeout-ms
                         :headers {"X-Vis-Suppress-Registry-Recovery" "true"}}))

            body
            (when (= 200 (:status response)) (note-handshake! (parse-json-body (:body response))))

            pid
            (get body "pid")

            daemon-db
            (get body "db")]

        (when (and (= "ok" (get body "status"))
                   (true? (get body "secret_match"))
                   pid
                   (discovery/pid-alive? pid)
                   daemon-db
                   (= (discovery/registry-key db) (discovery/registry-key daemon-db))
                   (not (discovery/start-in-progress? db))
                   (nil? (discovery/read-registry db)))
          (let [stop-response (gw-send! (assoc candidate :pid pid) "POST" "/v1/admin/stop" {})]
            (when (<= 200 (long (:status stop-response)) 299) (await-port-free! host port 3000)))))
      (catch Throwable t (cancellation/preserve-interrupt! t) nil))))

(def ^:private spinner-frames ["⠋" "⠙" "⠹" "⠸" "⠼" "⠴" "⠦" "⠧" "⠇" "⠏"])

(defn- interactive-tty? [] (some? (System/console)))

(def ^:private slow-start-note-ms
  "Elapsed wait after which the progress display names the starting daemon's boot log."
  15000)

(defn- progress-reporter
  "Build an `:on-event` callback for [[discovery/discover-or-start!]] that surfaces
   cold-start progress on stderr so a user is never left wondering whether vis
   hung. It is SILENT on the fast attach path (no event fires there), and clearly
   DISTINGUISHES 'this process is starting the gateway' from 'another vis is
   already starting it — we're waiting' so a herd of clients reads as one boot,
   not N frozen screens. On a TTY it renders a single spinner line that rewrites
   in place with the elapsed seconds; off a TTY it logs one line per milestone. A
   start still running after [[slow-start-note-ms]] names the daemon's boot log
   once. Never throws."
  []
  (let [tty
        (interactive-tty?)

        err
        ^java.io.PrintStream System/err

        state
        (atom {:label nil :frame 0 :active false :boot-log nil :noted false})

        clear
        (fn []
          (when tty (.print err "\r\u001b[K")))

        start
        (fn [label plain]
          (swap! state assoc :label label :active true)
          (if tty
            (.print err (str "\r\u001b[K⟳ " label "…"))
            (.println err (str "vis-agent: " plain)))
          (.flush err))

        finish
        (fn [line]
          (when (:active @state)
            (clear)
            (.println err line)
            (.flush err)
            (swap! state assoc :active false)))

        note-slow-start
        (fn [elapsed-ms]
          (let [{:keys [active noted] log :boot-log} @state]
            (when
              (and active log (not noted) (>= (long (or elapsed-ms 0)) (long slow-start-note-ms)))
              (swap! state assoc :noted true)
              (clear)
              (.println err (str "vis-agent: the gateway is still starting; boot log: " log))
              (.flush err))))]

    (fn [{:keys [phase mode elapsed-ms boot-log]}]
      (try (when (= :tick phase) (note-slow-start elapsed-ms))
           (case phase
             :spawning
             (do (swap! state assoc :boot-log boot-log) (start "starting vis" "starting vis…"))

             :awaiting
             (start "another vis is starting up — waiting" "another vis is starting up — waiting…")

             :recovering
             (start "vis missed a health check — waiting" "vis missed a health check — waiting…")

             :tick
             (when (and tty (:active @state))
               (let [{:keys [label frame]}
                     @state

                     f
                     (nth spinner-frames (mod frame (count spinner-frames)))

                     secs
                     (format "%.1f" (/ (double (or elapsed-ms 0)) 1000.0))]

                 (swap! state update :frame inc)
                 (.print err (str "\r\u001b[K" f " " label "… " secs "s"))
                 (.flush err)))

             :ready
             (finish (str "✓ vis ready" (when (= mode :awaited) " (started by another vis)")))

             :exited
             (finish "✗ vis stopped while starting")

             :timeout
             (finish "✗ vis did not become ready in time")

             nil)
           (catch Throwable _ nil)))))

(defn- discover-or-recover!
  "Attach or start the managed gateway without ever spawning onto an occupied port.

   A listener can appear a few milliseconds before its registry move becomes
   visible, so an occupied port gets one short registry wait. A registry-less
   authenticated loopback gateway is an orphan: retire it and start a fresh daemon
   from this process rather than inheriting its stale launch environment. Any other
   listener is left alone and reported to the user."
  [db target-host target-port]
  (if (retire-loopback-orphan! db target-host target-port)
    (discovery/discover-or-start! {:db db :port target-port :host target-host}
                                  :probe probe-entry?
                                  :on-event (progress-reporter)
                                  :timeout-ms (if (util/native-image?) 15000 60000)
                                  :max-wait-ms startup-max-wait-ms)
    (if (port-free? target-host target-port)
      (discovery/discover-or-start! {:db db :port target-port :host target-host}
                                    :probe probe-entry?
                                    :on-event (progress-reporter)
                                    :timeout-ms (if (util/native-image?) 15000 60000)
                                    :max-wait-ms startup-max-wait-ms)
      (if-let [entry (discovery/await-registry! db
                                                probe-entry?
                                                {:timeout-ms occupied-port-registry-wait-ms
                                                 :poll-ms 100})]
        {:mode :awaited :entry entry}
        (throw (ex-info (str "gateway port "
                             target-host
                             ":"
                             target-port
                             " is occupied, but no healthy gateway registry appeared. "
                             "A stale Vis gateway or another process owns the port; "
                             "stop that process and retry.")
                        {:type :gateway/orphaned-port
                         :host target-host
                         :port target-port
                         :db (str (discovery/db-target db))
                         :vis/user-error true}))))))

(defn- ensure-remote-gateway!
  "Attach to the REMOTE gateway `entry`: probe `/healthz` (debounced exactly like
   the local path) and check the wire contract. Nothing else happens — a gateway on
   another machine has no registry here, no pid to watch, and no lifecycle this
   process may drive."
  [entry]
  (let [now (System/nanoTime)]
    (when-not (< now (long @entry-fresh-until-ns))
      (when-not (probe-entry? entry)
        (throw (ex-info
                 (str "no gateway answered at " (base-url entry)
                      ". Check that it is running and reachable"
                      (if (:secret entry)
                        ", and that the token matches the one it was started with."
                        "; a token-gated gateway also needs --gateway-token."))
                 {:type :gateway/remote-unreachable :url (base-url entry) :vis/user-error true})))
      (reset! entry-fresh-until-ns (+ now (* (long entry-probe-ttl-ms) 1000000))))
    (reset! cached-entry entry)
    (assert-compatible! entry)))

(defn- shutdown-subscriptions!
  "Close the multiplexed stream and cancel its reader without reconnecting.
   Clear the registry before closing so EOF and reconnect guards observe the
   terminal state even when shutdown hooks and socket callbacks race."
  []
  (reset! client-finalizing? true)
  (let [[before _] (swap-vals! mux
                               (fn [state]
                                 (-> state
                                     (update :epoch inc)
                                     (assoc :subs {}
                                            :future nil
                                            :stream nil))))]
    (when-let [stream (:stream before)]
      (try (.close ^java.io.Closeable stream) (catch Throwable _ nil)))
    (when-let [future (:future before)]
      (future-cancel future)))
  nil)

(defn- release-client!
  []
  (when-let [cid @client-id]
    (try (when-let [entry @cached-entry]
           (send-json-with-entry! entry "DELETE" (str "/v1/clients/" (enc cid))))
         (catch Throwable _ nil)
         (finally (reset! client-id nil)))))

(defn- ensure-release-hook!
  []
  (when (compare-and-set! release-hook-installed? false true)
    (.addShutdownHook (Runtime/getRuntime)
                      (Thread. ^Runnable
                               (fn []
                                 ;; Shutdown hooks run concurrently. Flip the barrier FIRST so
                                 ;; no per-stream reconnect path can create a fresh future while
                                 ;; another hook is tearing the JVM down.
                                 (reset! client-finalizing? true)
                                 (shutdown-subscriptions!)
                                 (release-client!))
                               "vis-gateway-client-shutdown"))))

(defn- await-extension-startup!
  "Wait for gateway extension preparation and report only failures, including when the
   gateway is already ready. Healthy preparation prints nothing: a cached or freshly
   installed package is not news."
  [entry initial]
  (let [initializing? #(= "initializing" (get-in % ["extensions" "stage"]))]
    (when (or (contains? #{"initializing" "failed"} (get-in initial ["extensions" "stage"]))
              (pos? (long (get-in initial ["extensions" "failed"] 0))))
      (let [status (if (initializing? initial)
                     (util/poll (util/deadline-ms 600)
                                200
                                #(let [s (send-json-with-entry! entry "GET" "/v1/admin/status" nil)]
                                   (if (initializing? s) s (reduced s))))
                     initial)
            {:strs [stage loaded failed failures error]} (get status "extensions")]

        (binding [*out* *err*]
          (cond
            (= "initializing" stage)
            (throw (ex-info
                     "Extension preparation is still running; inspect gateway status and retry."
                     {:type :gateway/extension-preparation-timeout}))
            (and (= "ready" stage) (zero? (long (or failed 0)))) nil
            :else
            (do
              (println (if (= "ready" stage)
                         (str "[vis extensions] " loaded " loaded, " failed " failed")
                         "[vis extensions] preparation failed; run vis-agent doctor"))
              (when error
                (doseq [line (str/split-lines error)]
                  (println (str "  " line))))
              (doseq [{:strs [file extension error stale]} failures]
                (println (str
                           "[vis extensions] "
                           (or file extension "Unknown extension")
                           (when (and file extension) (str " (" extension ")"))
                           ": "
                           (if stale "reload failed; using last-known-good version" "not loaded")))
                (doseq [line (str/split-lines error)]
                  (println (str "  " line))))
              (println
                "[vis extensions] Vis remains available. Fix the reported problems, then run /reload to retry.")
              (flush))))))))

(defn- ensure-client!
  "Register this JVM as a daemon client exactly once. This is the refcount lease
   that keeps a detached gateway alive while a TUI/client process is alive; the
   shutdown hook releases it gracefully, and the daemon ignores the lease if this
   pid is killed. Gateway JSON is canonical STRING-keyed data, so the returned
   `client_id` must be read as a string key; accepting nil here causes one new
   registration before every request."
  [entry]
  (when-not @client-id
    (locking client-id
      (when-not @client-id
        (let [response
              (send-json-with-entry! entry
                                     "POST"
                                     "/v1/clients"
                                     (cond-> {:kind "clojure-client"}
                                       ;; A remote lease carries no pid: the daemon's
                                       ;; reaper judges pids on ITS machine.
                                       (not (:remote? entry))
                                       (assoc :pid (discovery/current-pid))))

              registered-id
              (get response "client_id")]

          (when-not (seq registered-id)
            (throw (ex-info "gateway client registration returned no client_id"
                            {:type :gateway/invalid-client-registration})))
          (reset! client-id registered-id)
          (ensure-release-hook!)
          (await-extension-startup! entry response)))))
  @client-id)

(defn- loopback-host?
  "True for a bind a phone (or any other machine) can never reach."
  [host]
  (contains? #{"127.0.0.1" "::1" "localhost"} (str host)))

(defn local-host?
  "True when `host` names this machine: loopback, every interface, or the address of
   one of its interfaces, so a gateway can be started there. A host that does not
   resolve, or resolves to another machine, is remote."
  [host]
  (try (let [address (InetAddress/getByName (str host))]
         (or (.isAnyLocalAddress address)
             (.isLoopbackAddress address)
             (some? (NetworkInterface/getByInetAddress address))))
       (catch Exception _ false)))

(defn status
  "Admin status of the gateway this process drives — the REMOTE target when one is
   configured, else the daemon registered for the current DB. Always the daemon's
   own wire map (STRING keys), including when nothing is running."
  []
  (if-let [remote (remote-gateway)]
    (send-json-with-entry! (ensure-remote-gateway! remote) "GET" "/v1/admin/status")
    (let [db (db-target)
          entry (discovery/read-registry db)]

      (if (discovery/registry-fresh? entry probe-entry?)
        (send-json-with-entry! entry
                               "GET"
                               "/v1/admin/status"
                               nil
                               {:headers (lifecycle-protocol-headers)})
        {"status" "stopped"
         "db" (when-not (discovery/memory-db? db) (str (discovery/db-target db)))}))))

(defn pairing-info
  "Connection details for the daemon registered for the current DB, so a caller
   can build a companion pairing QR on demand (not only at `--pair` boot time).
   Returns {:running? :host :port :token :loopback?}; `:running?` is false when no
   fresh daemon is registered, and `:loopback?` flags a 127.0.0.1/::1/localhost
   bind that a phone can never reach."
  []
  (if-let [{:keys [host port secret]} (remote-gateway)]
    ;; A remote target is reachable BY DEFINITION — it just answered a probe — so
    ;; its own connection details are what a pairing QR must carry.
    {:running? true :host host :port port :token secret :loopback? (loopback-host? host)}
    (let [db (db-target)
          {:keys [host port secret] :as entry} (discovery/read-registry db)]

      (if (discovery/registry-fresh? entry probe-entry?)
        {:running? true :host host :port port :token secret :loopback? (loopback-host? host)}
        {:running? false}))))

(defn- registered-daemon-handle
  "The OS handle for the pid a registry entry names, or nil when signalling it
   would be a guess. Two facts must agree: the pid is alive, and that process
   started BEFORE the registry entry naming it was written. A vis daemon writes
   its entry at boot, so a pid the OS recycled after that daemon died is YOUNGER
   than the file and is never signalled - the one way a stranger's process could
   otherwise inherit both the pid and the port. A platform that hides start times
   yields nothing to compare, and the liveness + port evidence stands alone."
  [db pid]
  (when (and pid (discovery/pid-alive? pid))
    (when-let [handle (.orElse (java.lang.ProcessHandle/of (long pid)) nil)]
      (let [registry-ms (.lastModified ^java.io.File (discovery/registry-file db))
            started (.orElse (.startInstant (.info ^java.lang.ProcessHandle handle)) nil)]

        (when (or (nil? started)
                  (not (pos? registry-ms))
                  (<= (.toEpochMilli ^java.time.Instant started) (+ (long registry-ms) 1000)))
          handle)))))

(def ^:private SIGNAL_EXIT_MS
  "How long a daemon has to end after SIGTERM before SIGKILL. The daemon halts itself
   when its shutdown takes more than 30 s."
  35000)

(defn- await-handle-exit!
  "Block up to `ms` until the process of `handle` ends. Returns true when it ended."
  [^java.lang.ProcessHandle handle ms]
  (try (.get (.onExit handle) (long ms) java.util.concurrent.TimeUnit/MILLISECONDS)
       true
       (catch java.util.concurrent.TimeoutException _ false)))

(defn- kill-registered-daemon!
  "Last resort for a daemon that stopped answering: signal the pid its own registry
   entry claims. A wedged daemon - event loop stuck, shutdown hook deadlocked, JVM
   thrashing - still holds the port, so nothing else can start there and
   `POST /v1/admin/stop` never returns; that is the state a human otherwise leaves
   with `lsof -nP -iTCP:<port>` and a manual kill.

   Ownership evidence is the registry entry vis itself wrote for THIS db plus the
   port still being held; [[registered-daemon-handle]] refuses everything else, so
   a stranger is never signalled. SIGTERM first, because the daemon's own shutdown
   hook is what releases sessions, sandboxes and child processes; SIGKILL only if
   the process is still alive after [[SIGNAL_EXIT_MS]]. The daemon closes its port
   at the start of its shutdown, so a free port does not show that the process ended.
   Returns {:signal :term|:kill|nil :stopped? bool}."
  [db {:keys [pid]}]
  (if-let [handle (registered-daemon-handle db pid)]
    (do (.destroy ^java.lang.ProcessHandle handle)
        (if (await-handle-exit! handle SIGNAL_EXIT_MS)
          {:signal :term :stopped? true}
          (do (.destroyForcibly ^java.lang.ProcessHandle handle)
              {:signal :kill :stopped? (await-handle-exit! handle 3000)})))
    {:signal nil :stopped? false}))

(defn- acknowledged-stop
  "A daemon's own answer to `POST /v1/admin/stop`, in this client's vocabulary.

   That answer arrives as wire JSON - STRING keys, with `status` a whole status MAP -
   while every other branch here answers keyword keys and a status STRING. Handed back
   unconverted it matched none of the branches its callers read, so `vis-agent gateway
   stop` printed the raw wire map at the human instead of saying the gateway is stopping."
  [body]
  (let [status
        (get body "status")

        counted
        (fn [k]
          (let [v (get status k)]
            (when (number? v) (max 0 (long v)))))]

    (cond-> {:stopping (boolean (get body "stopping"))}
      (get body "stopping")
      (assoc :status "stopping")

      (get status "pid")
      (assoc :pid (get status "pid"))

      (counted "clients")
      (assoc :clients (counted "clients"))

      (counted "running_turns")
      (assoc :running-turns (counted "running_turns")))))

(def ^:private DAEMON_EXIT_MS
  "How long a stop waits for the daemon process to end: its turn drain (8 s at most)
   and its resource reap."
  20000)

(defn- await-daemon-exit!
  "Block up to [[DAEMON_EXIT_MS]] until the daemon with `pid` ends. A daemon parks its
   running turns while it stops, and a new daemon can resume them only after that
   process ends (#514). Waits only for the registered daemon that confirmed `pid`,
   never for this process. Returns true when the process ended."
  [db entry pid]
  (if-let [handle (when (and pid
                             (= (long pid) (long (or (:pid entry) -1)))
                             (not= (long pid) (.pid (java.lang.ProcessHandle/current))))
                    (registered-daemon-handle db pid))]
    (await-handle-exit! handle DAEMON_EXIT_MS)
    false))

(defn stop-daemon!
  "Stop the daemon registered for this DB, escalating when it stops answering.
   `POST /v1/admin/stop` first; when that is met with silence from a daemon that
   still holds its port, signal the pid the registry names ([[kill-registered-daemon!]])
   rather than reporting a live orphan and handing the human an `lsof`. A port held
   by a process this registry cannot claim is still reported, never signalled."
  []
  (when (remote-gateway)
    (throw (ex-info (str "connected to a remote gateway (--gateway / VIS_GATEWAY_URL): "
                         "vis stops only the daemon it manages for this DB. Stop that "
                         "gateway on the machine that runs it.")
                    {:type :gateway/remote-target :vis/user-error true})))
  (let [db
        (db-target)

        entry
        (discovery/read-registry db)

        forget!
        (fn []
          (reset! cached-entry nil)
          (reset! client-id nil))

        escalate!
        (fn []
          (let [{:keys [signal stopped?]} (kill-registered-daemon! db entry)]
            (forget!)
            (if stopped?
              {:status "stopped" :stopping false :escalated signal :pid (:pid entry)}
              {:status "orphaned"
               :type :gateway/orphaned-daemon
               :host (:host entry)
               :port (:port entry)
               :pid (:pid entry)
               :recovery (str "It answered neither /v1/admin/stop nor a signal. Inspect it with "
                              "`lsof -nP -iTCP:" (:port entry)
                              " -sTCP:LISTEN`, stop that process, then retry "
                              "`vis-agent gateway stop`.")})))]

    (if (discovery/registry-fresh? entry probe-entry?)
      (let [res (try (send-json-with-entry! entry
                                            "POST"
                                            "/v1/admin/stop"
                                            nil
                                            {:headers (lifecycle-protocol-headers)})
                     (catch Throwable _ ::unreachable))]
        (if (= ::unreachable res)
          (escalate!)
          (let [ack (acknowledged-stop res)]
            (forget!)
            (if (and (:stopping ack) (await-daemon-exit! db entry (:pid ack)))
              (assoc ack :status "stopped" :stopping false)
              ack))))
      (if (and (:host entry) (:port entry) (not (port-free? (str (:host entry)) (:port entry))))
        (escalate!)
        {:status "stopped" :stopping false}))))

(defn- await-daemon-down!
  "Block (bounded) until the daemon for `db` is provably gone: its registry entry
   cleared by the shutdown hook AND host:port released. [[stop-daemon!]] only
   *asks* the daemon to stop (the stop handler sleeps ~25ms, then shutdown work
   runs async), so without this the immediate re-ensure would rediscover the
   still-fresh registry and attach to the DYING daemon — then bind-race its corpse
   on respawn. Returns true when down, false on timeout (the caller still
   proceeds: discover-or-start! deletes a stale registry and tolerates a race)."
  [db host port]
  (util/poll (util/deadline-ms 3)
             50
             #(if (and (not (discovery/registry-fresh? (discovery/read-registry db) probe-entry?))
                       (port-free? host port))
                (reduced true)
                false)))

(defn- wire-count
  "A count read off a peer's status map, or nil when this build cannot read it. An
   absent key is zero (a stopped daemon reports no counts and is refused on its
   `status` field instead), but a value of a shape this build does not know is
   NEVER rounded down to zero: zero is the only reading that would let a caller
   stop a daemon somebody is using, and the peer whose status matters most here is
   by definition a build this one did not ship with."
  [x]
  (cond (nil? x) 0
        (number? x) (max 0 (long x))
        (string? x) (try (max 0 (Long/parseLong (str/trim x))) (catch Exception _ nil))
        :else nil))

(defn daemon-idle?
  "THE one definition of \"this daemon may be bounced\", read off an admin status
   map (canonical STRING keys, e.g. from [[status]]).

   A managed daemon with no client and no running turn is free to release: it was
   auto-spawned for whoever needed it, it self-reaps anyway, and the next client
   spawns a fresh one from whatever is on disk. A busy one holds work - someone's
   TUI, someone's turn - that a stop would abort. A user-owned one
   (`vis-agent gateway start`, nohup, systemd) is never ours to stop, whatever it
   is doing.

   `opts` calibrates that one rule for a caller that is itself attached:
   `:tolerate-clients` is how many of the leases belong to the caller, and
   `:user-owned-ok?` admits the self-heal path that must replace a daemon whose
   classpath lacks a route no matter who started it.

   Returns {:idle? :reason :clients :running-turns :managed? :pid}, where `:reason`
   is one of :idle :not-running :user-owned :clients :running-turns. A status this
   build cannot read - no map at all, or a count in a shape it does not know
   ([[wire-count]]) - is :not-running: never evidence that stopping is free."
  ([status] (daemon-idle? status nil))
  ([status {:keys [tolerate-clients user-owned-ok?]}]
   (let [clients
         (wire-count (get status "clients"))

         turns
         (wire-count (get status "running_turns"))

         managed?
         (boolean (get status "managed"))

         ;; A count this build cannot read comes FIRST, then USE: a daemon somebody
         ;; is working on is off limits whoever started it and whatever its status
         ;; field says, so no caller can talk itself past a live client or a turn.
         reason
         (cond (or (nil? clients) (nil? turns)) :not-running
               (> (long clients) (long (or tolerate-clients 0))) :clients
               (pos? (long turns)) :running-turns
               (not= "running" (get status "status")) :not-running
               (and (not managed?) (not user-owned-ok?)) :user-owned
               :else :idle)]

     {:idle? (= :idle reason)
      :reason reason
      :clients clients
      :running-turns turns
      :managed? managed?
      :pid (get status "pid")})))

(defn stop-daemon-if-idle!
  "Release the daemon registered for this DB when releasing it is free, and leave
   it strictly alone otherwise. This is what runs after `vis-agent update`: every
   live daemon is then older than the runtime on disk, and stopping an unused
   managed one costs nothing because the next client spawns the new build. A
   --gateway target belongs to another machine and is never touched.

   Returns the [[daemon-idle?]] verdict plus `:stopped?` and, when it acted, the
   `:stop` result."
  []
  (if (remote-gateway)
    {:idle? false :reason :remote :stopped? false}
    (let [verdict (daemon-idle? (status))]
      (if (:idle? verdict)
        (let [res (stop-daemon!)]
          (assoc verdict
            :stopped? (not= "orphaned" (:status res))
            :stop res))
        (assoc verdict :stopped? false)))))

(defn stale-bounce-verdict
  "THE rule for replacing a daemon that is merely OLD - a pure decision over what
   the two halves advertise about themselves and an admin status map (canonical
   STRING keys).

   `vis-agent update` releases an idle daemon itself, but one a TUI held open
   survives the install and would keep serving the old image to every session after
   it. The next client to attach is the one that can fix that: it learns the other
   half's version AND build out of the `/healthz` handshake every attach already
   pays for. [[protocol/superseded?]] owns that comparison - the release version
   where the two carry an order, the build commit where they do not - which is what
   makes this work for a `dev` checkout and for two builds of one VIS_VERSION, in a
   native image exactly as in a source JVM.

   Use decides the rest, exactly as everywhere else: [[daemon-idle?]] over the status
   map, tolerating NO client, because this runs before this process takes its lease.
   Nobody's open session or running turn is ever aborted to pick up a build, and a
   status that could not be read is not evidence of an idle daemon.

   Returns {:bounce? :reason :from :to}: `:reason` is `:fresh` when there is nothing
   to pick up, otherwise the [[daemon-idle?]] reason."
  [{:keys [ours theirs our-build their-build status]}]
  (if-not (protocol/superseded?
            {:our-version ours :their-version theirs :our-build our-build :their-build their-build})
    {:bounce? false :reason :fresh :from theirs :to ours}
    (let [{:keys [reason]} (daemon-idle? status)]
      {:bounce? (= :idle reason) :reason reason :from theirs :to ours})))

(defn- report-version-bounce!
  "One stderr line before a restart nobody asked for, so the extra seconds read as a
   build pickup and not as a hang. The commit is shown only where the versions alone
   cannot tell the two apart (`dev` against `dev`), which is exactly the dev case.
   Never throws."
  [{:keys [from to from-build to-build]}]
  (let [ambiguous?
        (= from to)

        label
        (fn [version build]
          (str (or version "an older build") (when (and ambiguous? build) (str " (" build ")"))))]

    (try (.println ^java.io.PrintStream System/err
                   (str "vis-agent: gateway is running "
                        (label from from-build)
                        " - restarting it on "
                        (label to to-build)
                        "…"))
         (catch Throwable _ nil))))

(defn- bounce-stale-daemon!
  "Act on [[stale-bounce-verdict]] for the daemon `entry` this process just attached
   to: stop it, so the caller starts THIS build in its place.

   At most ONCE per process. A daemon that comes back old anyway - a client whose
   own classpath predates the update spawning it again, or two checkouts sharing one
   DB - then costs exactly one restart instead of a loop, which is what bounds the
   build-identity half of [[protocol/superseded?]] (an identity is symmetric where a
   version order is not). The comparison happens first and is free (the handshake is
   already in hand, the build id is computed once per process), so an up-to-date
   daemon never pays for the status round trip. Returns the verdict with `:bounced?`."
  [entry]
  (let [ours
        (protocol/release-version)

        our-build
        (protocol/build-id)

        {theirs :version their-build :build}
        @gateway-handshake*

        identity*
        {:our-version ours :their-version theirs :our-build our-build :their-build their-build}]

    (cond (not (protocol/superseded? identity*)) {:bounced? false :reason :fresh}
          (not (compare-and-set! stale-bounce-attempted? false true)) {:bounced? false
                                                                       :reason :checked}
          :else (let [status
                      (try (send-json-with-entry! entry
                                                  "GET"
                                                  "/v1/admin/status"
                                                  nil
                                                  {:headers (lifecycle-protocol-headers)})
                           (catch Throwable _ nil))

                      verdict
                      (stale-bounce-verdict {:ours ours
                                             :theirs theirs
                                             :our-build our-build
                                             :their-build their-build
                                             :status status})]

                  (if (:bounce? verdict)
                    (do (report-version-bounce!
                          {:from theirs :to ours :from-build their-build :to-build our-build})
                        (stop-daemon!)
                        (await-daemon-down! (db-target) (:host entry) (:port entry))
                        (assoc verdict :bounced? true))
                    (assoc verdict :bounced? false))))))

(defn- cached-entry-if-fresh
  "Return the compatible cached daemon entry while its freshness proof holds."
  []
  (let [cached
        @cached-entry

        now
        (System/nanoTime)

        fresh-until
        (long @entry-fresh-until-ns)

        fresh?
        (if (and (map? cached) (< now fresh-until) (discovery/pid-alive? (:pid cached)))
          true
          ;; Window elapsed (or no cached entry): pay for the real HTTP probe
          ;; once, then re-open the debounce window.
          (when (discovery/registry-fresh? cached probe-entry?)
            (reset! entry-fresh-until-ns (+ now (* (long entry-probe-ttl-ms) 1000000)))
            true))]

    (when fresh? (assert-compatible! cached))))

(defn- startup-failure
  "The user-facing error for a managed gateway start that produced no daemon: what
   happened, the end of the daemon's boot log and where the whole log is."
  [{:keys [mode pid boot-log] :as result}]
  (let [exited?
        (= :exited mode)

        tail
        (discovery/boot-log-tail boot-log 20)]

    (ex-info (str (if exited?
                    "The Vis gateway stopped while it was starting."
                    "The Vis gateway did not become ready in time.")
                  (when (and pid (not exited?) (discovery/pid-alive? pid))
                    (str " Its process " pid " is still running."))
                  (when (seq tail) (str "\n\nLast lines of its boot log:\n" (str/join "\n" tail)))
                  (when boot-log (str "\n\nBoot log: " boot-log))
                  (when exited?
                    "\n\nFix the problem the boot log reports, then run the command again."))
             (assoc result
               :type (if exited? :gateway/start-failed :gateway/start-timeout)
               :vis/user-error true))))

(defn ensure-gateway!
  "Return a fresh daemon registry entry for the current DB, auto-starting the
   detached gateway if needed. `:memory` is a programmer error for this client;
   headless one-shots stay in-process and should not call here.

   Optional `:port`/`:host` overrides the bind used WHEN THIS CALL SPAWNS a fresh
   daemon (e.g. `vis-agent channels web --port`); a fresh daemon already registered for
   the DB is a singleton and is attached to as-is, so the override is moot there.

   Freshness is DEBOUNCED: the full HTTP /healthz probe (via `probe-entry?`)
   runs at most once per `entry-probe-ttl-ms`. Within that window a cached entry
   whose pid is still alive is trusted directly, so the TUI's chatty poll loop
   stops paying for a doubled HTTP round-trip (and its JSON/reflection churn) on
   every gateway call.

   The slow discover/start path is single-flight per canonical DB inside this
   process. Callers re-check the cache after acquiring that lock, so concurrent
   startup callbacks share one spawn/wait instead of each waiting for readiness.

   A daemon running a DIFFERENT build than this one is also replaced here when
   replacing it is free ([[bounce-stale-daemon!]]) - that is how the first vis
   started after `vis-agent update`, or after a rebuild of a dev checkout, comes up
   on the new code with nobody stopping anything by hand. That decision comes BEFORE
   the compatibility assert: a daemon too old to speak this build's wire protocol is
   the one most worth replacing, so the mismatch screen is left for the daemon
   somebody is still using."
  ([] (ensure-gateway! nil))
  ([{:keys [port host] :as opts}]
   (if-let [remote (remote-gateway)]
     ;; A remote gateway is ATTACHED to, never managed: no registry, no spawn.
     (ensure-remote-gateway! remote)
     (let [db (db-target)]
       (when (discovery/memory-db? db)
         (throw (ex-info "gateway daemon is disabled for :memory DB" {:type :gateway/no-daemon})))
       (or (cached-entry-if-fresh)
           (call-with-ensure-lock db
                                  (fn []
                                    ;; Another caller may have completed discovery while this one waited.
                                    (or (cached-entry-if-fresh)
                                        (let [target-port (or port DEFAULT_PORT)
                                              target-host (or host DEFAULT_HOST)
                                              ;; First recover the exact failure mode where a live standard daemon
                                              ;; owns 7890 but its registry was removed. Never enter discovery's
                                              ;; spawn path while the requested port already has a listener.
                                              {:keys [entry] :as result}
                                              (discover-or-recover! db target-host target-port)]

                                          (if entry
                                            (do (reset! cached-entry entry)
                                                (reset! entry-fresh-until-ns
                                                  (+ (System/nanoTime)
                                                     (* (long entry-probe-ttl-ms) 1000000)))
                                                ;; Staleness BEFORE compatibility: a daemon too old to speak this
                                                ;; build's wire protocol is exactly the one worth replacing, and
                                                ;; the mismatch screen is for the daemon somebody is still using.
                                                (if (:bounced? (bounce-stale-daemon! entry))
                                                  ;; The old image released the port; start this build in its place.
                                                  (ensure-gateway! opts)
                                                  (assert-compatible! entry)))
                                            (throw (startup-failure result))))))))))))

(defn- send-json!
  ([method path] (send-json! method path nil))
  ([method path body]
   (let [entry (ensure-gateway!)]
     (ensure-client! entry)
     (send-json-with-entry! entry method path body))))

(defn request!
  "Canonical authenticated HTTP request for gateway development and diagnostics.

   Resolves or starts the registered daemon for the current DB, acquires this
   process's client lease, adds protocol/authentication headers without exposing
   the registry secret, and delegates to the production babashka.http-client
   transport.

   `method` may be a keyword or string. `opts` accepts `:body`, `:as`,
   `:timeout-ms`, additional `:headers`, and `:raw-body?`. A body is JSON-encoded
   by default; `:raw-body? true` sends a file, byte array or InputStream for binary
   routes. A raw InputStream is closed after use and copied to a temporary file
   so the upload can be sent again. When the store is starting, wait for
   readiness before one retry.
   Gateway-owned authentication and protocol headers cannot be overridden. Return
   the raw non-throwing response map."
  ([method path] (request! method path {}))
  ([method path opts]
   (when-not (and (string? path) (str/starts-with? path "/"))
     (throw (ex-info "gateway request path must start with /"
                     {:type :gateway/invalid-request-path :path path})))
   (let [entry
         (ensure-gateway!)

         verb
         (str/upper-case (if (keyword? method) (name method) (str method)))]

     (when-not (and (= "GET" verb) (contains? #{"/healthz" "/readyz" "/v1/admin/status"} path))
       (ensure-client! entry))
     (gw-send! entry verb path opts))))

(defn get-if-running!
  "Read from a running gateway without starting it or taking a client lease.
   Return nil when no local gateway answers. A configured remote target must answer."
  [path]
  (let [entry (if-let [remote (remote-gateway)]
                (ensure-remote-gateway! remote)
                (let [entry (discovery/read-registry (db-target))]
                  (when (discovery/registry-fresh? entry probe-entry?)
                    (assert-compatible! entry))))]
    (when entry
      (send-http! entry "GET" path {:timeout-ms health-probe-timeout-ms}))))

(defn export-atif!
  "Fetch the ATIF JSON of a saved session. Answers the raw HTTP response."
  [sid]
  (request! :get
            (str "/v1/sessions/" (enc sid) "/trajectory.json")
            {:as :string :timeout-ms 120000}))

(defn run-tui!
  "Run a terminal child while holding this runtime's local gateway lease.
   Discovery owns native/JVM re-exec, locking and existing-daemon reuse. Never
   kill a gateway here: its reaper alone decides when all clients and work ended.
   Connection credentials travel only in the child's environment, never argv."
  [argv]
  (when (empty? argv) (throw (ex-info "terminal executable is required" {:vis/user-error true})))
  (try
    (let [entry
          (ensure-gateway!)

          _
          (ensure-client! entry)

          pb
          (ProcessBuilder. ^java.util.List argv)

          env
          (.environment pb)

          url
          (base-url entry)]

      (.put env "VIS_GATEWAY_URL" url)
      (.put env "VIS_GATEWAY_TOKEN" (str (:secret entry)))
      (.put env "VIS_TUI_LOCAL_GATEWAY" (if (:remote? entry) "" url))
      (when-let [runtime (System/getProperty "vis.runtime")]
        (.put env "VIS_RUNTIME" runtime))
      (.directory pb (io/file (System/getProperty "user.dir")))
      (.inheritIO pb)
      (let [child
            (.start pb)

            hook
            (Thread. ^Runnable
                     (fn []
                       (.destroy child))
                     "vis-tui-child-shutdown")]

        (.addShutdownHook (Runtime/getRuntime) hook)
        (try (.waitFor child)
             (finally (.destroy child)
                      (try (.removeShutdownHook (Runtime/getRuntime) hook)
                           (catch IllegalStateException _ nil))))))
    (finally (release-client!))))

(def ^:private desktop-start-grace-ms
  "How long [[run-desktop!]] watches a new desktop app for an early exit. A failed
   `open` or a broken AppImage exits inside this window; a running app outlives it."
  1000)

(defn- warn-desktop!
  [& lines]
  (binding [*out* *err*]
    (doseq [line lines]
      (println line))
    (flush)))

(defn- lease-desktop!
  "Lease the gateway to the desktop app process `pid`. The daemon's reaper drops
   the lease when that process exits. A managed daemon whose last client just left
   can stop between discovery and this lease, so retry once on a new discovery."
  [entry pid]
  (let [lease! #(send-json-with-entry! % "POST" "/v1/clients" {:kind "desktop" :pid pid})]
    (try (lease! entry) (catch Throwable _ (reset! cached-entry nil) (lease! (ensure-gateway!))))))

(defn run-desktop!
  "Open the desktop app with `argv` and keep the local gateway up while it runs.
   Start or reuse the managed gateway first. A failure there only warns: the app
   can still use other paired machines. A remote gateway (`VIS_GATEWAY_URL`) is
   never started from here. The lease names the APP's pid, not this process, so
   the daemon's reaper drops it when the app exits, and this call can return while
   the app runs. Returns 0, or the app's exit code when it exits inside
   [[desktop-start-grace-ms]]. The app's output goes to a new log under `~/.vis/logs/`."
  [argv]
  (when (empty? argv) (throw (ex-info "desktop executable is required" {:vis/user-error true})))
  (let [entry
        (try (when-not (remote-gateway) (ensure-gateway!))
             (catch Throwable t
               (warn-desktop! (str "vis-agent: could not start the gateway: " (ex-message t)))
               nil))

        log
        (File/createTempFile (str "desktop-" (util/now-ms) "-")
                             ".log"
                             (io/file (paths/ensure-log-date-dir!)))

        pb
        (doto (ProcessBuilder. ^java.util.List argv)
          (.directory (io/file (System/getProperty "user.dir")))
          (.redirectErrorStream true)
          (.redirectOutput (ProcessBuilder$Redirect/appendTo log)))

        ^Process child
        (try (.start pb)
             (catch java.io.IOException e
               (throw (ex-info (str "could not start the desktop app: " (ex-message e))
                               {:vis/user-error true}
                               e))))]

    ;; The app reads no input. EOF keeps the background child off the terminal.
    (.close (.getOutputStream child))
    (when entry
      (try (lease-desktop! entry (.pid child))
           (catch Throwable t
             (warn-desktop! (str "vis-agent: the gateway did not accept the desktop lease: "
                                 (ex-message t))))))
    (if (.waitFor child (long desktop-start-grace-ms) TimeUnit/MILLISECONDS)
      (let [exit (.exitValue child)]
        (when-not (zero? exit)
          (apply warn-desktop!
            (str "vis-agent: the desktop app exited with code " exit "; log: " (.getPath log))
            (discovery/boot-log-tail (.getPath log) 20)))
        exit)
      0)))

(def ^:private channel-read-timeout-ms
  "Ceiling for a read a CHANNEL makes while a person waits at an open dialog.
   Short on purpose: an unreachable daemon must paint \"unavailable\" within
   seconds instead of parking a terminal thread on the transport's own default."
  5000)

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

(defn toggle-setting!
  "Atomically flip one boolean setting in the gateway and return its refreshed
   string-keyed settings row. The gateway owns both persistence and live runtime
   fan-out; clients must not mutate a process-local toggle registry instead."
  [id]
  (send-json! "POST" "/v1/settings" {:id id :action "toggle"}))

(defn cycle-setting!
  "Atomically advance one enum setting in the gateway and return its refreshed
   string-keyed settings row."
  [id]
  (send-json! "POST" "/v1/settings" {:id id :action "cycle"}))

(defn create-session!
  "POST a new session. The gateway may load the extensions of its project for the first
   time before it answers, so the request uses the cold-load timeout (#493)."
  [opts]
  (let [entry (ensure-gateway!)]
    (ensure-client! entry)
    (send-json-with-entry! entry "POST" "/v1/sessions" opts {:timeout-ms cold-load-timeout-ms})))

(defn session-slashes
  "GET the gateway-owned slash catalog for `sid` and `channel`. The first call may
   initialize Python extensions in the gateway, so it uses the cold-load timeout."
  ([sid] (session-slashes sid :web))
  ([sid channel]
   (let [entry
         (ensure-gateway!)

         path
         (str "/v1/sessions/" (enc sid) "/slashes?channel=" (enc (name channel)))]

     (ensure-client! entry)
     (vec (get (send-json-with-entry! entry "GET" path nil {:timeout-ms cold-load-timeout-ms})
               "commands")))))

(defn soul
  [sid]
  (try (send-json! "GET" (str "/v1/sessions/" (enc sid)))
       (catch clojure.lang.ExceptionInfo e
         (when-not (= 404 (:http-status (ex-data e))) (throw e)))))

(defn- session-window-path
  "The path of ONE window of the session list.

   `opts` names the cut: `:limit` rows, `:after` the cursor of the last row already held,
   `:root` one project's column, `:project-id` one project's tab set, `:id-prefix` the
   session a short id names, `:ids` exactly the rows those ids name. The gateway owns the
   ordering, so a caller that wants ten rows asks for ten instead of downloading the fleet
   to slice it locally - and a read that names no cut and no limit is answered with the
   head window, never the fleet."
  [{:keys [limit after root project-id id-prefix ids]}]
  (let [qs (->> [(when limit (str "limit=" (enc limit)))
                 (when (seq (str after)) (str "after=" (enc after)))
                 (when (seq (str root)) (str "root=" (enc root)))
                 (when (seq (str project-id)) (str "project_id=" (enc project-id)))
                 (when (seq (str id-prefix)) (str "id_prefix=" (enc id-prefix)))
                 (when (seq ids) (str "ids=" (enc (str/join "," (map str ids)))))]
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

(defn list-sessions-page
  "One window of the session list WITH the walk that continues it:
   `{:sessions rows :next-cursor str-or-nil :has-more bool :total n}`.

   `opts` names the cut (`session-window-path`). A surface that pages - the session picker
   - holds this window and asks for the next one with `:after` `:next-cursor`, so a list of
   a thousand sessions is read a screen at a time instead of downloaded whole."
  [opts]
  (let [body (send-json! "GET" (session-window-path opts))]
    {:sessions (vec (get body "sessions"))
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
   `:next-cursor` of the previous answer, `:archived` `:exclude`, `:include` or `:only`."
  ([query] (search-sessions query {}))
  ([query {:keys [limit after archived]}]
   (let [qs
         (->> [(str "q=" (enc (str/trim (str query)))) (when limit (str "limit=" (enc limit)))
               (when (seq (str after)) (str "after=" (enc after)))
               (when archived (str "archived=" (enc (name archived))))]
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

(defn projects-overview
  "GET /v1/projects/overview — every project with its counts plus the gateway's
   totals, in one answer (`state/projects-overview`). The whole map."
  []
  (send-json! "GET" "/v1/projects/overview"))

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

(defn get-project
  [pid]
  (try (send-json! "GET" (str "/v1/projects/" (enc pid)))
       (catch clojure.lang.ExceptionInfo e
         (when-not (= 404 (:http-status (ex-data e))) (throw e)))))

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

(defn reorder-project-sessions!
  "Persist a project's manual session order in one gateway call. Loose named
   sessions are adopted atomically; guests owned by another project are not moved."
  [pid session-ids]
  (send-json! "PATCH" (str "/v1/projects/" (enc pid) "/sessions") {:order (mapv str session-ids)}))

;; --- Session groups: the human's own groups inside ONE project (V8) ---

(defn list-session-groups
  "GET /v1/session-groups — the groups of one project, in the human's order.
   `opts`: :project (id) or :root (workspace path), :owner. Returns the :groups
   vector; `[]` when that project has no groups yet."
  [{:keys [project root owner]}]
  (let [qs (->> [(when project (str "project=" (enc project))) (when root (str "root=" (enc root)))
                 (when owner (str "owner=" (enc owner)))]
                (remove nil?)
                (str/join "&"))]
    (get (send-json! "GET"
                     (cond-> "/v1/session-groups"
                       (seq qs)
                       (str "?" qs)))
         "groups")))

(defn create-session-group!
  "POST /v1/session-groups {name, color?, project_id?|root?} — create a group.
   With `:root` the project is get-or-created first. Returns the group."
  [opts]
  (send-json! "POST" "/v1/session-groups" opts))

(defn update-session-group!
  "PATCH /v1/session-groups/:gid {name?, color?, position?} — rename, recolour or
   reorder a group."
  [gid opts]
  (send-json! "PATCH" (str "/v1/session-groups/" (enc gid)) opts))

(defn delete-session-group!
  "DELETE /v1/session-groups/:gid — drop a group. `mode` says what becomes of its
   members: `:detach` (the default) leaves them in the project, ungrouped;
   `:with-sessions` deletes them together with the group. The answer names both
   lists."
  ([gid] (delete-session-group! gid :detach))
  ([gid mode]
   (send-json!
     "DELETE"
     (str "/v1/session-groups/" (enc gid) (when (= :with-sessions mode) "?sessions=delete")))))

(defn assign-session-group!
  "PUT /v1/sessions/:sid/group — file a session under a group (nil leaves it
   ungrouped inside its project). Returns the soul."
  [sid gid]
  (send-json! "PUT" (str "/v1/sessions/" (enc sid) "/group") {:group_id (when gid (str gid))}))

(defn release-session-runtime!
  "Release a session's live RUNTIME on the daemon WITHOUT touching the process
   client lease: stop its background resources (background `bash` children, managed REPLs)
   and drop its loop/env, keeping the transcript resumable. Used when ONE view of
   a session closes (e.g. a single TUI tab) while the owning process stays
   connected — so the whole-process refcount lease is left intact and the daemon
   is never nudged toward self-reap while other tabs remain open. Best-effort and
   never daemon-spawning — nothing to release against when no fresh daemon is
   registered."
  [sid]
  (when sid
    (try (let [entry (or @cached-entry (discovery/read-registry (db-target)))]
           (when (discovery/registry-fresh? entry probe-entry?)
             (send-json-with-entry! entry "POST" (str "/v1/sessions/" (enc sid) "/release"))))
         (catch Throwable _ nil))))

(defn release-session!
  "Release a session VIEW when the owning channel exits: tell the daemon to
   stop the session's background resources (background `bash` children, REPLs) and drop
   its live runtime, then release the process-level client lease. This is NOT
   a per-session delete (the transcript stays resumable) and never sends daemon
   shutdown; the daemon stops itself only when refcount AND running-turn-count
   hit zero. Best-effort and never daemon-spawning — if no fresh daemon is
   registered there is nothing to release against."
  [sid]
  (release-session-runtime! sid)
  (release-client!))

(defn get-turn
  [sid tid]
  (try (send-json! "GET" (str "/v1/sessions/" (enc sid) "/turns/" (enc tid)))
       (catch clojure.lang.ExceptionInfo e
         (when-not (= 404 (:http-status (ex-data e))) (throw e)))))

(defn list-turns [sid] (get (send-json! "GET" (str "/v1/sessions/" (enc sid) "/turns")) "turns"))

(defn transcript
  "Every turn of `sid`, hydrated. UNBOUNDED — the whole session is listed AND
   hydrated, which on a long session is seconds of work and megabytes of JSON.
   Prefer `transcript-page` for anything interactive. A large user attachment
   comes without its `base64`: read it with the turn attachments route."
  [sid]
  (get (send-json! "GET" (str "/v1/sessions/" (enc sid) "/transcript")) "turns"))

(defn transcript-page
  "A WINDOW of `sid`'s transcript — the paging counterpart of `transcript`.

   `opts`: `:limit` window size (nil = the whole transcript), `:offset` 0-based
   start in the OLDEST-FIRST list (nil = the NEWEST `:limit` turns). The gateway
   also caps a window in BYTES, so the reply's `offset` can come back HIGHER
   than the one asked for — page from the RETURNED `offset`, never from your own
   arithmetic.

   Returns the canonical wire map `{\"turns\" [...] \"total\" n \"offset\" n
   \"has_more\" bool}` (oldest-first turns). A large user attachment comes
   without its `base64`: read it with the turn attachments route."
  [sid {:keys [limit offset]}]
  (let [qs (cond-> []
             (some? limit)
             (conj (str "limit=" (enc limit)))

             (some? offset)
             (conj (str "offset=" (enc offset))))]
    (send-json! "GET"
                (str "/v1/sessions/" (enc sid)
                     "/transcript" (when (seq qs) (str "?" (str/join "&" qs)))))))

(defn transcript-md
  "The gateway's Markdown export of `sid` (`transcript-export/md`): each turn as the
   Compact mode of the session screen shows it. Returns the string, or nil on a non-2xx."
  [sid]
  (let [entry
        (ensure-gateway!)

        _
        (ensure-client! entry)

        response
        (gw-send! entry "GET" (str "/v1/sessions/" (enc sid) "/transcript.md") {:as :string})]

    (when (< (long (:status response)) 400) (:body response))))

(defn turn-trace
  "Canonical wire iterations of ONE persisted turn (nil when the id is
   unknown to the daemon)."
  [sid tid]
  (get (send-json! "GET" (str "/v1/sessions/" (enc sid) "/turns/" (enc tid) "/trace"))
       "iterations"))

(defn context-snapshot [sid] (send-json! "GET" (str "/v1/sessions/" (enc sid) "/context")))

(defn- pref<-wire
  "Project the wire model pref `{\"provider\" \"model\"}` into the engine-shaped
   `{:provider :model}` map every channel's model UI consumes — the ONE exit
   where this wire value becomes engine data."
  [m]
  (when m {:provider (get m "provider") :model (get m "model")}))

(defn session-model
  [sid]
  (pref<-wire (get (send-json! "GET" (str "/v1/sessions/" (enc sid) "/model")) "model")))

(defonce ^:private session-model-cache (atom {}))

(def ^:private session-model-cache-ttl-ms 750)

(defn session-model-cached
  "Footer-frequency read of the session's model pref served from a per-sid
   cache that NEVER blocks the caller (issue #29, gateway leg: this used to
   be a live `session-model` HTTP round-trip per footer frame). A stale (or
   cold) entry kicks a background single-flight refresh and this returns the
   last-known value immediately (nil before the first success); a failed
   refresh keeps it. `set-session-model!` writes through, so a pick made in
   THIS client shows on the very next frame."
  [sid]
  (util/refreshed session-model-cache
                  session-model-cache-ttl-ms
                  (str sid)
                  #(session-model sid)
                  false))

;; Managed resources (backgrounds) — the daemon owns the registry (the agent's
;; tools register here while a turn runs IN THE DAEMON), so a client in another
;; process reads/controls them over HTTP. An in-process client uses the
;; local registry directly and never touches these.

(defn list-resources
  "Vector of the session's live resource DATA maps from the daemon's registry
   (string-keyed, same shape `resources/list-resources` returns in-process)."
  [sid]
  (vec (get (send-json! "GET" (str "/v1/sessions/" (enc sid) "/resources")) "resources")))

(defonce ^:private resources-cache (atom {}))

(def ^:private resources-cache-ttl-ms 750)

(defn list-resources-cached
  "Footer-frequency read: the session's resource list served from a per-sid cache
   that NEVER blocks the caller. A stale (or cold) entry kicks a background
   single-flight refresh and this returns the last-known value immediately (nil
   before the first success); a failed refresh keeps it. Only one fetch per sid
   is ever in flight, so render-cadence misses can't pile futures up. Keeping
   the daemon HTTP round-trip OFF the render thread is what stops a busy daemon
   from stalling every TUI frame."
  [sid]
  (util/refreshed resources-cache resources-cache-ttl-ms (str sid) #(list-resources sid) false))

(defn stop-resource!
  "Run the resource's stop-fn in the daemon and unregister it. Returns the
   daemon's stop result map (`{:result \"stopped\"|\"unknown\"|… :id …}`)."
  [sid rid]
  (send-json! "POST" (str "/v1/sessions/" (enc sid) "/resources/stop?rid=" (enc rid))))

(defn resource-logs
  "Captured output lines for a background via its daemon-side logs-fn, or nil."
  [sid rid]
  (get (send-json! "GET" (str "/v1/sessions/" (enc sid) "/resources/logs?rid=" (enc rid))) "lines"))

(defn iteration-attachment-bytes
  "Raw bytes (a byte-array) of ONE outbound artifact — iteration `iid`, its 0-based
   `idx` in the iteration's ordered attachment list — fetched from the daemon's
   attachment byte endpoint, or nil (404 / no bytes). The lazy-fetch companion to
   a live `iteration.completed` attachment descriptor: a client sees `{:index
   :media_type …}` on the frame, then pulls the bytes here. HISTORY resolves the
   same way (the trace iteration's `:id` + attachment index)."
  [sid iid idx]
  (let [entry
        (ensure-gateway!)

        _
        (ensure-client! entry)

        path
        (str "/v1/sessions/" (enc sid) "/iterations/" (enc iid) "/attachments/" idx)

        response
        (gw-send! entry "GET" path {:as :bytes})]

    (when (< (long (:status response)) 400) (:body response))))

(defn set-session-model!
  "PATCH the session's model pref in the daemon. Writes the returned pref
   straight through into the `session-model-cached` snapshot so the footer
   chip flips on the very next frame instead of waiting out the cache TTL."
  [sid provider model]
  (let [pref (pref<-wire (get (send-json! "PATCH"
                                          (str "/v1/sessions/" (enc sid) "/model")
                                          {:provider provider :model model})
                              "model"))]
    (swap! session-model-cache assoc
      (str sid)
      [(+ (util/now-ms) (long session-model-cache-ttl-ms)) pref])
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
  (send-json! "POST" (str "/v1/providers/" (enc (name provider-id)) "/auth/start")))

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
  (send-json! "POST" (str "/v1/providers/" (enc (name provider-id)) "/logout")))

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

(defn- settings-target-query
  [target]
  (when target
    (str "?scope="
         (enc (or (:scope target) "global"))
         (when-let [id (:target-id target)]
           (str "&target_id=" (enc id))))))

(defn mcp-servers
  "Sanitized MCP inventory (string-keyed rows: `name`, `transport`, `enabled`,
   `is_connected`, `is_managed`, `is_killed`, `tools`, `is_authorized`, …)."
  ([] (mcp-servers nil))
  ([target]
   (vec (get (send-json! "GET" (str "/v1/mcp/servers" (settings-target-query target))) "servers"))))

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
   (send-json! "POST" "/v1/mcp/servers" (merge {:name server :server spec} target))))

(defn mcp-test-server!
  "Connect a CANDIDATE spec without saving it and return `{name, is_connected,
   tools}`. The gateway opens and closes the connection, so a bad command or an
   unreachable endpoint is reported before it is ever persisted."
  [server spec]
  (send-json! "POST" "/v1/mcp/servers/actions/test" {:name server :server spec}))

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
               (merge {:enabled (boolean enabled)} target))))

(defn mcp-delete-server!
  ([server] (mcp-delete-server! server nil))
  ([server target]
   (send-json! "DELETE" (str "/v1/mcp/servers/" (enc server) (settings-target-query target)))))

(defn mcp-auth-start!
  "Begin headless OAuth for an HTTP MCP server. Returns the wire flow
   (`flow_id`, `kind`, `url`, `redirect_uri`, `expires_at_ms`, `status`)."
  [server]
  (send-json! "POST" (str "/v1/mcp/servers/" (enc server) "/auth/start")))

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
  [server]
  (send-json! "POST" (str "/v1/mcp/servers/" (enc server) "/auth/logout")))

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

(defn change-root!
  "Repoint `sid`'s PRIMARY filesystem root to `path` IN THE DAEMON, returning the
   refreshed `session-workspace-info` (whose `:id` is the newly pinned workspace)."
  [sid path]
  (decode-workspace
    (get (send-json! "PATCH" (str "/v1/sessions/" (enc sid) "/workspace/root") {:path path})
         "workspace")))

(defn submit-turn!
  [sid opts]
  (let [res (send-json! "POST" (str "/v1/sessions/" (enc sid) "/turns") opts)]
    (if (get res "turn_id") {:turn res} res)))

(defn update-queued-turn!
  [sid tid request]
  (send-json! "PATCH" (str "/v1/sessions/" (enc sid) "/turns/" (enc tid)) {:request request}))

(defn delete-queued-turn!
  [sid tid]
  (send-json! "DELETE" (str "/v1/sessions/" (enc sid) "/turns/" (enc tid))))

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

(defn- task-request! [method path]
  (let [{:keys [status body]} (request! method path)
        answer (parse-json-body body)]
    (when-not (<= 200 (long status) 299)
      (throw (ex-info (or (get-in answer ["error" "message"]) "Task request failed")
                      {:http-status status :path path})))
    answer))

(defn session-tasks [sid]
  (get (task-request! :get (str "/v1/sessions/" (enc sid) "/tasks")) "tasks"))

(defn session-task [sid id]
  (get (task-request! :get (str "/v1/sessions/" (enc sid) "/tasks/" (enc id))) "task"))

(defn cancel-task! [sid id]
  (get (task-request! :post (str "/v1/sessions/" (enc sid) "/tasks/" (enc id) "/cancel")) "requested"))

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
   of waiting for the next patch to tell it a view exists."
  [sid]
  (vec (get (send-json! "GET" (str "/v1/sessions/" (enc sid) "/views/live")) "views")))

(defn view-action!
  "Apply one operator action to the DAEMON-side View `view-id` of `sid`.

   `action` is the closed View map: `{:action :submit :values …}`,
   `{:action :cancel}`, `{:action :select :node-id … :item-ids …}`, or
   `{:action :interrupt :note …}`. Kind is resolved by the daemon from the View,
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

(defn- probe-route
  "Probe whether the daemon actually SERVES `path`, distinguishing three cases so
   the caller only ever force-restarts on a genuine missing-route 404:
     :served      — the daemon answered (any status other than 404).
     :absent      — a real 404: the daemon's classpath lacks the extension that
                    owns `path` (e.g. a gateway auto-started without the web
                    channel never mounts /ui).
     :unreachable — the probe request itself failed (connection reset, timeout).
                    NOT a 404, so NEVER treated as license to force-kill; the
                    caller retreats to leaving the daemon alone."
  [entry path]
  (try (let [response (gw-send! entry "GET" path {})]
         (if (= 404 (:status response)) :absent :served))
       (catch Throwable _ :unreachable)))

(defn ensure-gateway-serving!
  "Like [[ensure-gateway!]], but tries to GUARANTEE the returned daemon actually
   serves `path`. When [[ensure-gateway!]] attaches to an already-running daemon
   that 404s on `path` (started from a classpath missing the extension that owns
   it), respawn a fresh daemon from THIS process — whose classpath, by
   construction, carries the route. This is what lets `vis-agent channels web`
   self-heal instead of parking on a `/ui` that 404s.

   Optional `opts` (`{:port :host}`) overrides the bind used when THIS call has
   to spawn a fresh daemon (the `vis-agent channels web --port/--host` flags); it is
   moot when a fresh daemon is already registered for the DB.

   The respawn is NON-DESTRUCTIVE. A blind POST /v1/admin/stop is refcount-blind:
   it would abort every in-flight turn and kill every session's background
   resources. So we force-restart the stale daemon ONLY when it is idle — no OTHER
   clients and no running turn. Otherwise we leave it untouched and surface a clear
   error. A transport blip on the probe (not a real 404) never triggers a restart.
   Returns the entry."
  ([path] (ensure-gateway-serving! path nil))
  ([path opts]
   (let [entry (ensure-gateway! opts)]
     (if (:remote? entry)
       ;; A gateway on another machine is not ours to restart: name the missing
       ;; route instead of running the local self-heal against it.
       (if (= :absent (probe-route entry path))
         (throw (ex-info (str "the remote gateway at " (base-url entry) " does not serve " path)
                         {:type :gateway/route-missing :path path :vis/user-error true}))
         entry)
       (case (probe-route entry path)
         ;; Mounted — or a transient transport blip we must not misread as "missing".
         (:served :unreachable)
         entry

         :absent
         (let [{:keys [reason clients running-turns]}
               (daemon-idle? (status) {:tolerate-clients 1 :user-owned-ok? true})]
           ;; Refuse on USE, never on ownership: this heal replaces a daemon whose
           ;; classpath lacks the route whoever started it, but it must never abort
           ;; another client's session or an in-flight turn to do so.
           (when (contains? #{:clients :running-turns} reason)
             (throw (ex-info (str "gateway daemon does not serve " path
                                  " but is in use (" clients
                                  " client(s), " running-turns
                                  " running turn(s)); refusing" " to force-restart a shared daemon")
                             {:type :gateway/route-missing-busy
                              :path path
                              :clients clients
                              :running-turns running-turns})))
           (stop-daemon!)
           (await-daemon-down! (db-target) (:host entry) (:port entry))
           (let [entry (ensure-gateway! opts)]
             (when-not (= :served (probe-route entry path))
               (throw (ex-info
                        (str "gateway daemon is not serving " path " even after a fresh restart")
                        {:type :gateway/route-missing :path path})))
             entry)))))))

(def ^:private web-watch-interval-ms
  "How often `vis-agent web` checks that its gateway still answers. Each check also
   refreshes this client's lease, the only liveness a remote lease has."
  5000)

(defn- dial-host
  "The host a client on this machine dials for a daemon bound to `host`. A bind on
   every interface answers on loopback, and browsers refuse to open 0.0.0.0."
  [host]
  (if (contains? #{"" "0.0.0.0" "::" "[::]"} (str/trim (str host))) DEFAULT_HOST (str host)))

(defn- web-url
  "The address a browser on this machine opens the web app of gateway `entry` at."
  [entry]
  (if (:remote? entry)
    (str (base-url entry) "/")
    (str "http://" (util/url-host (dial-host (:host entry))) ":" (:port entry) "/")))

(defn- answers-at?
  "True when daemon `entry` answers at `host`:`port`: it listens on that port, bound
   to that address or to every interface. Loopback addresses count as one, so
   `localhost` finds a daemon bound to 127.0.0.1."
  [entry host port]
  (and (= (long port) (long (or (:port entry) -1)))
       (try (let [bound
                  (InetAddress/getByName (str (:host entry)))

                  wanted
                  (InetAddress/getByName (str host))]

              (or (.isAnyLocalAddress bound)
                  (= bound wanted)
                  (and (.isLoopbackAddress bound) (.isLoopbackAddress wanted))))
            (catch Exception _ false))))

(defn- local-gateway-secret
  "The secret that the gateway at local address `url` accepts, or nil when this
   computer holds none.

   A gateway that the registry of the current DB does not name can still belong to
   this Vis home: the gateway of another DB, or the DB's own gateway when its health
   probe failed. It accepts the registry secret of `entry` or the stable token file,
   and `/healthz` says which."
  [entry url]
  (let [file
        (discovery/default-token-file)

        stable
        (when (.exists file) (try (slurp file) (catch Throwable _ nil)))

        target
        (remote-entry url nil)]

    (->> [(:secret entry) stable]
         (keep #(not-empty (str/trim (str %))))
         distinct
         (some (fn [secret]
                 (try (let [response
                            (gw-send! (assoc target :secret secret)
                                      "GET"
                                      "/healthz"
                                      {:timeout-ms health-probe-timeout-ms})

                            body
                            (when (= 200 (:status response)) (parse-json-body (:body response)))]

                        (when (true? (get body "secret_match")) secret))
                      (catch Throwable _ nil)))))))

(defn- web-gateway!
  "The gateway `vis-agent web` opens the app on, serving `/`.

   Without `:host` and `:port` it is the daemon for the current DB, started when none
   runs. An address names the gateway to use: the DB's daemon when it already
   answers there, else that daemon started there. A daemon listening elsewhere moves
   only when it is managed and idle; a busy or user-owned one stays where it is and
   the call throws `:gateway/elsewhere`. Any other gateway answering at the address,
   and every gateway on another machine, is attached to like `--gateway`, with
   `VIS_GATEWAY_TOKEN` as its token. For a gateway on this machine, the token defaults
   to the one of [[local-gateway-secret]]."
  [{:keys [host port]}]
  (if-not (or host port)
    (ensure-gateway-serving! "/")
    (let [host
          (or host DEFAULT_HOST)

          port
          (long (or port DEFAULT_PORT))

          url
          (str (util/url-host host) ":" port)

          token
          (some-> (System/getenv REMOTE_TOKEN_ENV)
                  str/trim
                  not-empty)

          attach!
          (fn [token]
            (connect-remote! {:url url :token token})
            (ensure-gateway-serving! "/"))]

      (if-not (local-host? host)
        (attach! token)
        (let [db
              (db-target)

              registered
              (discovery/read-registry db)

              fresh?
              (discovery/registry-fresh? registered probe-entry?)

              here?
              (answers-at? registered host port)

              ;; The registry names a live process at this address. One late `/healthz`
              ;; answer does not make the DB's own gateway a foreign one: wait for it.
              late
              (when (and (not fresh?) here? (discovery/pid-alive? (:pid registered)))
                (discovery/await-registry! db
                                           probe-entry?
                                           {:timeout-ms occupied-port-registry-wait-ms
                                            :poll-ms 100}))

              entry
              (or late registered)

              running?
              (or fresh? (some? late))]

          (cond (and running? (answers-at? entry host port)) (ensure-gateway-serving! "/")
                (not (port-free? (dial-host host) port))
                (attach! (or token (local-gateway-secret (when here? registered) url)))
                (not running?) (ensure-gateway-serving! "/" {:host host :port port})
                :else (let [{:keys [idle? reason clients running-turns]} (daemon-idle? (status))]
                        (when-not idle?
                          (throw (ex-info (str "the gateway for this DB runs at "
                                               (web-url entry)
                                               " and stays there ("
                                               (name reason)
                                               ")")
                                          {:type :gateway/elsewhere
                                           :url (web-url entry)
                                           :host (:host entry)
                                           :port (:port entry)
                                           :reason reason
                                           :clients clients
                                           :running-turns running-turns})))
                        (stop-daemon!)
                        (await-daemon-down! db (:host entry) (:port entry))
                        (ensure-gateway-serving! "/" {:host host :port port}))))))))

(defn- web-launch
  "Ask gateway `entry` for a one-time launch code. With a code the result is
   `{:url address}`: the address that opens the web app and connects the browser to
   the gateway, with the code and the gateway id in the fragment. A browser never
   sends the fragment to a server. Without a code the result is `{:problem reason}`:
   `:unauthorized` when the gateway refused the secret of `entry`, `:unsupported` for
   an older gateway without the route, else `:failed`."
  [entry]
  (try (let [response
             (gw-send! entry "POST" "/v1/web/launches" {:timeout-ms 10000})

             status
             (:status response)

             body
             (when (= 200 status) (parse-json-body (:body response)))

             code
             (some-> (get body "code")
                     str
                     not-empty)

             id
             (some-> (get body "gateway_id")
                     str
                     not-empty)]

         (cond (and code id) {:url (str (web-url entry) "#launch=" (enc code) "&gw=" (enc id))}
               (contains? #{401 403} status) {:problem :unauthorized}
               (contains? #{404 405} status) {:problem :unsupported}
               :else {:problem :failed}))
       (catch Throwable _ {:problem :failed})))

(defn run-web!
  "Serve the Companion web app from a gateway while holding a client lease, as
   [[run-tui!]] does for the terminal client. `opts` may name the gateway address
   (`:host`, `:port`; see [[web-gateway!]]) and the milliseconds between health
   checks (`:interval-ms`). `on-ready` receives `{:url :app-url :launch?
   :launch-problem :host :port :remote?}` once the gateway serves the app. `:url` is
   the address to open: the one-time launch address of [[web-launch]], or `:app-url`
   when the gateway mints no code; `:launch-problem` then names the cause. `:host`
   and `:port` are the daemon's bind. Blocks while the
   gateway answers and returns exit code 1 after three failed checks in a row;
   Ctrl-C ends the process, and the shutdown hook releases the lease."
  ([on-ready] (run-web! on-ready nil))
  ([on-ready {:keys [interval-ms] :or {interval-ms web-watch-interval-ms} :as opts}]
   (try (let [entry (web-gateway! opts)]
          (ensure-client! entry)
          (let [app-url (web-url entry)
                {launch-url :url :keys [problem]} (web-launch entry)]

            (on-ready {:url (or launch-url app-url)
                       :app-url app-url
                       :launch? (boolean launch-url)
                       :launch-problem problem
                       :host (:host entry)
                       :port (:port entry)
                       :remote? (boolean (:remote? entry))}))
          (loop [misses 0]
            (if (>= misses 3)
              1
              (do (Thread/sleep (long interval-ms))
                  (recur (if (try (= 200
                                     (:status (gw-send! entry
                                                        "GET"
                                                        "/healthz"
                                                        {:timeout-ms health-probe-timeout-ms})))
                                  (catch Throwable _ false))
                           0
                           (inc misses)))))))
        (finally (release-client!)))))

(defn- provider-gateway!
  "The gateway for a provider or router request.

   The gateway core owns these routes, and [[ensure-gateway!]] already replaces a
   daemon of another build. A probe GET before each request asked providers live twice."
  []
  (ensure-gateway!))

(defn provider-status
  [provider-id]
  (let [path
        (str "/v1/providers/" (enc (name provider-id)) "/status")

        entry
        (provider-gateway!)]

    (ensure-client! entry)
    ;; Canonical wire shape: the status map keeps its snake_case STRING keys
    ;; (`is_authenticated`, `source`, …) exactly as it crossed the wire — NO
    ;; keyword restoration. Consumers read `(get status "is_authenticated")`.
    (get (send-json-with-entry! entry "GET" path) "status")))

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
  (let [entry (ensure-gateway!)]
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
               :dynamic (cond-> {:limits (mapv provider-limit-row<-wire (or limits []))}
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
        (provider-gateway!)]

    (ensure-client! entry)
    (provider-limits<-wire (get (send-json-with-entry! entry "GET" path) "report"))))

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
        (provider-gateway!)

        resp
        (do (ensure-client! entry) (send-json-with-entry! entry "GET" path))]

    {:models (vec (get resp "models")) :hidden-count (long (or (get resp "hidden_count") 0))}))

(defn router
  "GET /v1/router — the unified router dialog payload assembled by the gateway:
   `{\"providers\" [{\"id\" … \"label\" … \"base_url\" … \"models\" [...]
   \"status\" {\"is_authenticated\" …} \"limits\" {…}} …]}`. Returned VERBATIM with
   snake_case STRING keys — NO keyword restoration. Consumers read the string
   keys directly (`(get status \"is_authenticated\")`)."
  []
  (let [path
        "/v1/router"

        entry
        (provider-gateway!)]

    (ensure-client! entry)
    (get (send-json-with-entry! entry "GET" path) "providers")))

(defn router-diagnostics
  "The WHOLE provider dialog in ONE gateway call.

   `GET /v1/router` already carries every provider's `status` and `limits`, so a
   client that wants both for N providers reads it once instead of firing 2×N
   per-provider probes. Keyed by provider-id keyword:
   `{:openai {:status {\"is_authenticated\" …} :limits {…}}}` — `:status` stays
   VERBATIM snake_case strings (same shape `provider-status` returns) and
   `:limits` is restored to the engine shape `provider-limits` returns, so both
   values drop straight into the callers those two functions already have."
  []
  (into {}
        (keep (fn [entry]
                (when-let [id (get entry "id")]
                  [(keyword id)
                   {:status (or (get entry "status") {})
                    :limits (provider-limits<-wire (get entry "limits"))}])))
        (router)))

(defn- patch-router!
  "PATCH /v1/router with `body`, returning the raw snake_case answer (both tags)."
  [body]
  (let [path
        "/v1/router"

        entry
        (provider-gateway!)]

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

(defn current-seq [sid] (get (send-json! "GET" (str "/v1/sessions/" (enc sid) "/seq")) "seq"))

(defn events-since
  [sid cursor]
  (get (send-json! "GET"
                   (str "/v1/sessions/" (enc sid) "/events-since?cursor=" (long (or cursor 0))))
       "events"))

(defn- terminal-event->result
  "Resolve a terminal event against the turn row fetched over HTTP; the shared
   contract owns the result shape."
  [event fallback-turn-id]
  (gateway-contract/terminal-turn-result event fallback-turn-id get-turn))

(defn- sse-response!
  "Open the gateway SSE stream for `sid` resuming at `cursor`. Returns the
   babashka.http-client response map whose `:body` is a live `InputStream`.

   ONE session is just the smallest set the multiplexed route serves. The daemon
   has a SINGLE session-event endpoint (`/v1/events?sids=…`) and it emits the
   same `subscription.ready` + replay-then-live frames for every session it
   carries, so a blocking turn and the live mirror ask for `sids=<sid>:<cursor>`
   instead of a per-session route of their own."
  [sid cursor]
  (let [entry (ensure-gateway!)]
    (gw-send! entry
              "GET"
              (str "/v1/events?sids=" (enc sid) ":" (long (or cursor 0)))
              {:as :stream})))

(def ^:private sse-idle-timeout-ms
  "Close the client SSE stream when NOTHING — not even the daemon's ~15s
   heartbeat frame (gateway.server.transport.sse/HEARTBEAT_MS) — has arrived for this long.
   A wedged / half-dead daemon (GC pause, deadlock, dead heartbeat over a
   half-open TCP) otherwise leaves `.readLine` parked FOREVER (OS TCP keepalive
   is ~2h), silently freezing the turn. Closing the body `InputStream` kicks
   the parked read with an IOException, which `read-events-until!` / `mux-run!`
   already treat as a drop and RECONNECT from the last cursor: a recovered
   daemon resumes losslessly, a truly dead one fails fast and surfaces a real
   disconnect once the reconnect budget is spent. 4× the heartbeat so a couple
   of missed heartbeats don't trip it."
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

(def ^:private sse-reconnect-max-attempts
  "How many times a blocking turn stream reconnects after the daemon drops the
   connection mid-turn before giving up and surfacing a disconnect error."
  5)

(def ^:private sse-reconnect-backoff-ms 250)

(defn- sse-data-line
  "The payload of ONE `data:` line, or nil when the line is not a data field.

   Per the SSE spec the single space after the colon is OPTIONAL, so both
   `data: {…}` and `data:{…}` are legal frames and BOTH parsers here (blocking
   turn stream and multiplexed mirror) must accept them identically — a client
   that understood only one spelling would silently drop events depending on
   which producer wrote the frame. Comments (`: ping`, the proxy pad) and any
   other field (`id:`, `event:`) yield nil and are skipped."
  [^String line]
  (when (str/starts-with? line "data:")
    (let [rest' (subs line 5)]
      (if (str/starts-with? rest' " ") (subs rest' 1) rest'))))

(defn- read-sse-frames!
  "Drive the raw `data:`-line/blank-line frame parser over `in` — the ONE place
   this client parses an SSE stream. Every parsed event is handed to `handle`; a
   truthy answer stops the read and IS the return value (a terminal signal).
   `stop?` is consulted before every line and its truthy answer stops the read
   the same way, so a reader whose subscription set changed under it bails
   without waiting for a frame. An idle watchdog (see [[sse-idle-timeout-ms]])
   closes the stream when NOTHING — not even a heartbeat — arrives for too long,
   so a wedged daemon surfaces as a normal drop instead of an infinite park.
   Each parsed event first passes `activity-contract/decode-stream-event` with
   state for this stream only, so a compact Activity receipt reaches `handle` whole.
   Returns `[:closed]` on EOF (or an idle/close-driven read failure)."
  [^InputStream in handle stop?]
  (with-open [rdr (BufferedReader. (InputStreamReader. in StandardCharsets/UTF_8))]
    (let [last-line-ns* (atom (System/nanoTime))
          alive?* (atom true)
          forms (volatile! {})
          decode (fn [event]
                   (let [[next-forms event] (activity-contract/decode-stream-event
                                              @forms
                                              event
                                              gateway-contract/turn-terminal-event-types)]
                     (vreset! forms (if (= "event.elided" (get event "type")) {} next-forms))
                     event))
          watchdog (start-sse-idle-watchdog! in last-line-ns* alive?*)]

      (try (loop [data-lines []]
             (or (when stop? (stop?))
                 (if-let [line (.readLine rdr)]
                   (do (reset! last-line-ns* (System/nanoTime))
                       (if (str/blank? line)
                         (let [data (str/join "\n" data-lines)
                               event (when (seq data)
                                       (some-> (wire/parse-json data)
                                               decode))]

                           (if-not event (recur []) (or (handle event) (recur []))))
                         (if-let [d (sse-data-line line)]
                           (recur (conj data-lines d))
                           (recur data-lines))))
                   [:closed])))
           (finally (reset! alive?* false)
                    (some-> ^Thread watchdog
                            .interrupt))))))

(def ^:private ^:const speech-model-poll-ms 400)

(defn- response-text
  [body]
  (cond (string? body) body
        (bytes? body) (String. ^bytes body StandardCharsets/UTF_8)
        :else (str body)))

(defn- parsed-response!
  [response]
  (let [body
        (wire/parse-json (response-text (:body response)))

        status
        (long (:status response))]

    (when-not (< status 400)
      (throw (ex-info (or (get-in body ["error" "message"]) (str "gateway HTTP " status))
                      (cond-> {:http-status status :body body}
                        (< status 500)
                        (assoc :vis/user-error true)))))
    body))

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

(defn- speech-path
  "A nil session selects the machine's local speech service, without creating a conversation."
  [sid direction]
  (str "/v1/"
       (when sid (str "sessions/" (enc sid) "/"))
       (if (= :transcribe direction) "voice" "speech")))

(defn- speech-job-path
  [sid direction job-id suffix]
  (str (speech-path sid direction) "/jobs/" (enc job-id) suffix))

(defn- await-speech-job!
  [sid direction job-id on-progress]
  (let [response (request! :get
                           (speech-job-path sid direction job-id "/events")
                           {:as :stream :timeout-ms 600000})]
    (when-not (= 200 (:status response)) (parsed-response! response))
    (with-open [^InputStream in (:body response)]
      (let [job (read-sse-frames! in
                                  (fn [event]
                                    (let [event (if (true? (get event "is_elided"))
                                                  (send-json! "GET" (speech-job-path sid direction job-id ""))
                                                  event)]
                                      (when on-progress (on-progress event))
                                      (when (true? (get event "is_done")) event)))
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
   its model live solely in the gateway process. A nil `sid` needs no conversation."
  [sid audio-path {:keys [engine-id on-progress]}]
  (prepare-speech-model! :transcribe {:engine-id engine-id :on-progress on-progress})
  (let [query
        (speech-query engine-id nil)

        path
        (str (speech-path sid :transcribe) query)

        job
        (parsed-response! (request! :post
                                   path
                                   {:body (io/file (str audio-path))
                                    :raw-body? true
                                    :headers {"Content-Type" "audio/wav"}
                                    :timeout-ms 120000}))

        job-id
        (get job "id")]
    (try (get (await-speech-job! sid :transcribe job-id on-progress) "text")
         (finally (request! :delete (speech-job-path sid :transcribe job-id ""))))))

(defn- write-temp-audio!
  ^File [body]
  (let [file (File/createTempFile "vis-gateway-speech" ".wav" (paths/temp-dir))]
    (with-open [out (io/output-stream file)]
      (.write out ^bytes body))
    file))

(defn synthesize-speech!
  "Ask the gateway-owned speech engine to synthesize `text` and return a temporary
   WAV file owned by the caller. Progress is streamed for asynchronous jobs. A nil `sid` needs no conversation."
  [sid text {:keys [engine-id voice-id on-progress]}]
  (prepare-speech-model! :synthesize
                         {:engine-id engine-id :voice-id voice-id :on-progress on-progress})
  (let [query
        (speech-query engine-id nil)

        path
        (str (speech-path sid :synthesize) query)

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

(defn- open-sse-events!
  "Open ONE SSE connection for `sid` from `cursor` and read it with
   [[read-sse-frames!]]. For each parsed event: call `(handle event)` then advance
   `cursor*`. When `handle` returns a truthy value, stop and return it (a terminal
   signal); otherwise keep reading. Returns `[:closed]`
   on EOF; throws `ex-info` with `:http-status` on a non-200 response."
  [sid cursor cursor* handle]
  (let [response (sse-response! sid cursor)]
    (when-not (= 200 (:status response))
      (throw (ex-info (str "gateway SSE HTTP " (:status response))
                      {:http-status (:status response)})))
    (with-open [^InputStream in (:body response)]
      (read-sse-frames! in
                        (fn [event]
                          (let [outcome (handle event)]
                            (when-let [s (get event "seq")]
                              (swap! cursor* max (long s)))
                            outcome))
                        nil))))

(defn- mux-sids-param
  "Comma list of `sid:cursor` for the current session set (UUIDs are URL-safe,
   so no encoding needed). Cursors are read live, so a reconnect resumes each
   session from the highest seq already delivered — no replay churn, no gaps."
  [subs]
  (->> subs
       (map (fn [[sid {:keys [cursor-atom]}]]
              (str sid ":" (long @cursor-atom))))
       (str/join ",")))

(defn- mux-advance-cursor!
  "Move one session's replay cursor after a frame was delivered.

   An ordinary event advances it to the highest `\"seq\"` seen, so a reconnect
   resumes exactly where this client stopped. `subscription.ready` is different:
   it echoes the cursor the daemon ACTUALLY resumed from (server.clj's
   `resolve-sse-cursor` / `sse-ready!`), and it OVERRIDES the running max rather
   than joining it.

   Without that override a RESTARTED daemon is unrecoverable for this client.
   The gateway's counter is per-process, so a restart renumbers BELOW what we
   already saw; every reconnect then asks for a cursor above that session's
   high-water, the server clamps it to the running turn (or to live-only), and
   the session replays nothing but a tail — for good, since a monotonic max
   never comes back down. The symptom is a connected, heartbeating stream that
   silently never delivers the `turn.completed` the TUI is waiting for. The echo
   is the documented heal; the companion client already honours it (gateway.ts)."
  [cursor-atom event]
  (if (or (= "subscription.ready" (get event "type"))
          (and (= "event.elided" (get event "type"))
               (= "subscription.ready" (get event "event_type"))))
    (let [cursor (get event "cursor")]
      (when (number? cursor) (reset! cursor-atom (long cursor))))
    (when-let [s (get event "seq")]
      (swap! cursor-atom max (long s))))
  nil)

(defn- mux-broadcast!
  "Deliver a synthetic connection event to EVERY live sink (shared stream =
   shared connection state), so each tab still paints a live/lost indicator."
  [type]
  (doseq [[_ {:keys [sinks]}]
          (:subs @mux)

          [_ sink]
          sinks]

    (try (sink {:type type}) (catch Throwable _ nil))))

(defn- open-mux-events!
  "Open ONE multiplexed SSE connection for the current session set and read it
   with [[read-sse-frames!]]. Each parsed event is demuxed by `:session_id`:
   call its sinks, then advance that session's cursor. A sink failure stops the
   attempt so the next connection can replay the frame. Bails with
   `[:epoch-changed]` the moment the session set is edited (so the caller
   reconnects with the new set) and `[:closed]` on EOF/drop. Throws with
   `:http-status` on a non-200."
  [my-epoch]
  (let [entry
        (ensure-gateway!)

        _
        (ensure-client! entry)

        response
        (gw-send! entry "GET" (str "/v1/events?sids=" (mux-sids-param (:subs @mux))) {:as :stream})]

    (when-not (= 200 (:status response))
      (throw (ex-info (str "gateway mux SSE HTTP " (:status response))
                      {:http-status (:status response)})))
    (with-open [^InputStream in (:body response)]
      (swap! mux assoc :stream in)
      (mux-broadcast! "gateway.connected")
      (read-sse-frames! in
                        (fn [event]
                          (let [esid (str (get event "session_id"))
                                {:keys [sinks cursor-atom]} (get (:subs @mux) esid)]

                            (when (seq sinks)
                              (doseq [[_ sink] sinks]
                                (sink event))
                              (mux-advance-cursor! cursor-atom event)))
                          nil)
                        (fn []
                          (when (not= my-epoch (:epoch @mux)) [:epoch-changed]))))))

(defn- mux-run!
  "Background reconnect loop owning epoch `my-epoch`. Reconnects (resuming from
   each session's advanced cursor) whenever the daemon drops the stream, and
   stops for good once a newer epoch takes over, the session set empties, or the
   set was edited (a fresh run already owns the new set)."
  [my-epoch]
  (future
    (when-not @client-finalizing?
      (loop [attempt 0]
        (let [dropped? (try (not= [:epoch-changed] (open-mux-events! my-epoch))
                            (catch Throwable _ true))]
          (when
            (and dropped? (not @client-finalizing?) (= my-epoch (:epoch @mux)) (seq (:subs @mux)))
            (mux-broadcast! "gateway.disconnected")
            (let [delay-ms (long (min 5000
                                      (* (long sse-reconnect-backoff-ms) (inc (long attempt)))))
                  interrupted?
                  (try (Thread/sleep delay-ms) false (catch InterruptedException _ true))]

              (when (and (not interrupted?) (not @client-finalizing?)) (recur (inc attempt))))))))))

(defn- restart-mux!
  "Bump the epoch, close the live stream (unblocking the parked reader), cancel
   the old run, and — if any session remains — start a fresh run for the new
   set. Called after every subscribe/unsubscribe."
  []
  (let [{:keys [epoch stream future]} (swap! mux update :epoch inc)]
    (when stream (try (.close ^java.io.Closeable stream) (catch Throwable _ nil)))
    (when future (future-cancel future))
    (if (and (not @client-finalizing?) (seq (:subs @mux)))
      (swap! mux assoc :future (mux-run! epoch) :stream nil)
      (swap! mux assoc :future nil :stream nil))))

(defn mux-unsubscribe!
  "Drop one local listener from the multiplexed stream and reconnect only when
   the last listener for that sid is gone (or tear the connection down when it
   was the last watched session)."
  ([sid] (mux-unsubscribe! sid nil))
  ([sid sub-id]
   (let [sid
         (str sid)

         changed-session-set?
         (volatile! false)]

     (swap! mux (fn [m]
                  (let [path
                        [:subs sid]

                        entry
                        (get-in m path)

                        entry'
                        (if sub-id (update entry :sinks dissoc sub-id) nil)]

                    (if (seq (:sinks entry'))
                      (assoc-in m path entry')
                      (do (when entry (vreset! changed-session-set? true))
                          (update m :subs dissoc sid))))))
     (when @changed-session-set? (restart-mux!))
     nil)))

(defn mux-subscribe!
  "Add `sid`'s `sink` to the ONE process-wide multiplexed event stream, starting
   at `cursor` (its `current-seq` for a live-only stream). The connection is
   (re)opened only when the session set changes; multiple local listeners for
   the SAME session share one cursor and one remote subscription. Returns a
   zero-arg cleanup fn. Every sink sees gateway.connected / gateway.disconnected
   on connection changes."
  [sid sink cursor]
  (if @client-finalizing?
    (fn [])
    (do (ensure-release-hook!)
        (let [sid
              (str sid)

              sub-id
              (str (java.util.UUID/randomUUID))

              changed-session-set?
              (volatile! false)]

          (swap! mux (fn [m]
                       (let [existing (get-in m [:subs sid])]
                         (when-not existing (vreset! changed-session-set? true))
                         (assoc-in m
                           [:subs sid]
                           (-> (or existing {:cursor-atom (atom (long (or cursor 0))) :sinks {}})
                               (update :sinks assoc sub-id sink))))))
          (if @changed-session-set?
            (restart-mux!)
            (try (sink {:type "gateway.connected"}) (catch Throwable _ nil)))
          (fn []
            (mux-unsubscribe! sid sub-id))))))

(defn fleet-subscribe!
  "Watch the FLEET stream — `GET /v1/events?scope=fleet` — and hand every frame
   to `sink`. One frame per session whose list-visible state changed
   (`session.status`: `is_live` / `is_awaiting_input` / `current_turn_id`) or
   that was renamed (`session.title_updated`). Returns a zero-arg stop fn.

   This is what a session LIST subscribes to instead of asking about sessions one
   by one: the fleet answers WHICH sessions changed, so a picker holding a
   windowed read never polls a row again. There is no replay and no cursor — the
   feed is a delta layered on a cold `/v1/sessions` window, so a reconnect costs
   nothing to arrange and a missed frame heals on the next read. `sink` runs on
   the reader thread and must not block it; drops reconnect with the multiplexed
   mirror's backoff until the returned fn is called."
  [sink]
  (if @client-finalizing?
    (fn [])
    (let [_
          (ensure-release-hook!)

          running?
          (atom true)

          stream*
          (atom nil)

          fut
          (future
            (loop [attempt 0]
              (when (and @running? (not @client-finalizing?))
                (let [dropped?
                      (try (let [entry (ensure-gateway!)
                                 _ (ensure-client! entry)
                                 response
                                 (gw-send! entry "GET" "/v1/events?scope=fleet" {:as :stream})]

                             (when-not (= 200 (:status response))
                               (throw (ex-info (str "gateway fleet SSE HTTP " (:status response))
                                               {:http-status (:status response)})))
                             (with-open [^InputStream in (:body response)]
                               (reset! stream* in)
                               (read-sse-frames! in
                                                 (fn [event]
                                                   (try (sink event) (catch Throwable _ nil))
                                                   nil)
                                                 (fn []
                                                   (when-not @running? [:stopped]))))
                             true)
                           (catch Throwable _ true))]
                  (when (and dropped? @running? (not @client-finalizing?))
                    (let [delay-ms
                          (long (min 5000 (* (long sse-reconnect-backoff-ms) (inc (long attempt)))))
                          interrupted?
                          (try (Thread/sleep delay-ms) false (catch InterruptedException _ true))]

                      (when-not interrupted? (recur (inc attempt)))))))))]

      (fn []
        (reset! running? false)
        (when-let [in @stream*]
          (try (.close ^java.io.Closeable in) (catch Throwable _ nil)))
        (future-cancel fut)
        nil))))

(defn sse-event-action
  "Pure classifier for one parsed SSE event while blocking on `wanted-turn-id`.
   Returns `[action event']`:
     :terminal — the wanted turn reached a terminal event (return `event'`)
     :forward  — hand to on-event (own-turn progress OR a sibling turn's
                  queue-mirror event — see `gateway-contract/queue-mirror-event-types`),
                 then keep reading
     :skip     — another turn's non-queue event, drop it.
   A `turn.queued.deleted` for the WANTED turn is terminal too: the queued
   record left the queue before it ran, so the wait ends with `deleted`, not
   with an execution result.
   A `turn.queued.sent` for the WANTED turn is terminal in the same way: the
   running turn took the message at its next step (send now), so the waiter
   ends with a `sent` receipt that names `into_turn_id` and `iteration`."
  [event wanted-turn-id]
  (let [type
        (get event "type")

        reason
        (get gateway-contract/turn-wait-event-reasons type)

        own?
        (= (str (get event "turn_id")) (str wanted-turn-id))]

    (cond (and own? (contains? gateway-contract/turn-terminal-event-types type)) [:terminal event]
          (and own? (= "turn-deleted" reason)) [:terminal event]
          (and own? (contains? gateway-contract/turn-settled-statuses reason))
          [:terminal (assoc event "type" "turn.completed" "status" reason)]
          own? [:forward event]
          (contains? gateway-contract/queue-mirror-event-types type) [:forward event]
          :else [:skip event])))

(defn- read-sse-stream!
  "Read ONE SSE connection for `sid` from `cursor` until the wanted turn reaches
   a terminal event OR the stream closes. Forwards non-terminal events to
   `on-event` and advances `cursor*` (an atom holding the highest `:seq` seen)
   so a reconnect resumes losslessly. Returns `[:terminal event]` on a terminal
   event, or `[:closed]` when the daemon dropped the stream before the turn
   finished (EOF).

   On `subscription.ready` for a turn that is not the daemon's current turn, the
   stored row is checked once for settlement. The daemon registers the
   subscription before it writes that frame, so the stored row covers a late
   attachment or a reconnect gap, and subsequent events arrive on the stream."
  [sid cursor wanted-turn-id on-event cursor*]
  (open-sse-events! sid
                    cursor
                    cursor*
                    (fn [event]
                      (cond
                         (= "event.elided" (get event "type"))
                         (do (when on-event (on-event event))
                             (when (or (nil? (get event "turn_id"))
                                       (= (str wanted-turn-id) (get event "turn_id")))
                               (when-let [settled (gateway-contract/settled-turn-event
                                                    (get-turn sid wanted-turn-id) wanted-turn-id)]
                                 [:terminal settled])))

                         (= "subscription.ready" (get event "type"))
                         (when-not (= (str (get event "current_turn_id")) (str wanted-turn-id))
                           (when-let [settled (gateway-contract/settled-turn-event
                                                (get-turn sid wanted-turn-id) wanted-turn-id)]
                             [:terminal settled]))

                         :else
                         (let [[action event'] (sse-event-action event wanted-turn-id)]
                          (case action
                            :terminal
                            (do (when on-event (on-event event)) [:terminal event'])

                            :forward
                            (do (when on-event (on-event event)) nil)

                            nil))))))

(defn- read-events-until!
  "Block on the session SSE stream until the wanted turn reaches a terminal
   event. RECONNECTS (resuming from the last-seen cursor) when the gateway
   daemon drops the stream mid-turn — a transient blip or a daemon restart no
   longer strands the turn as a silent blank bubble. When the reconnect budget
   is spent, THROWS so the caller renders a real disconnect error instead of an
   empty answer."
  [sid cursor wanted-turn-id on-event]
  (let [cursor* (atom (long (or cursor 0)))]
    (loop [attempt 0]
      (let [outcome (try (read-sse-stream! sid @cursor* wanted-turn-id on-event cursor*)
                         (catch java.io.IOException _ [:closed])
                         ;; A non-200 mid-turn (502/503 while the daemon
                         ;; restarts) throws from open-sse-events!; treat it as a
                         ;; drop and reconnect, same as an EOF — otherwise a
                         ;; transient 5xx would strand the turn.
                         (catch clojure.lang.ExceptionInfo e
                           (if (:http-status (ex-data e)) [:closed] (throw e))))]
        (if (= :terminal (first outcome))
          (second outcome)
          ;; Stream closed before a terminal event → the daemon dropped us
          ;; mid-turn. Back off and reconnect from the last cursor; give up
          ;; (with a real error) once the budget is spent.
          (if (< (long attempt) (long sse-reconnect-max-attempts))
            (do (Thread/sleep (* (long sse-reconnect-backoff-ms) (inc (long attempt))))
                (recur (inc attempt)))
            (throw (ex-info "Lost connection to the gateway daemon before the turn finished."
                            {:gateway-disconnected true :turn-id (str wanted-turn-id)}))))))))

(defn submit-turn-sync!
  [sid {:keys [on-event] :as opts}]
  (let [submitted
        (submit-turn! sid (dissoc opts :on-event))

        turn
        (:turn submitted)

        turn-id
        (get turn "turn_id")]

    (when-let [e (get submitted "error")]
      (throw (ex-info (or (get submitted "message") (str e)) submitted)))
    (terminal-event->result (read-events-until! sid 0 turn-id on-event) turn-id)))

(defn attach-turn-sync!
  [sid tid {:keys [on-event]}]
  (terminal-event->result (read-events-until! sid 0 tid on-event) tid))
