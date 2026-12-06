(ns com.blockether.vis.internal.gateway.server
  "Gateway HTTP/SSE server.

   Clojure-native stack: reitit-ring routes -> Ring middleware -> a Jetty 12
   CORE handler (`ring.adapter.jetty9` — no servlet layer) on JDK virtual
   threads (`:virtual-threads? true`).
   SSE is a Ring `StreamableResponseBody` whose virtual thread is the
   connection's SINGLE socket writer: replay rides first, then it drains a
   bounded per-connection event queue that `state/fan-out!` enqueues onto,
   emitting a heartbeat comment on idle to keep the pipe warm and detect
   dead clients.

   This is internal plumbing, not a channel: it registers no channel
   descriptor and owns no renderer - it ships canonical IR and the
   client renders (§4.1). Any host process (the `vis-agent gateway start` daemon, a
   TUI run, an embedded caller) can start it alongside whatever else it
   is doing via `start!`."
  (:require
    [clojure.java.io :as io]
    [clojure.string :as str]
    [com.blockether.vis.contract.activity :as activity-contract]
    [com.blockether.vis.contract.attach :as attach]
     [com.blockether.vis.contract.document :as document]
     [com.blockether.vis.contract.gateway :as gateway-contract]
    [com.blockether.vis.contract.voice :as voice-contract]
    [com.blockether.vis.contract.openapi :as openapi-contract]
    [com.blockether.vis.internal.config.core :as config]
    [com.blockether.vis.internal.bus :as bus]
    [com.blockether.vis.internal.gateway.wiring :as wiring]
    [com.blockether.vis.internal.docs.core :as docs]
    [com.blockether.vis.internal.extension.package-catalog :as package-catalog]
    [com.blockether.vis.internal.extension.core :as extension]
    [com.blockether.vis.internal.extension.client :as client-extensions]
    [com.blockether.vis.internal.gateway.discovery :as discovery]
    [com.blockether.vis.internal.gateway.view :as gw-view]
    [com.blockether.vis.internal.gateway.pairing :as pairing]
    [com.blockether.vis.internal.gateway.runtime :as protocol]
    [com.blockether.vis.internal.gateway.push :as push]
    [com.blockether.vis.internal.gateway.sounds :as sounds]
    [com.blockether.vis.internal.gateway.state :as state]
    [com.blockether.vis.internal.task :as task]
    [com.blockether.vis.contract.wire :as wire]
    [com.blockether.vis.internal.gateway.server.transport.sse :as sse]
    [com.blockether.vis.internal.gateway.server.council :as council-api]
    [com.blockether.vis.internal.gateway.server.automations :as automations-api]
    [com.blockether.vis.internal.automation.core :as automation]
    [com.blockether.vis.internal.automation.runner :as automation-runner]
    [com.blockether.vis.internal.loop :as lp]
    [com.blockether.vis.internal.loop.errors :as loop-errors]
    [com.blockether.vis.internal.gateway.server.decisions :as decisions-api]
    [com.blockether.vis.internal.gateway.server.devices :as devices-api]
    [com.blockether.vis.internal.gateway.server.fs :as fs-api]
    [com.blockether.vis.internal.gateway.server.http :as http]
    [com.blockether.vis.internal.gateway.server.instance :as instance]
    [com.blockether.vis.internal.gateway.server.mcp :as mcp-api]
    [com.blockether.vis.internal.gateway.server.projects :as projects-api]
    [com.blockether.vis.internal.gateway.server.providers :as providers-api]
    [com.blockether.vis.internal.gateway.server.proxy :as proxy-api]
    [com.blockether.vis.internal.gateway.server.sessions :as sessions-api]
    [com.blockether.vis.internal.gateway.server.sdk :as sdk-api]
    [com.blockether.vis.internal.gateway.server.sdk-fs :as sdk-fs-api]
    [com.blockether.vis.internal.gateway.server.settings :as settings-api]
    [com.blockether.vis.internal.gateway.server.speech :as speech-api]
    [com.blockether.vis.internal.gateway.server.voice :as voice-api]
    [com.blockether.vis.internal.gateway.server.tasks :as tasks-api]
    [com.blockether.vis.internal.gateway.server.transcripts :as transcripts-api]
    [com.blockether.vis.internal.gateway.server.turns :as turns-api]
    [com.blockether.vis.internal.gateway.server.views :as views-api]
    [com.blockether.vis.internal.gateway.server.web :as web]
    [com.blockether.vis.internal.sandbox.gateway :as gateway-sandbox]
    [com.blockether.vis.internal.sandbox.jail :as process-jail]
    [com.blockether.vis.internal.python.worker :as python-worker]
    [com.blockether.vis.internal.gateway.resources :as resources]
    [com.blockether.vis.internal.extension.services :as services]
    [com.blockether.vis.internal.python.extensions :as python-extensions]
    [com.blockether.vis.internal.gateway.stdio :as stdio]
    [com.blockether.vis.internal.python.runtime :as python-runtime]
    [com.blockether.vis.internal.paths :as paths]
    [com.blockether.vis.internal.runtime.activation :as runtime-activation]
    [com.blockether.vis.internal.janitor :as janitor]
    [com.blockether.vis.internal.foundation.housekeeping :as housekeeping]
    [com.blockether.vis.internal.config.toggles :as toggles]
    [com.blockether.vis.internal.config.scoped :as scoped]
    [com.blockether.vis.internal.util :as util]
    [com.blockether.vis.internal.speech.core :as speech]
    [com.blockether.vis.internal.speech.residency :as speech-residency]
    [reitit.exception :as reitit-exception]
    [reitit.ring :as rr]
    [com.blockether.vis.internal.decisions.cache :as decision-cache]
    [com.blockether.vis.internal.decisions.core :as decisions]
    [com.blockether.vis.internal.decisions.jobs :as decision-jobs]
    [ring.adapter.jetty9 :as jetty]
    [ring.core.protocols :as ring-protocols]
    [ring.middleware.cookies :as ring-cookies]
    [ring.middleware.params :as ring-params]
    [ring.middleware.multipart-params :as ring-multipart]
    [ring.middleware.multipart-params.byte-array :as multipart-ba]
    [taoensso.telemere :as tel])
  (:import [java.io EOFException IOException InputStream OutputStream PushbackInputStream]
           [java.net BindException InetSocketAddress]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files LinkOption OpenOption Path]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]
           [java.util.concurrent ArrayBlockingQueue Callable CancellationException ExecutionException FutureTask Semaphore TimeUnit TimeoutException]
           [java.util.function Predicate]
           [java.util.zip GZIPInputStream GZIPOutputStream ZipException]
           [org.eclipse.jetty.io Connection Connection$Listener EndPoint]
           [org.eclipse.jetty.server ConnectionFactory HttpConfiguration HttpConnectionFactory
            Server ServerConnector]
           [org.eclipse.jetty.server.handler.gzip GzipHandler]))

(def ^:private DEFAULT_PORT 7890)

(def ^:private DEFAULT_HOST "127.0.0.1")

(def ^:private SSE_QUEUE_CAP
  "Per-SSE-connection bounded event queue. `state/fan-out!` (the TURN's
   thread) only ever ENQUEUES here — it never touches the socket — so a
   stalled client (TCP backpressure: backgrounded tab, dead Wi-Fi, buffering
   proxy) fills its own queue and is DROPPED on overflow instead of parking
   the appender, the heartbeat, sibling watchers, or the turn itself."
  1024)

(def ^:private IDLE_REAP_MS 1000)

(def ^:private STARTUP_IDLE_GRACE_MS 30000)

(def ^:private STUCK_TURN_IDLE_MS
  "How long a turn may show no progress at all - no new event on any ring, and
   no block or tool that its worker runs - before a managed daemon with NO
   client left treats it as a ghost rather than as work. A long tool run never
   counts: `state/running-turn-progress` reports it as `:working`. Short enough
   that a wedged daemon releases the port while a human is still looking at it."
  60000)

(def ^:private CLIENT_LEASE_TOUCH_MS
  "Granularity of the lease refresh. A lease already seen this recently is not
   written again, so a busy client costs no `swap!` per request."
  (:touch-ms gateway-contract/client-lease))

(def ^:private CLIENT_LEASE_UNKNOWN_HEADER
  "The response header that names a lease this daemon does not hold. A restart
   loses every lease, and the reaper retires a silent one. The client reads this
   header and takes a new lease instead of working without one."
  (:unknown-header gateway-contract/client-lease))

;; Delivered by `stop!`; `serve-main!` parks on it so a stopped daemon process
;; EXITS instead of idling forever. In-process callers (tests, REPL) deliver
;; harmlessly — nothing is parked on the latch there.
(defonce ^:private serve-exit (promise))

(defonce ^:private idle-reaper (atom nil))

;; Where the running turns' event rings stood when they last MOVED, and when that
;; was: `{:marker {:turns n :seq n} :since ms}`. Sampled once per reap sweep, so
;; the stall clock measures the TURN and not the moment the last watcher left.
(defonce ^:private turn-progress-watch (atom nil))

(defn- log-client-lease-warning!
  "Emit rare lease-compaction warnings to BOTH telemetry and the managed
   gateway's stderr log. The explicit stderr line remains visible when the
   gateway's asynchronous telemetry handler is saturated."
  [event data]
  (let [message (str "gateway " (name event) " " (wire/json-str data))]
    (tel/log! :warn [message])
    (.println System/err (str (java.time.Instant/now) " WARN " message))))

(defn- compact-client-leases
  "Drop every lease whose owner is gone and collapse duplicate live leases to one
   per process. Returns the original map by identity when no cleanup is needed,
   keeping the once-per-second steady-state sweep allocation-light.

   An owner proves itself in exactly one of two ways, because only one of them
   exists on this machine:

     a pid    the process is alive HERE - a killed TUI is gone within the second
     no pid   a REMOTE client, judged by its own traffic: every request it makes
              refreshes the lease ([[touch-client-lease!]]), so silence past
              `CLIENT_LEASE_TTL_MS` is the only evidence a phone or a `--gateway`
              CLI that vanished mid-flight will ever leave. Before this, one such
              lease pinned the daemon for the life of the machine."
  [clients now]
  (let [seen-pids
        (java.util.HashSet.)

        removed-ids
        (transient [])

        counts
        (long-array 3)]

    ; [dead duplicates expired]
    (reduce-kv (fn [_ client-id {:keys [pid last-seen-at connected-at]}]
                 (if (some? pid)
                   (cond (not (.add seen-pids pid))
                         (do (aset-long counts 1 (unchecked-inc (aget counts 1)))
                             (conj! removed-ids client-id))
                         (not (discovery/pid-alive-cached? pid))
                         (do (aset-long counts 0 (unchecked-inc (aget counts 0)))
                             (conj! removed-ids client-id)))
                   (when (> (- (long now) (long (or last-seen-at connected-at 0)))
                            (long instance/CLIENT_LEASE_TTL_MS))
                     (aset-long counts 2 (unchecked-inc (aget counts 2)))
                     (conj! removed-ids client-id)))
                 nil)
               nil
               clients)
    (let [removed-ids (persistent! removed-ids)]
      {:clients (if (seq removed-ids) (reduce dissoc clients removed-ids) clients)
       :dead (aget counts 0)
       :duplicates (aget counts 1)
       :expired (aget counts 2)})))

(defn- release-sdk-client!
  [client-id]
  (doseq [[_ stream] (:sse-clients @instance/server-state)
          :when (= client-id (:client-id stream))]
    ((:wake! stream)))
  (sdk-api/release-client! client-id))

(defn- reap-client-leases!
  "Compact the process-lease map without clobbering a concurrent register or
   release. A skipped CAS is harmless; the one-second reaper retries."
  []
  (when-let [state @instance/server-state]
    (let [before (:clients state)
          {:keys [clients dead duplicates expired]} (compact-client-leases before (util/now-ms))
          ;; An expired lease IS a dead owner - the pid it would have been judged by
          ;; lives on another machine.
          gone (+ (long dead) (long expired))
          removed (+ gone (long duplicates))]

      (when (pos? removed)
        (let [applied? (volatile! false)]
          (swap! instance/server-state
            (fn [current]
              (if (identical? before (:clients current))
                (do (vreset! applied? true)
                    (-> current
                        (assoc :clients clients)
                        (update :client-leases-reaped-total (fnil + 0) removed)
                        (update :client-dead-reaped-total (fnil + 0) gone)
                        (update :client-duplicates-reaped-total (fnil + 0) duplicates)))
                (do (vreset! applied? false) current))))
          (when @applied?
            (doseq [client-id (remove #(contains? clients %) (keys before))]
              (client-extensions/detach-owner! client-id)
              (release-sdk-client! client-id))
            (log-client-lease-warning! :client-leases-compacted
                                       {:before (count before)
                                        :after (count clients)
                                        :dead dead
                                        :expired expired
                                        :duplicates duplicates})))))))

(defn- reap-sse-clients!
  "Close every SSE stream whose owning process is gone.

   An exiting TUI releases its client lease at once (and a killed one has its
   lease compacted within a second), but the event stream it had open kept
   counting as a client of its own until a keepalive write finally failed - so a
   managed daemon outlived its last TUI by up to `HEARTBEAT_MS`. Streams without
   a pid (remote companion/browser clients) own no local process and are never
   touched."
  []
  (when-let [state @instance/server-state]
    (doseq [[sub-id {:keys [pid close!]}] (:sse-clients state)]
      (when (and pid (not (discovery/pid-alive-cached? pid)))
        (swap! instance/server-state update :sse-clients dissoc sub-id)
        (when close! (try (close!) (catch Throwable _ nil)))))))

(defn- gateway-client-metrics
  []
  (let [{:keys [clients sse-clients client-registrations-total client-releases-total
                client-replacements-total client-leases-reaped-total client-dead-reaped-total
                client-duplicates-reaped-total]}
        @instance/server-state]
    {:gateway-client-leases (count clients)
     :gateway-sse-clients (count sse-clients)
     :gateway-client-registrations-total (long (or client-registrations-total 0))
     :gateway-client-releases-total (long (or client-releases-total 0))
     :gateway-client-replacements-total (long (or client-replacements-total 0))
     :gateway-client-leases-reaped-total (long (or client-leases-reaped-total 0))
     :gateway-client-dead-reaped-total (long (or client-dead-reaped-total 0))
     :gateway-client-duplicates-reaped-total (long (or client-duplicates-reaped-total 0))}))

(defn- client-count
  "O(1) hot-path count. Dead and duplicate process leases are removed by the
   daemon-local one-second reaper instead of being re-scanned on every status
   response."
  []
  (let [{:keys [clients sse-clients]} @instance/server-state]
    (+ (count clients) (count sse-clients))))

(defn- running-turn-count [] (state/running-turn-count))

(defonce ^:private extension-startup (atom {:stage "idle"}))

(defn- extension-diagnostic-text
  "Extension diagnostics a person can share: no terminal control codes or credentials,
   and paths under home read `~/…` instead of naming the user."
  [text]
  (paths/compact-path-text nil
                           (-> (str text)
                               (str/replace #"\u001b\[[0-?]*[ -/]*[@-~]" "")
                               (str/replace #"[\p{Cntrl}&&[^\n\t]]" "")
                               (util/redact-secret-text (keep (fn [[key value]]
                                                                (when (util/secret-key? key) value))
                                                              (System/getenv))))))

(defn- extension-startup-status
  "Current extension counts and safe diagnostics for client registration and admin status."
  []
  (let [status (assoc @extension-startup :packages (vec (python-runtime/preparation-status)))]
    (if (= "ready" (:stage status))
      (let [failures (python-extensions/load-failures)]
        (assoc status
          :loaded (count (python-extensions/loaded-python-extensions))
          :failed (count failures)
          :failures (mapv (fn [{:keys [file extension error stale?]}]
                            {:file (some-> file
                                           extension-diagnostic-text)
                             :extension (some-> extension
                                                extension-diagnostic-text)
                             :error (extension-diagnostic-text error)
                             :stale (boolean stale?)})
                          failures)))
      status)))

(defn- prepare-known-project!
  "Prepare the catalog of one project root in the background. A failure only logs."
  [root]
  (when (.isDirectory (java.io.File. ^String root))
    (try (wiring/sync-host-extensions! root)
         (python-extensions/prepare-project-in-background! root)
         (catch Throwable t
           (tel/log! {:level :warn
                      :id ::project-extensions-failed
                      :data {:root root
                             :error (extension-diagnostic-text (or (ex-message t) (str t)))}
                      :msg "Could not prepare the extensions of a known project"})))))

(defn- prepare-known-projects!
  "Prepare the catalog of each project that the person added or opened before (#396),
   archived projects too. A session there then reuses that catalog and does not wait
   for its first load, and its extensions declare their automations without a session
   (#456). One failed project never stops the others. A session load goes first (#407)."
  []
  (run! prepare-known-project!
        (distinct (keep #(get % "workspace_root") (state/list-projects {:archived :include})))))

(defn- finish-extension-reload!
  [reload-id]
  (try (wiring/sync-host-extensions! nil)
       (prepare-known-projects!)
       (catch Throwable t
         (tel/log! {:level :warn
                    :id ::extension-reload-refresh-failed
                    :data {:error (extension-diagnostic-text (ex-message t))}})))
  (state/broadcast-extensions-reload! reload-id))

(defonce ^:private project-loader
  ;; ONE daemon thread prepares the projects that this gateway learns about after it starts.
  (delay (java.util.concurrent.Executors/newSingleThreadExecutor (util/daemon-thread-factory
                                                                   "vis-project-extensions"))))

(defonce ^:private queued-project-roots (atom #{}))

(defn- project-root-changed!
  "Prepare an added or moved project in the background, so its extension automations
   exist before its first session (#456). Adding a project allows its extension code to
   run, as a gateway start already does for each known project. A root waits in the
   queue once. A moved or deleted project changed automation rows: wake the scheduler."
  [{:keys [op root]}]
  (when (#{:added :moved} op)
    (let [[queued] (swap-vals! queued-project-roots conj root)]
      (when-not (contains? queued root)
        (.submit ^java.util.concurrent.ExecutorService @project-loader
                 ^Runnable
                 (fn []
                   (swap! queued-project-roots disj root)
                   (prepare-known-project! root))))))
  (when (#{:moved :deleted} op) (automation/changed!)))

(defn- prepare-startup-extensions!
  "Load the global catalog after HTTP starts so clients can report preparation without a
   health timeout. Then prepare the catalogs of known projects, so the first session in a
   project after a start does not wait for them. The gateway has no project of its own:
   it never prepares the directory it started in. Unchanged extensions register from
   their saved manifests, and a warm worker waits for the next extension context (#407)."
  []
  (python-extensions/use-registration-manifests! true)
  (lp/set-project-root-listener! #'project-root-changed!)
  ;; A later successful scan must clear a failed startup, including an empty catalog.
  (python-extensions/add-change-listener! ::extension-startup
                                          (fn [{:keys [project-root]}]
                                            (when-not project-root
                                              (reset! extension-startup {:stage "ready"}))))
  (try (python-extensions/ensure-python-extensions-loaded! {:global-only? true})
       (wiring/sync-host-extensions! nil)
       (reset! extension-startup {:stage "ready"})
       (catch Throwable t
         (reset! extension-startup {:stage "failed"
                                    :error (extension-diagnostic-text (or (ex-message t)
                                                                          (str t)))})))
  (try (prepare-known-projects!)
       (catch Throwable t
         (tel/log! {:level :warn
                    :id ::known-projects-failed
                    :data {:error (extension-diagnostic-text (or (ex-message t) (str t)))}
                    :msg "Could not list the known projects at startup"})))
  ;; The next session then takes a warm worker for its extension contexts (#407).
  (python-extensions/keep-spare-workers!))

(defn- status-map
  []
  (let [{:keys [port host db require-token? managed?]}
        @instance/server-state

        {:keys [gateway-client-leases gateway-sse-clients gateway-client-registrations-total
                gateway-client-releases-total gateway-client-replacements-total
                gateway-client-leases-reaped-total]}
        (gateway-client-metrics)

        machine-name
        (config/machine-name)]

    (cond-> {:status (if @instance/server-state "running" "stopped")
             :id (instance/gateway-instance-id db host port)
             :protocol (protocol/handshake)
             :pid (discovery/current-pid)
             :host host
             :port port
             :db (when db (str (discovery/db-target db)))
             :require_token (boolean require-token?)
             :managed (boolean managed?)
             :clients (+ (long gateway-client-leases) (long gateway-sse-clients))
             :client_leases gateway-client-leases
             :sse_clients gateway-sse-clients
             :client_registrations_total gateway-client-registrations-total
             :client_releases_total gateway-client-releases-total
             :client_replacements_total gateway-client-replacements-total
             :client_leases_reaped_total gateway-client-leases-reaped-total
             :running_turns (running-turn-count)
             ;; The speech models in memory, their sizes and the limit (#448).
             :speech_models (speech-residency/status)}
      ;; A gateway without a name omits the key, so an old client sees no change.
      machine-name
      (assoc :machine_name machine-name))))

(declare stop!)

(defn- ensure-self-registered!
  "Repair this live daemon's registry when it is missing or still points at a
   dead predecessor. Never overwrite another live PID: that keeps close/reopen
   handoff ownership monotonic even while shutdown and startup overlap."
  []
  (when-let [{:keys [^Server server db port host token]} @instance/server-state]
    (when (and server db (.isStarted server))
      (try
        (let [entry (discovery/read-registry db)
              owner-pid (:pid entry)
              self-pid (discovery/current-pid)
              ours? (= owner-pid self-pid)
              complete?
              (and ours? (= port (:port entry)) (= host (:host entry)) (= token (:secret entry)))]

          (when (and (not complete?)
                     (or (nil? owner-pid) ours? (not (discovery/pid-alive? owner-pid))))
            (discovery/register-self! db {:port port :host host :secret token})))
        (catch Throwable t
          (tel/log! :warn ["gateway: registry self-repair failed" (ex-message t)]))))))

(defn- idle-shutdown-eligible?
  "True when this daemon is allowed to stop itself. Foreground `vis-agent gateway start`
   is user-owned and lives until Ctrl-C/admin stop; auto-spawned gateway daemons are
   managed by client refcounts. A fresh auto-spawn gets a startup grace period so it
   does not exit before the spawning TUI has had a chance to register its lease."
  []
  (let [{:keys [managed? saw-client? started-at-ms]} @instance/server-state]
    (and managed?
         (or saw-client?
             (>= (- (util/now-ms) (long (or started-at-ms 0))) (long STARTUP_IDLE_GRACE_MS))))))

(defn- note-turn-progress!
  "Sample how far the turns this daemon still counts as running have advanced,
   remembering when that sample last CHANGED. Called on every reap sweep whatever
   the client count, so [[turns-stalled?]] never mistakes \"the last client just
   left\" for \"this turn stopped moving a minute ago\"."
  []
  (let [marker
        (state/running-turn-progress)

        now
        (util/now-ms)]

    (swap! turn-progress-watch (fn [prev]
                                 (if (and prev (= marker (:marker prev)))
                                   prev
                                   {:marker marker :since now})))))

(defn- turns-stalled?
  "True when turns are still counted as running but nothing about them has moved
   for `STUCK_TURN_IDLE_MS` and none of them is inside a block or a tool that
   its worker runs. `running-turn-count` alone cannot end a daemon's
   life: a turn whose launch died before it could clear `:current-turn`, or whose
   worker is parked in uninterruptible code and ignored its cancel, keeps that
   entry forever - and the daemon then outlives every client of a turn that will
   never produce another event, holding the port until someone kills the pid."
  []
  (let [{:keys [marker since]} @turn-progress-watch]
    (boolean (and marker
                  (pos? (long (:turns marker)))
                  (zero? (long (:working marker 0)))
                  (>= (- (util/now-ms) (long (or since 0))) (long STUCK_TURN_IDLE_MS))))))

(defn- idle-shutdown-reason
  "Why this managed daemon may stop itself right now, or nil to keep serving.
   `:idle` - nothing holds it. `:stalled-turns` - no client left AND every turn it
   still counts as running has stopped producing events, so nothing alive is
   watching and nothing will finish. Zero clients plus a MOVING turn keeps it
   serving: that is \"I closed the TUI, finish in the background\"."
  []
  (when (and @instance/server-state
             (not (:starting? @instance/server-state))
             (idle-shutdown-eligible?)
             (zero? (long (client-count))))
    (cond (zero? (long (running-turn-count))) :idle
          (turns-stalled?) :stalled-turns)))

(defn- maybe-stop-when-idle!
  "Refcount shutdown (Q1): no timer/idle timeout for foreground daemons. A managed
   daemon exits when no live client lease/SSE stream remains and no turn is still
   moving. Dead-pid leases do not count, so a killed TUI cannot pin the daemon
   forever - and neither can the ghost turn it left behind, which is cancelled on
   the way out so nothing is left holding a cancellation token nobody will fire."
  []
  (when (idle-shutdown-reason)
    (future (try (Thread/sleep 25) ; let the HTTP response that released the last client flush
                 (when-let [reason (idle-shutdown-reason)]
                   (when (= :stalled-turns reason)
                     (tel/log! :warn
                               ["gateway: no clients and" (running-turn-count)
                                "stalled turn(s) - stopping"]))
                   ;; Cancel, do not park: the ghost turn of a killed client would
                   ;; resume on each start.
                   (stop! {:park-turns? false}))
                 (catch Throwable t
                   (tel/log! :warn ["gateway: refcount shutdown failed" (ex-message t)]))))))

(defn- reap-sweep!
  "One reap sweep, with every step isolated. A step that throws loses ITS step for
   this second and nothing else - above all it must not cost the refcount-shutdown
   check, which is the only thing that ever ends a managed daemon's life."
  []
  (let [step! (fn [label f]
                (try (f)
                     (catch Throwable t
                       (tel/log! :warn ["gateway: idle reap step failed" label (ex-message t)]))))]
    (step! "self-register" ensure-self-registered!)
    (step! "client-leases" reap-client-leases!)
    (step! "sse-clients" reap-sse-clients!)
    (step! "turn-progress" note-turn-progress!)
    (step! "uploads" #(turns-api/reap-uploads! (util/now-ms)))
    (step! "refcount-shutdown" maybe-stop-when-idle!)))

(defn- ensure-idle-reaper!
  "Managed daemons reap dead and duplicate process leases once per second, then
   evaluate refcount shutdown. Status/health requests therefore read an O(1)
   count and never perform OS liveness probes or rebuild a set.

   The loop is armed once per boot and is the ONLY place shutdown is evaluated, so
   it must be unkillable: [[reap-sweep!]] isolates each step, and the client
   register/release and status handlers re-arm it if it ever did die."
  []
  (when (compare-and-set! idle-reaper nil ::starting)
    (reset! turn-progress-watch nil)
    (reset! idle-reaper (future (try (loop []

                                       (Thread/sleep (long IDLE_REAP_MS))
                                       (when @instance/server-state (reap-sweep!) (recur)))
                                     (catch Throwable t
                                       (tel/log! :warn
                                                 ["gateway: idle reaper failed" (ex-message t)]))
                                     (finally (reset! idle-reaper nil)))))))

;; Bearer token (§3)

(defn- default-token-path ^Path [] (.toPath (discovery/default-token-file)))

(defn- ensure-token!
  "Read the bearer token at `path`, minting one on first run. The token file
   is CREATED owner-only (600) ATOMICALLY via create-with-attribute rather
   than write-then-chmod, so the secret is never briefly world-readable at the
   process umask."
  ^String [^Path path]
  (if (Files/exists path (make-array LinkOption 0))
    (str/trim (String. (Files/readAllBytes path) StandardCharsets/UTF_8))
    (let [token
          (str (java.util.UUID/randomUUID))

          owner-only
          (PosixFilePermissions/asFileAttribute (PosixFilePermissions/fromString "rw-------"))]

      (some-> (.getParent path)
              (Files/createDirectories (make-array FileAttribute 0)))
      (try (Files/createFile path (into-array FileAttribute [owner-only]))
           (catch UnsupportedOperationException _
             ;; Non-POSIX filesystem: create without the perm attribute.
             (Files/createFile path (make-array FileAttribute 0))))
      (Files/write path (util/utf8 token) ^"[Ljava.nio.file.OpenOption;" (make-array OpenOption 0))
      token)))

;; SSE (§6.3)

(defn- sse-cursor
  [request]
  (or (some-> (get-in request [:headers "last-event-id"])
              parse-long)
      (some-> (get-in request [:query-params "cursor"])
              parse-long)
      0))

(defn- request-client-pid
  "OS pid of the LOCAL vis process that opened this connection, from the
   `X-Vis-Client-Pid` header every gateway client sends. Remote clients (phone,
   browser) send none: such a stream owns no local pid and is never pid-reaped."
  [request]
  (some-> (get-in request [:headers "x-vis-client-pid"])
          parse-long))

(defn- without-settled-picture
  "Drop the repeated live close picture; every supported client rebuilds it."
  [event]
  (if (and (= "view.close" (get event "type"))
           (= "live" (get event "kind"))
           (map? (get event "result")))
    (update event "result" dissoc "view")
    event))

(defn- app-frames
  "The transform of the app frames of one event stream, as `request` asked. With
   `app_patches=elided`, a large patch of an app goes out without its patch. With
   `app_opens=summary`, the `view.open` of a large app carries its summary. Such a
   client reads an app again, and only while it shows that app."
  [request]
  (let [asked? (fn [option value]
                 (= value
                    (some-> (get-in request [:query-params option])
                            str/trim)))]
    (comp (if (asked? "app_opens" "summary") gw-view/summarized-app-open identity)
          (if (asked? "app_patches" "elided") gw-view/elided-app-patch identity))))

(defn- encode-activity
  [forms event]
  (activity-contract/encode-stream-event forms event gateway-contract/turn-terminal-event-types))

(defn- seed-activity
  [forms {:strs [session_id] :as snapshot}]
  (reduce (fn [known frame] (first (encode-activity known frame)))
          (into {} (remove #(= session_id (first (key %)))) forms)
          (get-in snapshot ["turn" "frames"])))

(defn- forget-activity
  [forms sid]
  (into {} (remove #(= (str sid) (first (key %)))) forms))

(defn- stream-outbound
  "Project before encoding. Return the new Activity state without changing the writer."
  [project]
  (fn [{:keys [forms forget capture event stored]}]
    (if forget
      [nil (forget-activity forms forget)]
      (let [event (if capture (state/attach-frame capture stored) event)
            [next-forms frame] (if capture [(seed-activity forms event) event]
                                 (encode-activity forms (project event)))
            {:keys [bytes elided?]} (sse/encode-frame frame)]
        [bytes (cond elided? {}
                     (= "session.deleted" (get event "type")) (forget-activity next-forms (get event "session_id"))
                     :else next-forms)]))))

(defn- write-sse! [^OutputStream out ^bytes bytes]
  (.write out bytes)
  (.flush out))

(def ^:private sse-wake
  "Sentinel queued to unpark a pump parked in `.poll`; never written to a socket."
  ::sse-wake)

(def ^:private SSE_GZIP_BUFFER_BYTES
  "Deflate buffer for ONE compressed event stream. Small on purpose: every frame
   is flushed, so the buffer only has to hold the largest single frame's
   compressed output, and one of these is allocated per connected client."
  8192)

(defn- sse-gzip?
  "Does this client want the event stream COMPRESSED?

   SSE is the gateway's largest payload by far and the most redundant one — the
   same block ids, types and key names on every frame. A real capture of one
   session's stream compressed 16.1x (3,791,664 -> 236,162 bytes), which a phone
   on a metered or distant link pays directly.

   Strictly OPT-IN by `Accept-Encoding`, never a default: `GzipHandler` cannot do
   this (its deflater buffers, so a compressed SSE body stops arriving as it
   happens, which is why `text/event-stream` stays in its exclusions), and the
   stream below is only prompt because it SYNC-flushes per frame. A client that
   does not advertise `gzip` — the Clojure `client.clj` reader disables
   compression on its own side — gets exactly the bytes it gets today.

   Read as TOKENS rather than as a substring, because `gzip;q=0` is a client
   REFUSING gzip: serving it compressed anyway would hand a live view bytes it
   has already said it cannot inflate, which reads as a dead stream."
  [request]
  (->> (-> (get-in request [:headers "accept-encoding"])
           str
           str/lower-case
           (str/split #","))
       (some (fn [token]
               (let [[coding & params] (map str/trim (str/split (str/trim token) #";"))]
                 (and (= "gzip" coding) (not-any? #(re-matches #"q=0(\.0{1,3})?" %) params)))))
       boolean))

(defn- sse-stream
  "The stream ONE SSE body writes every frame to: the socket stream, or a gzip
   stream over it when the client asked for compression.

   `syncFlush` is the whole contract: with it, `.flush` ends the deflate block
   with an empty stored block, so the client's inflater can emit every byte
   written so far. Each frame and each heartbeat is already followed by a
   `.flush`, so compressed frames arrive exactly as promptly as plain ones.
   Closing this stream finishes the gzip member and closes the socket stream
   under it, which is what the bodies' `finally` already does."
  ^OutputStream [^OutputStream out gzip?]
  (if gzip? (GZIPOutputStream. out (int SSE_GZIP_BUFFER_BYTES) true) out))

(defn- sse-encoding-headers
  "`sse/sse-headers` plus the content negotiation a compressed stream needs.
   `Vary` keeps a cache or proxy from handing a compressed body to a client that
   never asked for one."
  [gzip?]
  (cond-> sse/sse-headers
    gzip?
    (assoc "Content-Encoding"
      "gzip" "Vary"
      "Accept-Encoding")))

(defn- sse-closer
  "Stop one SSE connection. Wake an idle writer before cleanup. On overflow,
   run cleanup on a separate thread: closing a gzip stream can write to the socket."
  [^OutputStream out ^ArrayBlockingQueue queue dead? unsubscribe! & [invalidate!]]
  (let [cleanup! (fn []
                   (try (unsubscribe!) (catch Throwable _ nil))
                   (try (.close out) (catch Throwable _ nil)))]
    (fn close!
      ([] (close! false))
      ([overflow?]
       (when (compare-and-set! dead? false true)
         (when invalidate! (invalidate!))
         (.offer queue sse-wake)
         (if overflow?
           (Thread/startVirtualThread cleanup!)
           (cleanup!)))
       nil))))

(defn- sse-sink
  "NON-BLOCKING fan-out sink for one SSE connection: offer the event onto the
   bounded `queue`, never touch the socket. On overflow (the client is not
   draining) mark the subscriber dead and move cleanup off the appending thread."
  [^ArrayBlockingQueue queue close!]
  (with-meta (fn [event]
               (when-not (.offer queue event) (close! true)))
    {::state/bounded-sse true}))

(defn- pump-sse!
  "Drain `queue` onto the connection — the SINGLE writer loop, run on the SSE
   body's own virtual thread. Each dequeued event goes through `write!`; an
   idle `HEARTBEAT_MS` gap emits a keepalive comment instead (dead-client
   detection). Exits when `dead?` is set (queue overflow dropped this
   subscriber) or a socket write throws (client gone)."
  [^OutputStream out ^ArrayBlockingQueue queue dead? write!]
  (loop []

    (when-not @dead?
      (let [event (.poll queue (long sse/HEARTBEAT_MS) TimeUnit/MILLISECONDS)]
        (cond (nil? event) (do (.write out (.getBytes ": ping\n\n" StandardCharsets/UTF_8))
                               (.flush out))
              (identical? sse-wake event) nil
              :else (write! event)))
      (recur))))

(def ^:private SSE_PROXY_PAD_BYTES
  "Bytes an edge proxy must see before it stops buffering a streaming body."
  8192)

(def ^:private sse-proxy-pad-filler
  "Filler for the proxy pad, as one string per encoding.

   Spaces for a plain stream. For a COMPRESSED one they are useless: 8KB of
   spaces deflates to a few dozen bytes, and it is the bytes ON THE WIRE that an
   edge proxy counts, so the pad would silently stop doing its job the moment a
   client asked for gzip. The compressed pad is therefore random characters over
   a 64-symbol alphabet, which deflate cannot do better than ~6 bits each, so
   `2 * SSE_PROXY_PAD_BYTES` of them clear the threshold compressed. Built once
   per image — the pad is a fixed number of bytes, not a secret."
  (let [alphabet
        "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789.-"

        random
        (java.util.Random. 1)]

    {:plain (apply str (repeat SSE_PROXY_PAD_BYTES " "))
     :gzip (apply str
             (repeatedly (* 2 (long SSE_PROXY_PAD_BYTES))
                         #(.charAt alphabet (.nextInt random (count alphabet)))))}))

(defn- sse-proxy-pad!
  "SSE comment pad, written to a PROXIED connection only. Edge proxies
   (Cloudflare tunnels, nginx) buffer a streaming body until a byte threshold,
   so without it the first real frames sit in the edge buffer and live streaming
   reads as dead. Direct clients shouldn't pay the bytes."
  [^OutputStream out gzip?]
  (.write out
          (.getBytes (str ": " (get sse-proxy-pad-filler (if gzip? :gzip :plain)) "\n\n")
                     StandardCharsets/UTF_8))
  (.flush out))

(defn- raw-ready
  [sid cursor tid]
  (gateway-contract/subscription-ready-event
    {:session-id sid :cursor cursor :current-turn-id tid :is-live (some? tid)
     :server-time-ms (util/now-ms) :goal (get (state/soul sid) "goal")}))

(defn- raw-cursor
  [request]
  (let [raw (get-in request [:query-params "sids"])
        [_ id cursor] (when (string? raw)
                        (re-matches #"([A-Fa-f0-9-]{36})(?::(-?[0-9]+))?" raw))
        sid (some-> id parse-uuid)
        after (or (some-> (get-in request [:headers "last-event-id"]) str/trim parse-long)
                  (if cursor (parse-long cursor) 0))]
    (when (and sid (some? after) (not (neg? (long after)))) [sid after])))

(defn- track-sse!
  [sub-id owner-pid client-id close! & [stream-id stream]]
  (let [wake! #(close! true)
        state (swap! instance/server-state
                     (fn [st]
                       (when st
                         (if (or (nil? client-id) (contains? (:clients st) client-id))
                           (cond-> (-> st
                                       (assoc :saw-client? true)
                                       (assoc-in [:sse-clients sub-id]
                                                 {:pid owner-pid :client-id client-id
                                                  :close! close! :wake! wake!}))
                             stream-id (assoc-in [:attach-streams stream-id] stream))
                           st))))]
    (when-not (contains? (:sse-clients state) sub-id) (wake!))))

(defn- forget-stream!
  [sub-id stream-id]
  (swap! instance/server-state
         #(when % (cond-> (update % :sse-clients dissoc sub-id)
                    stream-id (update :attach-streams dissoc stream-id))))
  (maybe-stop-when-idle!))

(defn- replay-gap-frame
  [sid head]
  (gateway-contract/elided-event
    (gateway-contract/stamp-session-event {} sid head (util/now-ms) "replay")
    "replay_unavailable"))

(defn- write-raw-replay!
  [write! sid {:keys [cursor descriptors gap? through turn-id]}]
  (write! (raw-ready sid cursor turn-id))
  (if gap?
    (write! (replay-gap-frame sid through))
    (try (loop [descriptors descriptors]
           (when (seq descriptors)
             (let [{:keys [events remaining]} (state/read-replay-page! sid descriptors)]
               (run! write! events)
               (recur remaining))))
         (catch clojure.lang.ExceptionInfo e
           (if (= ::state/replay-unavailable (:type (ex-data e)))
             (write! (replay-gap-frame sid through))
             (throw e))))))

(defn- raw-sse-body
  [sid cursor proxied? owner-pid gzip? client-id]
  (reify
    ring-protocols/StreamableResponseBody
    (write-body-to-stream [_ _ output-stream]
      (let [^OutputStream out (sse-stream output-stream gzip?)
            sub-id (str (random-uuid))
            queue (ArrayBlockingQueue. (int SSE_QUEUE_CAP))
            dead? (atom false)
            cleanup! #(state/unsubscribe! sid sub-id)
            close! (sse-closer out queue dead? cleanup!)
            write! #(write-sse! out (:bytes (sse/encode-frame (without-settled-picture %))))
            current? #(and (not @dead?) (state/session-exists? sid))]
        (track-sse! sub-id owner-pid client-id close!)
        (try (when proxied? (sse-proxy-pad! out gzip?))
             (when-not @dead?
               (if-let [plan (state/subscribe-replay! sid sub-id (sse-sink queue close!) cursor current?)]
                 (do (write-raw-replay! write! sid plan)
                     (pump-sse! out queue dead? write!))
                 (when-not @dead?
                   (write! (gateway-contract/stamp-session-event
                             {} sid (inc cursor) (util/now-ms) "session.deleted")))))
             (catch IOException _ nil)
             (finally (close!) (forget-stream! sub-id nil)))))))

(def ^:private stream-random (delay (java.security.SecureRandom.)))

(defn- new-stream-id
  []
  (let [bytes (byte-array 16)]
    (.nextBytes ^java.security.SecureRandom @stream-random bytes)
    (.encodeToString (.withoutPadding (java.util.Base64/getUrlEncoder)) bytes)))

(defn- watches?
  [{:keys [dead? watch-state client-id]} sid attach-id]
  (and (not @dead?)
       (or (nil? client-id) (contains? (:clients @instance/server-state) client-id))
       (or (nil? sid) (= attach-id (get-in @watch-state [:watches sid])))))

(defn- cancel-read!
  [reading match?]
  (when-let [[sid attach-id ^FutureTask task :as active] @reading]
    (when (and (match? sid attach-id) (compare-and-set! reading active nil))
      (.cancel task true))))

(defn- start-read!
  [^Semaphore permits ^FutureTask task]
  (try (Thread/startVirtualThread
         (fn []
           (try (.run task)
                ;; Cancellation can return before the read exits.
                (finally (.release permits)))))
       (catch Throwable t
         (.release permits)
         (throw t))))

(defn- materialize!
  "Wait for a read without letting cancelled workers exceed the stream limit."
  [{:keys [reading ^Semaphore permits] :as stream} sid attach-id f]
  (when (.tryAcquire permits)
    (let [task (FutureTask. ^Callable f)
          active [sid attach-id task]]
      (reset! reading active)
      (when-not (watches? stream sid attach-id) (.cancel task false))
      (try
        (start-read! permits task)
        (.get task (long (:materialize-ms attach/limits)) TimeUnit/MILLISECONDS)
        (catch CancellationException _ ::aborted)
        (catch TimeoutException _ nil)
        (catch ExecutionException _ nil)
        (finally
          (compare-and-set! reading active nil)
          (.cancel task true))))))

(defn- read-capture!
  "Send only range coordinates to the read worker, not a turn capture."
  [{:keys [^Semaphore permits] :as stream} sid attach-id {:keys [request epoch floor head]} project]
  (when (and (pos? (.availablePermits permits))
             (attach/replay-range? {"epoch" epoch "floor" floor "head" head} request))
    (let [after (get request "after")]
      (if (= after head) []
        (materialize! stream sid attach-id #(state/read-attach-range sid after head project))))))

(defn- invalidate-generation!
  [{:keys [reading ^ArrayBlockingQueue queue]} sid attach-id]
  (let [old? (fn [s id] (and (= sid s) (= attach-id id)))]
    (cancel-read! reading old?)
    (.removeIf queue (reify Predicate (test [_ item]
                                       (and (vector? item) (old? (nth item 0) (nth item 1))))))))

(defn- attach-sse-body
  [fleet? proxied? owner-pid gzip? transform client-id]
  (reify
    ring-protocols/StreamableResponseBody
    (write-body-to-stream [_ _ output-stream]
      (let [^OutputStream out (sse-stream output-stream gzip?)
            sub-id (str (random-uuid))
            stream-id (new-stream-id)
            epoch (:attach-epoch @instance/server-state)
            queue (ArrayBlockingQueue. (int SSE_QUEUE_CAP))
            dead? (atom false)
            reading (atom nil)
            permits (Semaphore. (int (:materialize-reads attach/limits)))
            watch-state (atom {:last-id 0 :watches {}})
            cleanup! (fn []
                       (when fleet? (state/unsubscribe-fleet! sub-id))
                       (doseq [sid (keys (:watches @watch-state))] (state/unsubscribe! sid sub-id)))
            close! (sse-closer out queue dead? cleanup!
                               (fn []
                                 (cancel-read! reading (constantly true))
                                 (.clear queue)
                                 (swap! instance/server-state #(when % (update % :attach-streams dissoc stream-id)))))
            offer! (fn [item]
                     (when-not @dead?
                       (if (.offer queue item)
                         (if @dead? (do (.remove queue item) false) true)
                         (do (close! true) false))))
            stream {:client-id client-id :watch-state watch-state :dead? dead? :reading reading :permits permits :queue queue
                    :control-lock (Object.) :sub-id sub-id :epoch epoch :offer! offer!}
            project (comp transform without-settled-picture)
            outbound (stream-outbound project)
            forms (volatile! {})
            write! (fn [[sid attach-id {:keys [event capture reference] :as item}]]
                     (when (watches? stream sid attach-id)
                       (let [data (cond capture (read-capture! stream sid attach-id capture project)
                                        reference (materialize! stream sid attach-id #(state/read-event-reference sid reference)))
                             item (cond-> (assoc item :forms @forms)
                                    capture (assoc :stored data)
                                    reference (assoc :event (or data reference)))]
                         (when (and (not= ::aborted data) (watches? stream sid attach-id))
                           (let [[bytes next-forms] (outbound item)]
                             (when (watches? stream sid attach-id)
                               (when bytes (write-sse! out bytes))
                               (vreset! forms next-forms)))
                           (when (and sid (= "session.deleted" (get event "type")))
                             (swap! watch-state
                                    #(if (= attach-id (get-in % [:watches sid]))
                                       (update % :watches dissoc sid) %))
                             (invalidate-generation! stream sid attach-id))))))]
        (track-sse! sub-id owner-pid client-id close! stream-id stream)
        (try (when (and fleet? (not @dead?))
               (state/subscribe-fleet! sub-id #(offer! [nil nil {:event (assoc % "scope" "fleet")}])))
             (when-not @dead?
               (when proxied? (sse-proxy-pad! out gzip?))
               (write! [nil nil {:event {"type" "stream.ready" "stream_id" stream-id "epoch" epoch
                                         "server_time_ms" (util/now-ms) "max_sessions" (:max-sessions attach/limits)}}])
               (pump-sse! out queue dead? write!))
             (catch IOException _ nil)
             (finally
               (close!)
               ;; Fleet registration can race with the closer on another thread.
               (when fleet? (state/unsubscribe-fleet! sub-id))
               (forget-stream! sub-id stream-id)))))))

(defn- session-detail-frame
  [sid attach-id]
  (when-let [session (state/soul sid)]
    (let [{:keys [tasks tasks-seq]} (task/at-publication-cursor sid #(state/current-seq sid))
          {:keys [agents team-clocks]} (state/subscription-team sid)]
      (cond-> {"type" "session.detail" "session_id" (str sid) "attach_id" attach-id
               "goal" (get session "goal") "tasks" (wire/->wire tasks) "tasks_seq" tasks-seq
               "agents" (wire/->wire (vec agents)) "team_clocks" (wire/->wire (vec team-clocks))}
        (get session "agent_name") (assoc "agent_name" (get session "agent_name"))))))

(defn- push-session-detail!
  [stream sid attach-id enqueue!]
  (Thread/startVirtualThread
    (fn []
      (try
        (when (watches? stream sid attach-id)
          (when-let [frame (session-detail-frame sid attach-id)]
            (when (state/session-exists? sid) (enqueue! frame))))
        (catch Exception _ nil)))))

(defn- attach-one!
  [{:keys [sub-id epoch offer! ^ArrayBlockingQueue queue] :as stream} {:strs [session_id attach_id] :as request}]
  (let [sid (parse-uuid session_id)
        current? #(watches? stream sid attach_id)
        enqueue! (fn [payload]
                   (when (current?)
                     (let [item [sid attach_id payload]]
                       (when (offer! item)
                         (if (current?) true (do (.remove queue item) false))))))
        event! (with-meta (fn [event]
                           (when (= "session.deleted" (get event "type"))
                             (invalidate-generation! stream sid attach_id))
                           (enqueue! (if-let [reference (::state/live-reference event)]
                                       {:reference reference} {:event event})))
                 {::state/attach-sse true})]
    (when (state/subscribe-attach! sid sub-id event! current? #(enqueue! {:capture %}) epoch request)
      (push-session-detail! stream sid attach_id event!)
      true)))

(defn- attach-plan
  [{:keys [watches last-id]} {:strs [attach detach]}]
  (let [detach (mapv parse-uuid detach)
        detached (into [] (filter (set (keys watches))) (distinct detach))
        ;; An idempotent retry does not remove a session from the watch set.
        initial {:watches (apply dissoc watches detach) :last-id last-id :detached detached :entries []}]
    (reduce (fn [{:keys [watches last-id] :as plan} {:strs [session_id attach_id] :as entry}]
              (let [sid (parse-uuid session_id)
                    entry (assoc entry "session_id" (str sid))]
                (cond
                  (= (get watches sid) attach_id) (update plan :entries conj [entry true])
                  (<= attach_id last-id) (reduced nil)
                  :else (-> plan
                            (assoc :last-id attach_id)
                            (assoc-in [:watches sid] attach_id)
                            (update :entries conj [entry false])))))
            initial attach)))

(defn- on-virtual-thread!
  "Run one ordered attach on its own virtual thread and return when registered."
  [f]
  (let [result (promise)]
    (Thread/startVirtualThread #(deliver result (try [(f)] (catch Throwable t [nil t]))))
    (let [[value error] @result]
      (if error (throw error) value))))

(defn- attach-control!
  [{:keys [watch-state control-lock sub-id offer!] :as stream} body]
  (locking control-lock
    (let [closed (http/error-response 404 :not-found "The stream is closed or unknown.")]
      (if-not (watches? stream nil nil)
        closed
        (if-let [{:keys [watches last-id detached entries]} (attach-plan @watch-state body)]
          (if (> (count watches) (:max-sessions attach/limits))
            (http/error-response 409 :conflict "The stream has too many sessions.")
            (let [[previous _] (swap-vals! watch-state #(-> % (assoc :last-id last-id)
                                                            (update :watches (fn [m] (apply dissoc m detached)))))
                  stop-watch! (fn [sid id]
                                (invalidate-generation! stream sid id)
                                (state/unsubscribe! sid sub-id))
                  forget! #(offer! [nil nil {:forget %}])]
              (doseq [sid detached]
                (stop-watch! sid (get-in previous [:watches sid]))
                (forget! sid))
              (let [seed {:attached [] :detached (mapv str detached) :missing []}
                    result (reduce
                             (fn [result [{:strs [session_id attach_id] :as entry} retry?]]
                               (let [sid (parse-uuid session_id)
                                     current? #(watches? stream sid attach_id)
                                     attached? (if retry?
                                                 (state/attachment-registered? sid sub-id current?)
                                                 (let [[before _] (swap-vals! watch-state assoc-in [:watches sid] attach_id)]
                                                   (when-let [old-id (get-in before [:watches sid])]
                                                     (stop-watch! sid old-id))
                                                   (on-virtual-thread! #(attach-one! stream entry))))]
                                 (if attached?
                                   (update result :attached conj (select-keys entry ["session_id" "attach_id"]))
                                   (do (swap! watch-state
                                              #(if (= attach_id (get-in % [:watches sid]))
                                                 (update % :watches dissoc sid) %))
                                       (stop-watch! sid attach_id)
                                       (forget! sid)
                                       (update result :missing conj session_id)))))
                             seed entries)]
                (if (watches? stream nil nil) (http/json-response result) closed))))
          (http/error-response 400 :bad-request "An attach id must be larger than the previous id."))))))

(defn- attach-body
  [request]
  (when-let [body (:body request)]
    (with-open [^InputStream in (io/input-stream body)]
      (let [limit (int (:control-body-bytes attach/limits))
            bytes (.readNBytes in (inc limit))]
        (if (> (alength bytes) limit)
          ::attach-body-too-large
          (wire/parse-json (String. bytes StandardCharsets/UTF_8)))))))

(defn- distinct-attach-sessions?
  [{:strs [attach detach]}]
  (let [a (mapv #(parse-uuid (get % "session_id")) attach)
        d (set (map parse-uuid detach))]
    (and (= (count a) (count (set a))) (not-any? d a))))

(defn- attach-control-handler
  [request]
  (let [stream (get-in @instance/server-state [:attach-streams (get-in request [:path-params :stream_id])])
        client-id (get-in request [:headers "x-vis-client-id"])]
    (cond
      (:vis.host/exchange request) (http/error-response 403 :permission-denied "A host cannot attach sessions.")
      (not (and stream (watches? stream nil nil) (or (nil? (:client-id stream)) (= client-id (:client-id stream)))))
      (http/error-response 404 :not-found "The stream is closed or unknown.")
      :else
      (let [body (try (attach-body request) (catch Exception _ nil))]
        (cond
          (= ::attach-body-too-large body)
          (http/error-response 413 :payload-too-large "The attachment request exceeds the control body limit.")
          (and (document/valid-json? "gateway" "attach_request" body) (distinct-attach-sessions? body))
          (attach-control! stream body)
          :else (http/error-response 400 :bad-request "The attachment request is not valid."))))))

(defn- topic-stream
  [request caller _]
  (let [pattern (http/query-str request "topic")
        scope (http/query-str request "scope")
        source (sdk-api/bus-caller caller (http/query-str request "session"))
        {:keys [pattern-max-chars] pattern-re :pattern} gateway-contract/bus-limits
        gzip? (sse-gzip? request)]
    (when-not (and pattern (<= (count pattern) (long pattern-max-chars)) (re-matches pattern-re pattern)
                   (or (nil? scope) (contains? gateway-contract/bus-scopes scope))
                   (or (not= scope "session") (:session source)))
      (sdk-api/refuse! 400 :invalid-request))
    {:status 200
     :headers (sse-encoding-headers gzip?)
     :body (reify ring-protocols/StreamableResponseBody
             (write-body-to-stream [_ _ output-stream]
               (let [^OutputStream out (sse-stream output-stream gzip?)
                     queue (ArrayBlockingQueue. (int SSE_QUEUE_CAP))
                     dead? (atom false)
                     close! (sse-closer out queue dead? (constantly nil))
                     sub (bus/subscribe! (assoc source :scope scope) pattern (sse-sink queue close!))]
                 (try
                   (.write out (.getBytes ": ready\n\n" StandardCharsets/UTF_8))
                   (.flush out)
                   (pump-sse! out queue dead? #(write-sse! out (sse/encode-signal-frame (sdk-api/signal-json %))))
                   (catch IOException _ nil)
                   (finally (bus/unsubscribe! (:owner source) sub) (close!))))))}))

(def ^:private topic-events-handler (sdk-api/with-caller nil topic-stream))

(defn- proxied-sse?
  [request]
  (boolean (some #(get-in request [:headers %]) ["cf-ray" "cf-connecting-ip" "x-forwarded-for" "via"])))

(defn- raw-events-handler
  [request]
  (let [params (:query-params request)
        client-id (get-in request [:headers "x-vis-client-id"])
        gzip? (sse-gzip? request)]
    (cond
      (contains? params "topic") (topic-events-handler request)
      (:vis.host/exchange request) (http/error-response 403 :permission-denied "The host needs a topic")
      (or (contains? params "scope") (contains? params "session")
          (not (contains? #{nil "full"} (get params "replay"))))
      (http/error-response 400 :bad-request "Only one raw session stream is supported.")
      :else
      (if-let [[sid cursor] (raw-cursor request)]
        {:status 200 :headers (sse-encoding-headers gzip?)
         :body (raw-sse-body sid cursor (proxied-sse? request) (request-client-pid request) gzip? client-id)}
        (http/error-response 400 :bad-request "Supply one session id and a nonnegative cursor.")))))

(defn- attach-stream-handler
  [request]
  (let [gzip? (sse-gzip? request)
        fleet (get-in request [:query-params "fleet"])]
    (cond
      (:vis.host/exchange request) (http/error-response 403 :permission-denied "A host cannot attach sessions.")
      (not (contains? #{nil "true" "false"} fleet))
      (http/error-response 400 :bad-request "The fleet parameter must be true or false.")
      :else
      {:status 200 :headers (sse-encoding-headers gzip?)
       :body (attach-sse-body (= fleet "true") (proxied-sse? request) (request-client-pid request)
                             gzip? (app-frames request) (get-in request [:headers "x-vis-client-id"]))})))

;; /metrics (§6.5)

(defn- prometheus-text
  [snapshot]
  (let [series
        [[:turns-total "vis_turns_total" "counter"]
         [:turns-failed "vis_turns_failed_total" "counter"]
         [:cost-total "vis_turn_cost_usd_total" "counter"]
         [:duration-ms-total "vis_turn_duration_ms_total" "counter"]
         [:sessions-tracked "vis_sessions_tracked" "gauge"]
         [:turns-running "vis_turns_running" "gauge"]
         [:turns-executing "vis_turns_executing" "gauge"]
         [:turns-waiting "vis_turns_waiting" "gauge"] [:turns-queued "vis_turns_queued" "gauge"]
         [:turn-concurrency-limit "vis_turn_concurrency_limit" "gauge"]
         [:replay-events-retained "vis_replay_events_retained" "gauge"]
         [:env-cache-size "vis_env_cache_size" "gauge"]
         [:env-memory-pressure "vis_env_memory_pressure" "gauge"]
         [:jvm-heap-used-bytes "vis_jvm_heap_used_bytes" "gauge"]
         [:process-rss-bytes "vis_process_rss_bytes" "gauge"]
         [:jvm-heap-committed-bytes "vis_jvm_heap_committed_bytes" "gauge"]
         [:jvm-heap-max-bytes "vis_jvm_heap_max_bytes" "gauge"]
         [:jvm-gc-count-total "vis_jvm_gc_count_total" "counter"]
         [:jvm-gc-time-ms-total "vis_jvm_gc_time_ms_total" "counter"]
         [:jvm-thread-count "vis_jvm_thread_count" "gauge"]
         [:gateway-client-leases "vis_gateway_client_leases" "gauge"]
         [:gateway-sse-clients "vis_gateway_sse_clients" "gauge"]
         [:gateway-client-registrations-total "vis_gateway_client_registrations_total" "counter"]
         [:gateway-client-releases-total "vis_gateway_client_releases_total" "counter"]
         [:gateway-client-replacements-total "vis_gateway_client_replacements_total" "counter"]
         [:gateway-client-leases-reaped-total "vis_gateway_client_leases_reaped_total" "counter"]]]
    (str "# TYPE vis_turn_tokens_total counter\n"
         "vis_turn_tokens_total{kind=\"input\"} "
         (get snapshot :tokens-input 0)
         "\n"
         "vis_turn_tokens_total{kind=\"output\"} " (get snapshot :tokens-output 0)
         "\n" (apply str
                (map
                  (fn [[k metric-name metric-type]]
                    (let [value (get snapshot k 0)
                          value (if (boolean? value) (if value 1 0) value)]

                      (str "# TYPE " metric-name " " metric-type "\n" metric-name " " value "\n")))
                  series)))))

(defn- metrics-handler
  [request]
  (let [snapshot (merge (state/metrics-snapshot) (gateway-client-metrics))]
    (if (str/includes? (str (get-in request [:headers "accept"])) "application/json")
      (http/json-response snapshot)
      {:status 200
       :headers {"Content-Type" "text/plain; version=0.0.4"}
       :body (prometheus-text snapshot)})))

;; Route handlers (§5-§6)

(def ^:private openapi-answer
  ;; The document is a pure function of the built-in contract, so it is rendered
  ;; once per image: identical bytes for every caller, and a validator that can be
  ;; compared without hashing the body again.
  (delay (let [body (wire/json-str (openapi-contract/document))]
           {:body body :etag (str "\"" (subs (util/sha256-hex body) 0 32) "\"")})))

(defn- openapi-handler
  "GET /openapi.json — the built-in HTTP surface as an OpenAPI 3.1 document.

   Public, like `/docs`: generating a client against a gateway is what a caller
   does BEFORE it holds a token, and the document states only what the contract
   already publishes. Routes contributed by an extension are absent by design."
  [request]
  (let [{:keys [body etag]} @openapi-answer]
    (if (= etag (get-in request [:headers "if-none-match"]))
      {:status 304 :headers {"ETag" etag "Cache-Control" "no-cache"}}
      {:status 200
       :headers {"Content-Type" "application/json" "ETag" etag "Cache-Control" "no-cache"}
       :body body})))

(defn- health-handler
  [request]
  ;; `/healthz` is also the recovery rendezvous for a client that still knows
  ;; the stable token but found the registry missing. The orphan-retirement probe
  ;; suppresses that repair long enough to make its authenticated stop decision.
  (when-not (= "true" (get-in request [:headers "x-vis-suppress-registry-recovery"]))
    (ensure-self-registered!))
  (let [{:keys [token]}
        @instance/server-state

        supplied
        (get-in request [:headers "x-vis-gateway-secret"])

        status
        (status-map)]

    (if (and (:starting? @instance/server-state) (= "/readyz" (:uri request)))
      (http/error-response 503 :gateway-starting "The gateway is starting.")
      (http/json-response (assoc status :status "ok" :secret_match (= token supplied))))))

(defn- touch-client-lease!
  "Record that the client holding `client-id` was seen NOW.

   Refreshes an EXISTING lease only: a reaped or invented id never creates one, so
   the lease map stays exactly as big as `POST /v1/clients` made it. Writes at most
   once per `CLIENT_LEASE_TOUCH_MS`, so a busy client costs one map lookup per
   request and no `swap!` at all."
  [client-id now]
  (when (seq (str client-id))
    (let [lease (get-in @instance/server-state [:clients client-id])]
      (when (and lease
                 (or (some? (:pid lease))
                     (<= (- (long now) (long (or (:last-seen-at lease) (:connected-at lease) 0)))
                         (long instance/CLIENT_LEASE_TTL_MS)))
                 (> (- (long now) (long (or (:last-seen-at lease) (:connected-at lease) 0)))
                    (long CLIENT_LEASE_TOUCH_MS)))
        (swap! instance/server-state (fn [current]
                                       (if (contains? (:clients current) client-id)
                                         (assoc-in current [:clients client-id :last-seen-at] now)
                                         current)))))))

(defn- register-client-lease
  "Insert one opaque client lease while enforcing the process invariant: at
   most one lease per non-nil pid. Returns replacement count for observability."
  [clients client-id {:keys [pid] :as lease}]
  (if (nil? pid)
    {:clients (assoc clients client-id lease) :replaced 0}
    (let [stale-ids (persistent! (reduce-kv
                                   (fn [ids existing-id existing]
                                     (if (= pid (:pid existing)) (conj! ids existing-id) ids))
                                   (transient [])
                                   clients))]
      {:clients (assoc (reduce dissoc clients stale-ids) client-id lease)
       :replaced (count stale-ids)})))

(defn- register-client!
  [pid kind owner]
  (let [client-id
        (str (java.util.UUID/randomUUID))

        lease
        (let [now (util/now-ms)]
          (cond-> {:pid pid :kind kind :connected-at now :last-seen-at now}
            owner (assoc :name owner)))

        [before after]
        (swap-vals! instance/server-state
                    (fn [st]
                      (let [{:keys [clients replaced]} (register-client-lease (:clients st) client-id lease)]
                        (-> st
                            (assoc :saw-client? true :clients clients)
                            (update :client-registrations-total (fnil inc 0))
                            (update :client-replacements-total (fnil + 0) replaced)))))
        stale (remove #(contains? (:clients after) %) (keys (:clients before)))
        replaced (count stale)
        replacement-total (:client-replacements-total after)]
    (doseq [id stale] (release-sdk-client! id))
    (when (and (pos? replaced)
               (or (= 1 replacement-total) (zero? (long (mod replacement-total 100)))))
      (log-client-lease-warning! :client-lease-replaced
                                 {:replaced replaced
                                  :replacements-total replacement-total
                                  :leases (count (:clients after))}))
    (let [status (status-map)]
      (http/json-response (cond-> {:client_id client-id :status status}
                            (not (:starting? @instance/server-state))
                            (assoc :extensions (extension-startup-status)))))))

(defn- client-register-handler
  [request]
  (let [{:strs [pid kind name]} (http/body-json request)
        token (:token @instance/server-state)]
    (cond
      (nil? name) (register-client! pid kind nil)
      (not (and (string? name) (re-matches #"[A-Za-z0-9][A-Za-z0-9._-]{0,127}" name)))
      (http/error-response 400 :invalid-request "Invalid SDK owner name")
      (or (:vis.stdio/owned request)
          (and (seq token)
               (or (util/constant-time=? (str "Bearer " token)
                                         (get-in request [:headers "authorization"]))
                   (util/constant-time=? token (get-in request [:headers "x-vis-gateway-secret"])))))
      (register-client! pid kind name)
      :else (http/error-response 403 :permission-denied "A named SDK client needs the gateway token"))))

(defn- client-release-handler
  [request]
  (let [client-id (get-in request [:path-params :cid])]
    (swap! instance/server-state (fn [st]
                                   (if (contains? (:clients st) client-id)
                                     (-> st
                                         (update :clients dissoc client-id)
                                         (update :client-releases-total (fnil inc 0)))
                                     st)))
    (client-extensions/detach-owner! client-id)
    (release-sdk-client! client-id)
    ;; Re-arm the lifecycle before judging it: the reaper is what evaluates refcount
    ;; shutdown, and a daemon whose reaper died must not become immortal just
    ;; because the sweep that would have noticed is gone.
    (ensure-idle-reaper!)
    (maybe-stop-when-idle!)
    (http/json-response {:released true :status (status-map)})))

(defn- status-handler
  [_]
  ;; Same belt as the release path: whoever is asking whether this daemon is idle
  ;; (`vis-agent gateway stop --if-idle`, the TUI, a health probe) also revives a
  ;; reaper that died, so the answer describes a daemon that can still act on it.
  (let [status (status-map)]
    (if (:starting? @instance/server-state)
      (http/json-response status)
      (do (ensure-idle-reaper!)
          (http/json-response (assoc status :extensions (extension-startup-status)))))))

(defn- stop-handler
  "POST /v1/admin/stop. Logs WHO asked and what it costs BEFORE stopping: this
   path and the JVM shutdown hook were previously indistinguishable in the log,
   which made every unexplained daemon death (`gateway: draining before stop N
   turn(s) running`) unattributable."
  [request]
  (tel/log! :warn
            ["gateway: /v1/admin/stop requested by" (or (:remote-addr request) "?")
             (str "ua=" (or (get-in request [:headers "user-agent"]) "?")) "-" (running-turn-count)
             "turn(s) running"])
  (future (try (Thread/sleep 25)
               (stop!)
               (catch Throwable t
                 (tel/log! :warn ["gateway: explicit stop failed" (ex-message t)]))))
  (http/json-response {:stopping true :status (status-map)}))

(defn- drain-handler
  "POST /v1/admin/drain. Park the running turns and hold new turns for the next
   gateway, then answer. Call it before a planned stop or replacement, then stop
   this gateway. Optional body: `timeout_ms` for the clean phase, `grace_ms` after
   the forced stop. Blocks for at most their sum."
  [request]
  (let [{:strs [timeout_ms grace_ms]}
        (or (http/body-json request) {})

        valid?
        (fn [v]
          (or (nil? v) (and (integer? v) (<= 0 (long v) 3600000))))]

    (if-not (and (valid? timeout_ms) (valid? grace_ms))
      (http/error-response 400
                           :bad-request
                           "timeout_ms and grace_ms must be integers from 0 to 3600000")
      (do (tel/log! :warn
                    ["gateway: /v1/admin/drain requested by" (or (:remote-addr request) "?") "-"
                     (running-turn-count) "turn(s) running"])
          (http/json-response (state/drain! (cond-> {}
                                              timeout_ms
                                              (assoc :timeout-ms timeout_ms)

                                              grace_ms
                                              (assoc :grace-ms grace_ms))))))))

(defn- seq-handler
  [request]
  (if-let [sid (http/path-sid request)]
    (http/json-response {:seq (state/current-seq sid)})
    (http/session-404 (get-in request [:path-params :sid]))))

(defn- task-events-page [sid cursor]
  (if-let [{:keys [events cursor]} (state/task-events-since sid cursor)]
    {:events events :cursor cursor}
    (let [{:keys [tasks tasks-seq]}
          (task/at-publication-cursor sid #(state/current-seq sid))
          baseline (gateway-contract/subscription-ready-event
                     {:session-id sid :cursor tasks-seq :is-live (some? (state/current-turn-id sid))
                      :server-time-ms (util/now-ms)})]
      {:events [(assoc baseline "tasks" (wire/->wire tasks) "tasks_seq" tasks-seq)]
       :cursor tasks-seq})))

(defn- events-since-handler
  [request]
  (if-let [sid (http/path-sid request)]
    (let [cursor (sse-cursor request)
          tasks? (= "true" (http/query-str request "tasks"))]
      (cond
        (or (contains? (:query-params request) "snapshot")
            (and (not tasks?) (or (neg? cursor)
                                  (not (contains? #{nil "full"} (http/query-str request "replay"))))))
        (http/error-response 400 :bad-request "The replay parameters are not valid.")
        (not (state/session-exists? sid)) (http/session-404 sid)
        tasks? (http/json-response (task-events-page sid cursor))
        :else (let [{:keys [events cursor]} (state/events-page sid cursor)]
                (http/canonical-json-response {"events" events "cursor" cursor}))))
    (http/session-404 (get-in request [:path-params :sid]))))

;; Router and middleware

;; Pull declarative HTTP route contributions from `:gateway.slot/http-routes` whenever
;; the handler fingerprint changes; extensions never mutate the server. Embedded callers
;; may use `register-routes!`. Contributions define routes plus optional prefix, open URI
;; sets, custom auth/error handlers, form parsing and shutdown callback.
(defonce ^:private route-contributions (atom {}))

(defonce ^:private imperative-version (atom 0))

(declare ^:private rebuild-app!)

(defn register-routes!
  "Imperative escape hatch: register (or replace, by `id`) a route
   contribution from an embedded/REPL caller. Extensions should prefer
   the declarative `:gateway.slot/http-routes` channel-contribution slot
   — the gateway pulls it with no registration call at all."
  [id contribution]
  (swap! route-contributions assoc id contribution)
  (swap! imperative-version inc)
  (rebuild-app!)
  id)

(defn deregister-routes!
  [id]
  (swap! route-contributions dissoc id)
  (swap! imperative-version inc)
  (rebuild-app!)
  nil)

(defn- declared-contributions
  "Whiteboard pull: resolve every registered extension's
   `:gateway.slot/http-routes` entries by calling each entry's 0-arg
   `:fn`. A throwing contribution is dropped, never fatal."
  []
  (keep (fn [{:keys [id] f :fn}]
          (try (f)
               (catch Throwable t
                 (tel/log! :error ["gateway: http-routes contribution threw" id (ex-message t)])
                 nil)))
        (extension/channel-contributions-for :gateway :gateway.slot/http-routes)))

(defn- contributions [] (concat (declared-contributions) (vals @route-contributions)))

(defn- stop-route-contributions!
  [contribs]
  (doseq [{:keys [stop-fn]} contribs]
    (when stop-fn
      (try (stop-fn)
           (catch Throwable t
             (tel/log! :warn ["gateway: route contribution stop failed" (ex-message t)])))))
  nil)

(defn- routes-fingerprint
  "Cheap identity of the current contribution set: declared slot entry
   ids + each contribution's `:rev` (contributions stamp it with their
   namespace load time, so a REPL/watcher `:reload` that adds ROUTES
   remounts the table — handler vars are live, the route table is not)
   + the imperative registry version. Compared per request to mount
   late arrivals without restarting the server."
  []
  [(mapv (fn [{:keys [id] f :fn}]
           [id (try (:rev (f)) (catch Throwable _ nil))])
         (extension/channel-contributions-for :gateway :gateway.slot/http-routes))
   @imperative-version])

(defn auth-required?
  "True when this gateway instance demands the bearer token. OFF by
   default on a loopback bind (a localhost single-user daemon — the
   token dance is pure friction there); ALWAYS on for a non-loopback
   bind; `--require-token` forces it on loopback too."
  []
  (boolean (:require-token? @instance/server-state)))

(def ^:private public-paths
  "Exact built-in paths that do not require a gateway token."
  (into #{}
        (keep (fn [{:keys [path audience]}]
                (when (and (= :public audience) (not (re-find #"[:*]" path))) path)))
        gateway-contract/route-table))

(def ^:private public-operations
  "Open methods on paths that otherwise require a gateway token."
  (into #{}
        (keep (fn [[key declaration]]
                (when (= "public" (get declaration "security")) key)))
        gateway-contract/route-operations))

(defn- wrap-auth
  "Token gate (§3). Skipped entirely when [[auth-required?]] is false
   (loopback default). When on: the API sends `Authorization: Bearer`;
   contributions may add carriers of the SAME secret (e.g. the web
   channel's HttpOnly cookie) via :request-authed-fn, declare
   :open-uris, and shape their own unauthorized response for uris under
   their :prefix. `contribs` is the realized contribution vector baked
   in at handler-build time. A request from [[host-exchange]] skips the gate:
   it never comes from the network, and its door authorizes it."
  [handler ^String token contribs]
  (let [expected (str "Bearer " token)]
    (fn [request]
      (if (or (not (auth-required?))
              (:vis.host/exchange request)
              (voice-api/authenticated? request))
        (handler request)
        (let [uri (str (:uri request))
              open? (or (contains? public-paths uri)
                        ;; The embedded docs site is public content (the vis.dev
                        ;; pages) — viewable on the tunnel without the token.
                        (str/starts-with? uri "/docs/")
                        ;; A webhook sender cannot hold the gateway token. The
                        ;; automation's own webhook secret authenticates it.
                        (str/starts-with? uri "/v1/hooks/")
                        (contains? public-operations [(:request-method request) uri])
                        ;; A media element cannot send the token. The signed ticket
                        ;; of the file preview authorizes it, and the handler checks it.
                        (fs-api/content-ticket-request? request)
                        (some #(contains? (or (:open-uris %) #{}) uri) contribs))
              authed? (or (util/constant-time=? expected
                                                (some-> (get-in request [:headers "authorization"])
                                                        str/trim))
                          ;; The internal same-machine client (TUI/CLI) carries the
                          ;; SAME secret in X-Vis-Gateway-Secret (read from the on-disk
                          ;; registry) — the header it already sends on the /healthz
                          ;; probe. Accept it so a token-gated gateway (any non-loopback
                          ;; bind like --host 0.0.0.0) doesn't 401 its own local clients.
                          (util/constant-time=? (str token)
                                                (some-> (get-in request
                                                                [:headers "x-vis-gateway-secret"])
                                                        str/trim))
                          (some (fn [{:keys [request-authed-fn]}]
                                  (when request-authed-fn (request-authed-fn request token)))
                                contribs))]

          (if (or open? authed?)
            (handler request)
            (or (some (fn [{:keys [prefix on-unauthorized]}]
                        (when (and prefix on-unauthorized (str/starts-with? uri prefix))
                          (on-unauthorized request)))
                      contribs)
                (http/error-response 401 :unauthorized "missing or invalid bearer token"))))))))

(def ^:private protocol-open-uris
  "Paths that answer EVEN an unsupported client. They are HOW a peer learns the
   gateway's protocol and reads the mismatch verdict, so refusing them would
   leave an old client with nothing but an opaque failure."
  (into #{}
        (keep (fn [[[_ path] declaration]]
                (when (and (get declaration "protocol_exempt") (not (re-find #"[:*]" path))) path)))
        gateway-contract/route-operations))

(defn- wrap-protocol
  "Wire-protocol gate (§3). API clients must advertise a compatible version.
   A contributed browser route may name exact `:protocol-open-uris` because native
   navigation and EventSource cannot attach API protocol headers."
  [handler contribs]
  (fn [request]
    (let [uri
          (str (:uri request))

          browser-uri?
          (some #(contains? (or (:protocol-open-uris %) #{}) uri) contribs)]

      (if (or (contains? protocol-open-uris uri)
              (voice-api/media-upgrade? request)
              (str/starts-with? uri "/docs")
              (str/starts-with? uri "/v1/hooks/")
              ;; A media element cannot send the protocol headers either.
              (fs-api/content-ticket-request? request)
              browser-uri?)
        (handler request)
        (let [v (protocol/gateway-verdict request)]
          (if (:is-compatible v)
            (handler request)
            (let [{:keys [title summary remedy]} (protocol/explain v)]
              (http/json-response 426
                                  {:error {:type "incompatible_protocol"
                                           :is_public true
                                           :message (str title " — " summary)
                                           :title title
                                           :remedy remedy}
                                   :protocol (protocol/handshake)
                                   :compatibility v}))))))))

(defn- request-log-uri
  [request]
  (let [uri (:uri request)]
    (if (str/starts-with? (str uri) "/v1/attach/") "/v1/attach/:stream_id" uri)))

(defn- wrap-errors
  [handler]
  (fn [request]
    (try (handler request)
         (catch Throwable t
           ;; A native image gives a NullPointerException no message: log the class,
           ;; the cause chain and a bounded stack, or the next one is not diagnosable.
           (tel/log! {:level :error :id ::unhandled-request
                      :data (assoc (loop-errors/format-exception-short t)
                              :method (:request-method request) :uri (request-log-uri request))}
                     ["gateway: unhandled request error" (request-log-uri request) (.getName (class t)) (ex-message t)])
           ;; "No AI provider is usable" keeps its TYPE on the wire. Flattened into
           ;; :engine-error no caller could tell the most likely first-run state
           ;; from a real crash, so `vis-agent tui` printed a stack trace instead
           ;; of opening the provider manager. Answer with the ORIGINAL message —
           ;; whatever wrapped it on the way here says something generic.
           (if-let [no-provider (config/no-provider-ex t)]
             (http/error-response 503
                                  config/no-provider-error-type
                                  (or (ex-message no-provider) "No AI provider is configured yet."))
             (http/error-response 500 :engine-error (or (ex-message t) "internal error")))))))

(def ^:private slow-request-ms
  "Handler time at or above which a gateway request is logged as slow."
  250)

(defn- response-chars
  "Size of a response body that is already in memory, or nil for a streamed body."
  [body]
  (cond (string? body) (.length ^String body)
        (bytes? body) (alength ^bytes body)
        :else nil))

(defn- wrap-timing
  "Log each request whose handler takes [[slow-request-ms]] or more. A streamed
   body counts only until the handler returns it, so an open event stream is cheap.
   The handler reads the request body, so `:request-bytes` tells a slow upload from a
   slow handler. A gzip request body has no length."
  [handler]
  (fn [request]
    (let [start
          (System/nanoTime)

          response
          (handler request)

          ms
          (/ (double (- (System/nanoTime) start)) 1e6)]

      (when (>= ms (double slow-request-ms))
        (tel/log! {:level :warn
                   :id ::slow-request
                   :data {:method (:request-method request)
                          :uri (request-log-uri request)
                          :status (:status response)
                          :ms (Math/round ms)
                          :request-bytes (some-> (get-in request [:headers "content-length"])
                                                 parse-long)
                          :body-chars (response-chars (:body response))}}
                  "slow gateway request"))
      response)))

(def ^:private cors-allow-methods "GET, POST, PUT, PATCH, DELETE, OPTIONS")

(defn- cors-headers
  "CORS headers for a cross-origin browser request. The bearer token is the
   real authorization gate (§3); CORS only tells the browser the response is
   readable. We echo the request Origin — so `Access-Control-Allow-Credentials`
   is legal for cookie-bearing browser clients — and fall back to `*` for callers
   that send no Origin (curl, native clients)."
  [request]
  (let [origin
        (get-in request [:headers "origin"])

        req-headers
        (get-in request [:headers "access-control-request-headers"])]

    (cond-> {"Access-Control-Allow-Methods" cors-allow-methods
             "Access-Control-Allow-Headers" (or req-headers
                                                "Authorization, Content-Type, X-Vis-Gateway-Secret")
             ;; Without this a browser fetch can read the BODY but not the `ETag`
             ;; header, so the app could never send `If-None-Match` and every session
             ;; list poll would re-download the whole fleet. `Accept-Encoding` tells the
             ;; app that the gateway inflates a gzip request body ([[wrap-request-codings]]).
             "Access-Control-Expose-Headers" "ETag, Accept-Encoding"
             "Access-Control-Max-Age" "600"
             "Vary" "Origin"}
      origin
      (assoc "Access-Control-Allow-Origin"
        origin "Access-Control-Allow-Credentials"
        "true")

      (not origin)
      (assoc "Access-Control-Allow-Origin" "*"))))

(def ^:private GZIP_INFLATE_BUFFER_BYTES
  "The buffer that inflates a gzip request body (8 KiB)."
  8192)

(def ^:private INFLATED_BODY_MAX_BYTES
  "The most bytes that a gzip request body can inflate to (64 MiB). A plain body costs
   its sender each byte; a gzip body of 2 MB can inflate to 2 GB. A larger body must
   come without a coding."
  (* 64 1024 1024))

(defn- inflating-body
  "A stream of the plain bytes of the gzip body `in`. It inflates while the handler
   reads, so a request that a gate refuses inflates nothing. An empty body stays
   empty. For a body that is not complete, valid gzip, or that inflates above `limit`
   bytes, it puts `[status type message]` into `refusal` and throws: the handler
   stops and [[wrap-request-codings]] answers."
  ^InputStream [^InputStream in ^long limit refusal]
  (let [wire
        (PushbackInputStream. in 1)

        source
        (delay (let [first-byte (.read wire)]
                 (when-not (neg? first-byte)
                   (.unread wire (int first-byte))
                   (GZIPInputStream. wire (int GZIP_INFLATE_BUFFER_BYTES)))))

        total
        (volatile! 0)

        refuse!
        (fn [answer ^Throwable cause]
          (reset! refusal answer)
          (throw (IOException. ^String (peek answer) cause)))

        read-some
        (fn [^bytes buffer ^long off ^long len]
          (let [n (try (if-let [^InputStream plain @source]
                         (.read plain buffer (int off) (int len))
                         -1)
                       (catch ZipException e
                         (refuse! [400 :invalid-request "The request body is not valid gzip."] e))
                       (catch EOFException e
                         (refuse! [400 :invalid-request "The gzip request body is not complete."]
                                  e)))]
            (when (and (pos? (long n)) (> (long (vswap! total + (long n))) limit))
              (refuse! [413 :payload-too-large
                        (str "The gzip request body inflates above "
                             limit
                             " bytes. Send it without Content-Encoding.")]
                       nil))
            n))]

    (proxy [InputStream] []
      (read
        ([]
         (let [one (byte-array 1)]
           (if (neg? (long (read-some one 0 1))) -1 (bit-and (long (aget one 0)) 0xff))))
        ([buffer] (read-some buffer 0 (alength ^bytes buffer)))
        ([buffer off len] (read-some buffer off len)))
      (close [] (.close wire)))))

(defn- wrap-request-codings
  "The one reader of the `Content-Encoding` of a request. A gzip body reaches the
   handler as plain bytes ([[inflating-body]]), without a length, because the length
   on the wire is not the length of the body. Any other coding is a 415, so a handler
   never stores or parses bytes that it cannot read. A reader of the body refuses it
   through the one `::http/refusal` atom of the request: that answer wins, also when
   the handler catches the error of the reader. Each answer says
   `Accept-Encoding: gzip`: a client that does not see this header sends plain
   bodies, so it also works with a gateway that cannot inflate. A refusal leaves
   bytes of the body unread, so the server can close the connection after the
   answer: a refusal says `Connection: close`, and a client does not send its next
   request on that connection."
  [handler]
  (fn [request]
    (let [coding
          (some-> (get-in request [:headers "content-encoding"])
                  str/trim
                  str/lower-case)

          refusal
          (atom nil)

          refused
          #(assoc-in % [:headers "Connection"] "close")

          answer
          (fn [request]
            (let [response (try (handler (assoc request ::http/refusal refusal))
                                ;; a handler that does not catch the refusal still gets its answer
                                (catch Throwable t (when-not @refusal (throw t))))]
              (if-let [[status type message] @refusal]
                (refused (http/error-response status type message))
                response)))

          response
          (cond (or (str/blank? coding) (= "identity" coding)) (answer request)
                (= "gzip" coding)
                (answer (-> request
                            (update :headers dissoc "content-encoding" "content-length")
                            (update :body
                                    #(some-> %
                                             (inflating-body INFLATED_BODY_MAX_BYTES refusal)))))
                :else (refused (http/error-response
                                 415
                                 :unsupported-content-encoding
                                 (str "The gateway reads a request body as gzip or without a coding, not as "
                                      coding
                                      "."))))]

      (some-> response
              (assoc-in [:headers "Accept-Encoding"] "gzip")))))

(defn- wrap-cors
  "Outermost middleware. A cross-origin browser client (the Companion web/mobile
   app hitting a Tailscale/cloudflared gateway URL) sends a CORS preflight
   `OPTIONS` carrying NO Authorization header; answer it here with 204 + CORS
   headers BEFORE [[wrap-auth]] can 401 it, and stamp the same headers on every
   real response so the browser may read it. CORS is not auth — the bearer token
   remains the sole authorization check."
  [handler]
  (fn [request]
    (if (= :options (:request-method request))
      {:status 204 :headers (cors-headers request) :body ""}
      (let [response (handler request)]
        (some-> response
                (update :headers merge (cors-headers request)))))))

(defn- docs-handler
  "Serve the embedded docs site from `resources/vis-docs/*.md`. [[docs/handle]] owns
   `/docs`, `/docs/<slug>` and `/docs/assets/**` and re-reads the markdown on every
   request, so an edited doc shows on a browser refresh without a gateway restart. A
   docs path it does not own is a 404."
  [request]
  (or (docs/handle request) (http/error-response 404 :not-found "no such doc")))

(def ^:private server-handlers
  "Handlers for the routes this namespace owns: health, metrics, docs, OpenAPI,
   administration, client leases and event streams, keyed by the gateway contract's
   `[method path]`."
  {[:get "/healthz"] health-handler
   [:get "/readyz"] health-handler
   [:get "/openapi.json"] openapi-handler
   [:get "/metrics"] metrics-handler
   [:get "/v1/events"] raw-events-handler
   [:get "/v1/attach"] attach-stream-handler
   [:post "/v1/attach/:stream_id"] attach-control-handler
   [:post "/v1/clients"] client-register-handler
   [:delete "/v1/clients/:cid"] client-release-handler
   [:get "/v1/admin/status"] status-handler
   [:post "/v1/admin/stop"] stop-handler
   [:post "/v1/admin/drain"] drain-handler
   [:get "/v1/sessions/:sid/events-since"] events-since-handler
   [:get "/v1/sessions/:sid/seq"] seq-handler
   [:get "/docs"] docs-handler
   [:get "/docs/*path"] docs-handler})

(def ^:private route-handlers
  "Every handler map the built-in router binds. Each operation in
   [[gateway-contract/route-table]] belongs to exactly one of them."
  [server-handlers council-api/handlers automations-api/handlers
   decisions-api/handlers devices-api/handlers fs-api/handlers mcp-api/handlers
   projects-api/handlers providers-api/handlers proxy-api/handlers sessions-api/handlers
   sdk-api/handlers sdk-fs-api/handlers settings-api/handlers speech-api/handlers voice-api/handlers tasks-api/handlers transcripts-api/handlers
   turns-api/handlers views-api/handlers web/handlers])

(defn- route-precedence
  "Sort key for a route path. At the first segment where two paths differ, a fixed
   segment sorts before a path parameter and a parameter before a catch-all. Reitit
   matches conflicting routes in order, so `/v1/projects/overview` is tried before
   `/v1/projects/:pid` and only a real project id reaches the parameter route."
  [path]
  (str/join "/"
            (map (fn [segment]
                   (case (first segment)
                     \:
                     "1"

                     \*
                     "2"

                     (str "0" segment)))
                 (str/split path #"/"))))

(defn- path-shape
  "`path` without its parameter names. Routes of the same shape match the same
   requests, so no order can tell them apart."
  [path]
  (str/replace path #"/([:*])[^/]+" "/$1"))

(defn- route-conflicts!
  "Reitit `:conflicts` handler. Built-in routes are ordered by [[route-precedence]], so
   a conflict between two built-in routes of different shape is resolved by that
   order. Any other conflict, including one involving a contributed route, fails the
   router build as it does by default."
  [conflicts]
  (let [built-in
        (into #{} (map :path) gateway-contract/route-table)

        ordered?
        (fn [path other]
          (and (built-in path) (built-in other) (not= (path-shape path) (path-shape other))))

        unresolved
        (into {}
              (keep (fn [[[path :as route] others]]
                      (when-let [left (not-empty (into #{}
                                                       (remove (fn [[other]]
                                                                 (ordered? path other)))
                                                       others))]
                        [route left])))
              conflicts)]

    (when (seq unresolved) (reitit-exception/fail! :path-conflicts unresolved))))

(defn- built-in-routes
  "Reitit route data for every operation in [[gateway-contract/route-table]], bound to
   its handler from `handler-maps` and ordered by [[route-precedence]]. Throws when the
   maps repeat an operation, leave one unbound or serve one the contract does not
   declare, so the router cannot drift from the contract."
  [handler-maps]
  (let [handlers
        (apply merge handler-maps)

        declared
        (gateway-contract/route-methods)

        repeated
        (sort (keep (fn [[operation n]]
                      (when (< 1 n) operation))
                    (frequencies (mapcat keys handler-maps))))

        unbound
        (sort (remove handlers declared))

        undeclared
        (sort (remove declared (keys handlers)))]

    (when (or (seq repeated) (seq unbound) (seq undeclared))
      (throw (ex-info
               "gateway: route handlers do not match the gateway contract"
               {:repeated (vec repeated) :unbound (vec unbound) :undeclared (vec undeclared)})))
    (->> gateway-contract/route-table
         (sort-by (comp route-precedence :path))
         (mapv (fn [{:keys [path operations]}]
                 [path
                  (into {}
                        ;; Route data, not a bare fn: reitit's Expand would otherwise grow
                        ;; its protocol cache once per handler class at every cold start.
                        (map (fn [method]
                               [method {:handler (get handlers [method path])}]))
                        (keys operations))])))))

(defn- router
  "Reitit router for every built-in contract route plus each contribution's routes."
  [^String token contribs]
  (rr/router (into (built-in-routes route-handlers)
                   (keep (fn [{:keys [routes]}]
                           (when routes
                             (try (routes token)
                                  (catch Throwable t
                                    (tel/log! :error
                                              ["gateway: route contribution failed" (ex-message t)])
                                    nil))))
                         contribs))
             {:conflicts route-conflicts!}))

(defn- wrap-scoped-params
  "Param parsing with a hard boundary: uris under a contribution prefix
   that declared `:form-params?` get full `wrap-params` (query +
   urlencoded form bodies - what HTMX forms send); everything else gets
   query params ONLY, so the form parser can never consume a JSON API
   body (curl -d and many clients default to the urlencoded
   content-type while posting JSON)."
  [handler contribs]
  (let [form-handler (ring-params/wrap-params handler)]
    (fn [request]
      (let [uri (str (:uri request))
            form? (some (fn [{:keys [prefix form-params?]}]
                          (and form-params? prefix (str/starts-with? uri prefix)))
                        contribs)]

        (if form?
          (form-handler request)
          (handler (ring-params/assoc-query-params request "UTF-8")))))))

(defn- wrap-scoped-multipart
  "Multipart parsing, prefix-scoped exactly like `wrap-scoped-params`: only
   uris under a contribution that declared `:multipart?` get their
   `multipart/form-data` body parsed, with each part stored as an in-memory
   byte array (`:multipart-params` → `{\"field\" {:filename :content-type
   :bytes} | \"text\"}`) — right for the small, capped image uploads the web
   composer posts, and no temp-file cleanup. Non-multipart requests pass
   straight through, so JSON/urlencoded routes are never touched."
  [handler contribs]
  (let [mp-handler (ring-multipart/wrap-multipart-params handler
                                                         {:store (multipart-ba/byte-array-store)})]
    (fn [request]
      (let [uri (str (:uri request))
            multipart? (some (fn [{:keys [prefix multipart?]}]
                               (and multipart? prefix (str/starts-with? uri prefix)))
                             contribs)]

        (if multipart? (mp-handler request) (handler request))))))

(defn- wrap-store-readiness
  "Wait for the store to open before serving requests that need it."
  [handler]
  (fn [{:keys [uri request-method] :as request}]
    (let [starting? (:starting? @instance/server-state)]
      (if (and starting?
               (not (contains? #{[:get "/healthz"] [:get "/readyz"] [:get "/v1/admin/status"]
                                 [:post "/v1/clients"]}
                               [request-method uri]))
               (not (and (= :delete request-method) (str/starts-with? uri "/v1/clients/"))))
        (http/error-response 503 :store-starting "The gateway store is starting.")
        (handler request)))))

(defn- wrap-client-lease
  "Every request a client makes is proof that client is still there: refresh its
   lease. `X-Vis-Client-Id` is what a client stamps on every request once
   `POST /v1/clients` gave it one.

   This is the ONLY liveness a remote lease has - it carries no pid this daemon
   could look up - and it is what lets `CLIENT_LEASE_TTL_MS` retire a phone or a
   `--gateway` CLI that vanished mid-flight instead of counting it as a client
   forever. Innermost wrapper on purpose: an unauthenticated or protocol-refused
   request never reaches it, so no stranger can keep a lease warm.

   A request that names a lease this daemon does not hold gets that id back in
   `CLIENT_LEASE_UNKNOWN_HEADER`. The check runs before the handler, so a release
   of the lease does not mark its own answer."
  [handler]
  (fn [request]
    (let [client-id
          (get-in request [:headers "x-vis-client-id"])

          held?
          (or (not (seq (str client-id))) (contains? (:clients @instance/server-state) client-id))

          response
          (do (touch-client-lease! client-id (util/now-ms)) (handler request))]

      (if (and (not held?) (map? response))
        (assoc-in response [:headers CLIENT_LEASE_UNKNOWN_HEADER] (str client-id))
        response))))

(defn- app
  [^String token contribs]
  (-> (rr/ring-handler
        (router token contribs)
        (rr/routes
          ;; /ui/ and /ui (and any /path/) are the same place: strip the
          ;; trailing slash with a redirect before falling to 404.
          (rr/redirect-trailing-slash-handler {:method :strip})
          (rr/create-default-handler
            {:not-found (fn [request]
                          ;; A contribution that owns a `:prefix` may render its
                          ;; OWN 404 (e.g. a styled HTML page) instead
                          ;; of the raw JSON below — same per-prefix dispatch as
                          ;; `:on-unauthorized`. Non-prefixed paths (the API) keep
                          ;; the JSON error.
                          (let [uri (str (:uri request))]
                            (or (some
                                  (fn [{:keys [prefix on-not-found]}]
                                    (when (and prefix on-not-found (str/starts-with? uri prefix))
                                      (on-not-found request)))
                                  contribs)
                                (http/error-response 404 :not-found "no such route"))))
             :method-not-allowed
             (fn [_]
               (http/error-response 405 :method-not-allowed "method not allowed"))})))
      (wrap-store-readiness)
      (wrap-client-lease)
      (wrap-auth token contribs)
      (voice-api/wrap-media-auth)
      ;; Runs BEFORE the token gate: an out-of-date client deserves the version
      ;; verdict, not a 401 that hides it.
      (wrap-protocol contribs)
      (wrap-scoped-params contribs)
      (wrap-scoped-multipart contribs)
      ;; The Companion web app is public content like /docs, and a browser
      ;; navigation carries neither the token nor the protocol header: its files
      ;; are answered before both gates. Everything else falls through.
      (web/wrap-web)
      (ring-cookies/wrap-cookies)
      (wrap-errors)
      (wrap-timing)
      (wrap-request-codings)
      (wrap-cors)))

(defonce ^:private live-app
  ;; `{:handler ring-handler :fp routes-fingerprint}` — the handler Jetty
  ;; actually calls, rebuilt whenever the contribution fingerprint moves
  ;; (extension loaded after start, jar dropped + ext reload, imperative
  ;; register) so routes mount into a RUNNING server without a restart.
  (atom nil))

(defn- rebuild-app!
  []
  (when-let [{:keys [token]} @instance/server-state]
    (let [contribs (vec (contributions))]
      (reset! live-app {:handler (app token contribs)
                        :fp (routes-fingerprint)
                        :contribs contribs})))
  nil)

(defn- serving-handler
  "The fn handed to Jetty: serve the cached handler, but first compare
   the contribution fingerprint and rebuild on drift. This is what makes
   ordering irrelevant — the server notices contributions that arrive
   after it started, on their first request."
  [request]
  (let [{:keys [handler fp]} @live-app]
    (if (and handler (= fp (routes-fingerprint)))
      (handler request)
      (do (rebuild-app!) ((:handler @live-app) request)))))

;; Lifecycle

(defonce ^:private toggle-persist-listener-installed? (atom false))

(defn- install-toggle-persistence!
  "Hydrate gateway-global toggles and persist only the changed key, never a
   snapshot of defaults or project values. Explicit scoped writes persist first."
  []
  (try (scoped/hydrate! false)
       (when (compare-and-set! toggle-persist-listener-installed? false true)
         (toggles/add-listener!
           (fn [{:keys [id new persist?]}]
             (when (and (not (false? persist?)) (:persist? (toggles/toggle-spec id)))
               (try (config/update-machine-config! #(assoc-in % ["toggles" id] new))
                    (catch Throwable t
                      (tel/log!
                        {:level :warn :id ::toggle-persist-failed :data {:error (ex-message t)}}
                        "Toggle persistence failed; in-memory value still applies.")))))))
       (catch Throwable t
         (tel/log! {:level :warn :id ::toggles-hydrate-failed :data {:error (ex-message t)}}
                   "Toggle hydration from config failed; defaults stand."))))

(defn- host-exchange
  "Answer one SDK frame for the extension host door through `handler`.
   `extra` adds trusted request keys, such as `:vis.host/origin`. The frame
   never passes the network, so the token gate does not apply to it."
  [handler]
  (fn [frame extra]
    (stdio/dispatch #(handler (merge % extra {:vis.host/exchange true})) frame)))

(def ^:private local-host-exchange
  (delay (host-exchange (app nil []))))

(defn- one-shot-route? [method path]
  ;; Other session routes can open the shared store. A one-shot run does not own it.
  (or (contains? #{"/v1/notifications" "/v1/events/subscriptions"
                   "/v1/events/subscriptions/:subscription-id" "/v1/sessions/:sid/bash"} path)
      (and (= :post method) (= "/v1/events" path))
      ;; Shell.wait reads the session journal to recognize cancellation.
      (and (= :get method) (= "/v1/sessions/:sid/events-since" path))
      (some #(str/starts-with? path %)
            ["/v1/state/" "/v1/secrets/" "/v1/sessions/:sid/bash/" "/v1/sessions/:sid/fs/"])))

(defn one-shot-host-exchange
  "Serve an SDK request against the one-shot run, without opening a listener."
  [env method path frame extra]
  (if (one-shot-route? method path)
    (binding [lp/*local-host-environment* env]
      (@local-host-exchange frame extra))
    (stdio/dispatch
      (fn [_] (http/error-response 501 :not-supported "This route needs a running Vis gateway"))
      frame)))

(defn local-handler
  "Build the SDK handler for an owned stdio engine, without opening HTTP listeners.
   The caller owns process lifetime and must select an isolated database."
  []
  (install-toggle-persistence!)
  (let [handler (app nil [])]
    (services/install-host-exchange! (host-exchange handler))
    #(handler (assoc % :vis.stdio/owned true))))

(defn- bind-failure?
  "True when `t`'s cause chain carries a port-already-bound `BindException` —
   the signature of a successor daemon racing a predecessor that has not yet
   released the port during a close-then-reopen handoff."
  [^Throwable t]
  (loop [c t]
    (cond (nil? c) false
          (instance? BindException c) true
          :else (recur (.getCause c)))))

(defn- start-jetty-attempt!
  [handler opts]
  (let [configured (volatile! nil)
        publication-attempted? (volatile! false)
        configure (:configurator opts)]
    (try
      (jetty/run-jetty handler
                       (assoc opts :configurator
                              (fn [^Server server]
                                (vreset! configured server)
                                (when configure (configure server))
                                ;; Bind without starting the accept loops. Port zero gets its
                                ;; actual port here. A failed write must fail startup.
                                (let [ports (mapv (fn [^ServerConnector connector]
                                                    (.open connector)
                                                    (.getLocalPort connector))
                                                  (.getConnectors server))]
                                  (vreset! publication-attempted? true)
                                  (gateway-sandbox/set-reserved-ports! ports)))))
      (catch Throwable t
        (when-let [^Server server @configured]
          (try (.stop server) (catch Throwable e (.addSuppressed t e)))
          (doseq [^ServerConnector connector (.getConnectors server)]
            (try (.close connector) (catch Throwable e (.addSuppressed t e)))))
        (when @publication-attempted?
          (try (gateway-sandbox/set-reserved-ports! [])
               (catch Throwable e (.addSuppressed t e))))
        (throw t)))))

(defn- start-jetty!
  "Run Jetty, tolerating a TRANSIENT bind failure until `deadline-ms`. A daemon
   spawned right after its predecessor stopped can find the port still held while
   the old Jetty finishes draining the exiting client's parked SSE connection;
   dying here would fail the client's start with \"The Vis gateway stopped while
   it was starting.\" Instead we back off and retry until the port frees or the
   deadline passes, then let the original failure surface."
  [handler opts deadline-ms]
  (let [outcome (util/poll deadline-ms
                           150
                           #(try (reduced (start-jetty-attempt! handler opts))
                                 (catch Throwable t (if (bind-failure? t) t (throw t)))))]
    (if (instance? Throwable outcome) (throw outcome) outcome)))

(defn- loopback-mirror-configurator
  "Ring/Jetty `:configurator` adding a SECOND connector on 127.0.0.1:`port`.

   A specific-IP bind — what `--pair` picks so the phone can reach us — does not
   answer on loopback, yet every local caller (the TUI, the `vis` CLI, and
   discovery's `port-free?` probe) dials 127.0.0.1. Without this mirror the local
   half of the machine sees a free port and starts a SECOND gateway on it: split
   brain rather than a visible error. The mirror shares the same `Server`, so it
   is one handler, one thread pool, one session state, and it widens reach by
   exactly loopback — auth is untouched."
  [^long port]
  (fn [^Server server]
    (let [^ServerConnector primary
          (first (.getConnectors server))

          ^HttpConnectionFactory http
          (.getConnectionFactory primary HttpConnectionFactory)

          factories
          ^"[Lorg.eclipse.jetty.server.ConnectionFactory;"
          (into-array ConnectionFactory
                      [(HttpConnectionFactory. (HttpConfiguration. (.getHttpConfiguration http)))])

          mirror
          (ServerConnector. server factories)]

      (.setHost mirror DEFAULT_HOST)
      (.setPort mirror (if (zero? port)
                         (do (.open primary) (.getLocalPort primary))
                         (int port)))
      (.addConnector server mirror))))

(defn- loopback-mirror?
  "True when a bind on `host` needs the 127.0.0.1 mirror connector. Loopback
   is served already, and a wildcard bind (`0.0.0.0`, `::`) answers on loopback
   too, so its mirror would collide with the primary bind."
  [host]
  (not (or (= host DEFAULT_HOST) (pairing/wildcard-bind? host))))

(def ^:private GZIP_MIN_BYTES
  "Response floor below which gzip is not worth its own framing (1 KiB). Jetty's
   own default is 32 bytes, which spends a deflate on envelopes smaller than the
   header it adds."
  1024)

(def ^:private GZIP_METHODS
  "The request methods whose answers are compressed. Jetty's own default is GET and
   POST, so the answer of a PUT, a PATCH or a DELETE went out plain at any size."
  ["GET" "POST" "PUT" "PATCH" "DELETE"])

(defn- gzip-handler
  "A `GzipHandler` wrapping the gateway's handler, so JSON bodies cross the wire
   compressed.

   The transcript surface is what makes this worth having: a session's
   `/v1/sessions/:sid/transcript` is a single unpaginated envelope holding every
   form's `stdout` verbatim, and command output is the most redundant payload the
   gateway serves — repeated file paths, repeated classpaths, repeated framing.
   Measured on a real 27.5 MB transcript, deflate returns it in 6.8 MB (4.0x), and
   the `stdout` inside it alone compresses 7.2x. A phone on Tailscale pays that
   difference directly.

   `text/event-stream` MUST NOT be compressed HERE. Jetty already ships it in
   `excludedMimeTypes`, but the exclusion is re-stated because it is a
   correctness invariant of the live surface rather than a tuning preference: the
   deflater buffers, and a buffered SSE body is one that stops arriving as it
   happens. Re-stating it costs nothing and keeps a Jetty default change from
   silently freezing every live view.

   The event stream compresses ITSELF instead, per connection and only when the
   client advertises `gzip` ([[sse-gzip?]], [[sse-stream]]), because that stream
   SYNC-flushes every frame and this handler cannot.

   The handler does not inflate request bodies: [[wrap-request-codings]] does, with a
   limit and a check of the whole stream."
  []
  (doto (GzipHandler.)
    (.setMinGzipSize (int GZIP_MIN_BYTES))
    (.setIncludedMethods (into-array String GZIP_METHODS))
    (.setIncludedMimeTypes (into-array String http/compressed-media-types))
    (.addExcludedMimeTypes (into-array String ["text/event-stream"]))))

(defn- jailed-peer-guard
  "Closes a loopback connection that a jailed child of any Vis process opens (#473). A child
   of this gateway cannot connect at all; a child of another gateway can, and loopback has
   no authentication by default. A function, because a top-level instance would go into the
   native image heap, and native-image refuses it."
  []
  (reify
    Connection$Listener
      (onOpened [_ connection]
        (let [^EndPoint endpoint
              (.getEndPoint ^Connection connection)

              remote
              (.getRemoteSocketAddress endpoint)

              local
              (.getLocalSocketAddress endpoint)]

          (when (and (instance? InetSocketAddress remote)
                     (instance? InetSocketAddress local)
                     (some-> (.getAddress ^InetSocketAddress remote)
                             .isLoopbackAddress)
                     (gateway-sandbox/jailed-peer? (.getPort ^InetSocketAddress local)
                                                   (.getPort ^InetSocketAddress remote)))
            (.close endpoint))))
      (onClosed [_ _connection] nil)))

(defn- gateway-configurator
  "The adapter's `:configurator` — the seam for `Server` tuning no Ring option
   expresses. A nil `mirror-port` skips the loopback mirror above.

   Clearing `stopAtShutdown` is not optional: `ring.adapter.jetty9` turns it ON when
   it builds the `Server`, which registers Jetty's OWN JVM shutdown hook to `.stop`
   it. This namespace's hook is meant to be the only shutdown path — it cancels and
   then DRAINS in-flight turns before releasing the socket — and a second hook racing
   it would guillotine exactly the mid-turn work that drain exists to save."
  [mirror-port]
  (let [mirror (some-> mirror-port
                       loopback-mirror-configurator)]
    (fn [^Server server]
      (.setStopAtShutdown server false)
      (.insertHandler server (gzip-handler))
      (when mirror (mirror server))
      (doseq [^ServerConnector connector (.getConnectors server)]
        (.addEventListener connector (jailed-peer-guard))))))

(defn- preload-voice-model!
  "Load the installed transcription model on a BACKGROUND thread, so the first
   recording of the day decodes instead of waiting for ~640 MB of model (#275).
   Answers the decision it made: `:off` when the switch is off, `:started` otherwise.

   Never on the boot thread, and only once the port is already serving: a gateway
   must be ANSWERABLE before it is fast. [[speech/preload-transcription!]] reads the
   asset manifest first, so a machine that never installed a model neither loads the
   speech backend nor downloads anything for it."
  []
  (if-not (toggles/enabled? "speech_preload_model")
    :off
    (do (future (try (speech/preload-transcription!)
                     (catch Throwable t
                       (tel/log! :warn ["gateway: voice model preload failed" (ex-message t)]))))
        :started)))

(defn- preload-decision-models!
  "Warm installed versions after Jetty listens. Other versions remain cold; no downloads."
  []
  (let [enabled (config/extension-env-value "VIS_DECISION_WARMUP")]
    (when-not (contains? #{"false" "off" "0"}
                         (some-> enabled
                                 str/lower-case))
      (let [precision (config/extension-env-value "VIS_DECISION_PRECISION")
            installed (into #{}
                            (keep #(when (decisions/installed-for-default? % precision)
                                     (get % "model_ref")))
                            (decisions/models-status))
            extra (config/extension-env-value "VIS_DECISION_WARM_MODELS")
            requested (distinct (cons "laya-typed-decisions"
                                      (remove str/blank?
                                        (map str/trim (str/split (or extra "") #",")))))
            ready (filterv installed requested)]

        (when (seq ready)
          (future (doseq [id ready]
                    (try (decisions/warm! id)
                         (catch Throwable t
                           (tel/log! :warn
                                     ["gateway: decision model preload failed" id
                                      (ex-message t)]))))))))))

(def ^:private extension-prune-interval-ms
  "How often the janitor removes old extension snapshots: every three days (#509)."
  (* 3 housekeeping/day-ms))

(defn- extension-folders
  "The global extension folder and the extension folder of each known project."
  []
  (distinct (cons (config/global-extensions-dir)
                  (keep #(some-> (get % "workspace_root")
                                 not-empty
                                 (io/file ".vis" "extensions"))
                        (state/list-projects {:archived :include})))))

(defn- finish-db-startup!
  [db host port]
  ;; A dead process can leave durable turn rows marked :running. Clear
  ;; those stale flags to :interrupted. A parked turn keeps its row: the
  ;; restore after startup resumes it with its queued successors.
  (try (state/reconcile-orphaned-turns!)
       (catch Throwable t
         (tel/log! :warn ["gateway: orphan-running-turn reconciliation failed" (ex-message t)])))
  ;; Turn states of archived and long sessions are pruned off the start path.
  (janitor/submit! {:id :gateway/turn-states
                    :run (fn []
                           {:deleted (state/sweep-turn-states!)})})
  (janitor/submit!
    {:id :gateway/session-scratch
     :delay-ms 30000
     :every-ms 3600000
     :on "vis.session.deleted"
     :run (fn []
            (let [db
                  (lp/db-info)

                  now
                  (util/now-ms)

                  turns
                  (housekeeping/sweep-sandbox-turns! db now)

                  scratch
                  (housekeeping/sweep-session-scratch! db now)

                  result
                  (merge-with + turns scratch)]

              (when (pos? (:deleted result 0)) result)))})
  ;; Old extension snapshots of the global folder and of each project (#509).
  (janitor/submit! (housekeeping/sweep-task {:id :extension-snapshots
                                             :every-ms extension-prune-interval-ms
                                             :roots extension-folders
                                             :run (fn [dir _pass]
                                                    (python-extensions/prune-package-snapshots!
                                                      dir))}))
  ;; Hydrate persisted toggles + install the state.yml save
  ;; listener so web/gateway-driven flips survive restarts.
  (install-toggle-persistence!)
  ;; Native push: one tap on the event appender turns every terminal turn
  ;; into an APNs alert. Silent no-op until a device registers AND an APNs
  ;; key is configured, so this costs one set lookup per event otherwise.
  (push/set-session-describer! (fn [sid tid]
                                 (try {:title (get (state/soul sid) "title")
                                       ;; the ANSWER itself, so the banner says what
                                       ;; vis said rather than that it said something.
                                       :answer (state/turn-answer-text sid tid)}
                                      (catch Throwable _ nil))))
  ;; Which gateway the alert came from: a phone paired with several
  ;; machines must open the tapped session on THIS one, and a session id
  ;; only means anything on the gateway that minted it.
  (push/set-gateway-id! (instance/gateway-instance-id db host port))
  (state/add-event-tap! ::push push/on-event!)
  ;; Sounds: the same terminal turns and input Views play a cue on this machine.
  (state/add-event-tap! ::sounds sounds/on-event!)
  ;; Human-input bridge: a `request-human-input!` raised inside a
  ;; session becomes a session event, so the companion app sees the
  ;; blocked run live (and the push tap above alerts the phone).
  (gw-view/install!))

(defn start!
  "Start the gateway on the Jetty 12 core adapter with virtual threads.
   Returns `{:port :host :token-file}`. Throws when already running.
   Safe to call from any host process - the daemon (`vis-agent gateway start`), a TUI
   run, or an embedded caller."
  ([] (start! {}))
  ([{:keys [port host token-file require-token? db managed? advertise]}]
   (when @instance/server-state
     (throw (ex-info "gateway already running" {:type :gateway/already-running})))
   ;; A stop drains this process. A new start in the same process must run turns.
   (runtime-activation/activate-boot-catalog!)
   (state/end-drain!)
   (wiring/install!)
   (services/install-host-exchange! (host-exchange serving-handler))
   (let [port
         (int (or port DEFAULT_PORT))

         host
         (or host DEFAULT_HOST)

         loopback?
         (= host DEFAULT_HOST)

         ;; Keep 127.0.0.1 served even when the primary bind is a concrete remote
         ;; IP, so a `--pair` daemon is still the one gateway the local TUI finds.
         mirror-loopback?
         (loopback-mirror? host)

         ;; Loopback default: NO token (single local user; the dance is
         ;; friction). Non-loopback: token MANDATORY, not overridable —
         ;; an open bind without auth is never a sane default.
         require-token?
         (if loopback? (boolean require-token?) true)

         path
         (if token-file (Path/of token-file (make-array String 0)) (default-token-path))

         token
         (ensure-token! path)

         db
         (or db (config/resolve-db-spec))

         _
         (when-let [db-path (and (map? db) (:path db))]
           (System/setProperty "vis.db.path" (str db-path)))

         ;; ONE gateway per DB (see [[discovery/foreign-owner]]). A second daemon does
         ;; not fail to bind - BSD lets `0.0.0.0:P` listen beside an existing
         ;; `127.0.0.1:P` - it just takes the registry over while the first keeps
         ;; running: two halves narrating one session, each with its own
         ;; `:current-turn` and cancellation tokens, so a stop only reaches the half
         ;; that answered the client and the other keeps iterating.
         _
         (when-let [{:keys [pid host port]} (discovery/foreign-owner db)]
           (throw (ex-info (str "a gateway is already running for this DB at http://"
                                host
                                ":"
                                port
                                " (pid "
                                pid
                                "). Stop it first: `vis-agent gateway stop`. "
                                "To pair a phone with the daemon that is already running: "
                                "`vis-agent gateway pair`.")
                           {:type :gateway/db-already-served
                            :pid pid
                            :host host
                            :port port
                            :vis/user-error true})))

         ;; :token must be visible to rebuild-app! before Jetty serves the
         ;; first request; a failed boot must roll the state back so a
         ;; retry isn't refused as "already running".
         _
         (reset! instance/server-state {:token token
                                        :require-token? require-token?
                                        :managed? (boolean managed?)
                                        :starting? true
                                        :started-at-ms (util/now-ms)})

         _
         (rebuild-app!)

         server
         (try
           (package-catalog/set-reload-handler! #'finish-extension-reload!)
           (start-jetty! serving-handler
                         {:port port
                          :host host
                          :join? false
                          :virtual-threads? true
                          :ws-max-idle-time (:lease-ms voice-contract/limits)
                          :ws-max-frame-size (max (:max-control-bytes voice-contract/limits)
                                                  (+ (:header-bytes voice-contract/limits)
                                                     (* 2 (:frame-samples voice-contract/limits))))
                          :ws-max-binary-message-size (+ (:header-bytes voice-contract/limits)
                                                         (* 2
                                                            (:frame-samples voice-contract/limits)))
                          :ws-max-text-message-size (:max-control-bytes voice-contract/limits)
                          :send-server-version? false
                          :configurator (gateway-configurator (when mirror-loopback? port))}
                         (+ (util/now-ms) 6000))
           (catch Throwable t
              (package-catalog/set-reload-handler! nil)
              (reset! instance/server-state nil)
              (reset! live-app nil)
              (throw t)))

         bound-port
         (.getLocalPort ^ServerConnector (first (.getConnectors ^Server server)))]
     (when-not (= host DEFAULT_HOST)
       (tel/log! :warn ["gateway: binding to non-loopback host" host]))
     (reset! instance/server-state
       {:server server
        :starting? true
        :port bound-port
        :host host
        :advertise advertise
        :token token
        :token-path (str path)
        :db db
        :clients {}
        :sse-clients {}
        :attach-streams {}
        :attach-epoch (str (random-uuid))
        :client-registrations-total 0
        :client-releases-total 0
        :client-replacements-total 0
        :client-leases-reaped-total 0
        :client-dead-reaped-total 0
        :client-duplicates-reaped-total 0
        :require-token? require-token?
        :managed? (boolean managed?)
        :started-at-ms (util/now-ms)
        :saw-client? false})
     (try (discovery/register-self! db {:port bound-port :host host :secret token})
          (catch Throwable t
            (tel/log! :warn ["gateway: registry self-registration failed" (ex-message t)])))
     (decision-cache/enable!)
     ;; Jetty reserved the control-plane port before it started. Start the optional
     ;; forward proxy and reserve its port too.
     (proxy-api/sync!)
     (try (state/warm-db!)
          (finish-db-startup! db host bound-port)
          (catch Throwable t
            (try (stop!) (catch Throwable stop-error (.addSuppressed t stop-error)))
            (throw t)))
     (swap! instance/server-state assoc :stop-automations! (automation-runner/start! db))
     ;; Parked and queued turns of a stopped gateway continue here, after the server is up.
     (try (let [{:keys [resumed queued sessions]} (state/restore-pending-turns!)]
            (when (pos? (+ (long resumed) (long queued)))
              (tel/log! :info
                        ["gateway: restored turns"
                         {:resumed resumed :queued queued :sessions sessions}])))
          (catch Throwable t
            (tel/log! :warn ["gateway: queued-turn restore failed" (ex-message t)])))
     ;; Unbound Council wakes and rate-limit holds wait in the database.
     (try (state/restore-council-wakes!)
          (catch Throwable t
            (tel/log! :warn ["gateway: Council wake restore failed" (ex-message t)])))
     ;; A task with after can wait for a task that ended while no gateway ran.
     (try (state/settle-waiting-children!)
          (catch Throwable t
            (tel/log! :warn ["gateway: waiting-child settlement failed" (ex-message t)])))
     (swap! instance/server-state dissoc :starting?)
     (when managed? (ensure-idle-reaper!))
     (tel/log! :info
               ["gateway: listening" (str host ":" bound-port)
                (if require-token? "auth: bearer token" "auth: disabled (loopback)")
                (if managed? "lifecycle: managed" "lifecycle: foreground")])
     (preload-voice-model!)
     (swap! instance/server-state assoc :decision-warmup (preload-decision-models!))
     {:port bound-port
      :host host
      :token-file (str path)
      :require-token? require-token?
      :managed? (boolean managed?)})))

(def ^:private GRACEFUL_DRAIN_MS
  "Max time `stop!` waits for in-flight turns to park or end before it forces
   Jetty down. Only waits when turns are running (an idle stop has zero)."
  8000)

(defn- await-turns-drained!
  "Block up to `GRACEFUL_DRAIN_MS` for running turns to reach zero, polling
   every 100ms. Returns the residual running-turn count (0 = fully drained)."
  []
  (util/poll (+ (util/now-ms) (long GRACEFUL_DRAIN_MS))
             100
             #(let [n (long (running-turn-count))] (if (zero? n) (reduced n) n))))

(defn- stop-running-turns!
  "Stop the running turns before the runtime goes down. With `park-turns?`, each
   turn parks, and the next gateway resumes it. Else each turn is cancelled.
   Returns the count of turns that still run."
  [park-turns?]
  (if park-turns?
    ;; A restart is not a user cancel. A cancelled turn ended for good, and a Council
    ;; leader got empty records for its children (session 6866e0a0).
    (let [running (try (:running (state/drain! {:timeout-ms 0 :grace-ms GRACEFUL_DRAIN_MS}))
                       (catch Throwable t
                         (tel/log! :warn ["gateway: drain before stop failed" (ex-message t)])
                         nil))]
      ;; A turn that did not park must still stop before the provider pool goes down.
      (try (state/cancel-all-running!) (catch Throwable _ nil))
      (long (or running (await-turns-drained!))))
    (do (try (state/cancel-all-running!) (catch Throwable _ nil)) (long (await-turns-drained!)))))

(defn stop!
  "Stop the gateway server if running. Idempotent. Running turns park for the next
   gateway, unless `:park-turns?` is false: then they are cancelled."
  ([] (stop! {}))
  ([{:keys [park-turns?] :or {park-turns? true}}]
   ;; Before startup installs the server, there is no listener this call can close.
   ;; Do not clear the state or withdraw the pending port reservation.
   (when-let [{:keys [^Server server db stop-automations!]}
              (let [state @instance/server-state]
                (when (:server state) state))]
     (voice-api/shutdown!)
     (lp/set-project-root-listener! nil)
     (when stop-automations! (stop-automations!))
     ;; Release the listening socket FIRST so a successor daemon racing this
     ;; close-then-reopen handoff can bind the port immediately. The slow reap
     ;; below (killing every session's background `bash` children + REPLs) can eat
     ;; seconds; when `.stop` ran AFTER it, the old process kept the port in
     ;; LISTEN through the whole reap, the successor's bind-retry AND the
     ;; client's `await-registry!` both timed out, and the first reopen died
     ;; with "gateway daemon did not become ready". SO_REUSEADDR can't rescue
     ;; this — it never lets a bind win over an ACTIVE listener, only a closed
     ;; one, so the fix is to close the socket before the reap, not to retry.
     ;; Stop in-flight turns FIRST. The provider transport executor is torn down
     ;; concurrently on shutdown. A turn left looping would dispatch its next LLM
     ;; iteration into the dying pool and die with a RejectedExecutionException
     ;; surfaced to the user as a bogus "Provider unavailable".
     (let [pending (long (running-turn-count))]
       (when (pos? pending)
         (tel/log! :info ["gateway: draining before stop" pending "turn(s) running"])
         (let [residual (long (stop-running-turns! park-turns?))]
           (when (pos? residual)
             (tel/log! :warn
                       ["gateway: drain timed out; forcing stop" residual
                        "turn(s) still running"])))))
     (when-let [warmup (:decision-warmup @instance/server-state)]
       (future-cancel warmup))
     (try (decision-jobs/stop!)
          (catch Throwable t
            (tel/log! :warn ["gateway: decision training shutdown failed" (ex-message t)])))
     (try (decision-cache/shutdown!)
          (catch Throwable t
            (tel/log! :warn ["gateway: decision session shutdown failed" (ex-message t)])))
     ;; A Sherpa model that is still loaded when the process exits can abort the
     ;; exit in its native destructors. voice-api/shutdown! stopped live speech above.
     ;; Only a loaded speech.tts can hold a live voice; do not load it here.
     (try (speech-residency/release-all!)
          (when-let [release-live! (some-> (find-ns 'com.blockether.vis.internal.speech.tts)
                                           (ns-resolve 'release-live!))]
            (release-live!))
          (catch Throwable t
            (tel/log! :warn ["gateway: speech model shutdown failed" (ex-message t)])))
     (doseq [[_ {:keys [wake!]}] (:sse-clients @instance/server-state) :when wake!]
       (wake!))
     (try (.stop server) (catch Throwable _ nil))
     (package-catalog/set-reload-handler! nil)
     (doseq [id (keys (:clients @instance/server-state))] (sdk-api/release-client! id))
     (proxy-api/stop!)
     (stop-route-contributions! (:contribs @live-app))
     ;; The live-view bridge holds patches for up to one flush window. A gateway
     ;; going away must publish what the engine already accepted, not swallow it.
     (try (gw-view/uninstall!) (catch Throwable _ nil))
     (try (state/stop-team-pusher!) (catch Throwable _ nil))
     ;; Kill every session's background resources (background `bash` children, REPLs)
     ;; BEFORE the JVM goes away — their :stop-fn thunks live only in this
     ;; process; once it exits the children reparent to init and leak.
     (try (binding [resources/*stop-reason* :session-close] (resources/shutdown!))
          (catch Throwable _ nil))
     ;; Extension package workers live only in this process, like the resources above.
     (try (package-catalog/close!)
          (catch Throwable t
            (tel/log! :warn ["gateway: extension package shutdown failed" (ex-message t)])))
     (try (discovery/deregister-self! db) (catch Throwable _ nil))
     (reset! instance/server-state nil)
     (reset! live-app nil)
     ;; Unpark `serve-main!` so the daemon process ends after a refcount/admin
     ;; stop. Without this the JVM stayed parked on a dead promise: every TUI
     ;; close-then-reopen leaked one idle daemon process (port + registry were
     ;; released, but nothing terminated the process).
     (deliver serve-exit true))
   nil))

(defn running? [] (some? @instance/server-state))

(defonce ^:private signal-forensics (atom nil))

(defn- interactive-terminal?
  "True when this JVM really is attached to a terminal a human can Ctrl-C. JDK 22+
   ALWAYS hands back a `Console` (JLine-backed), so `isTerminal` is the only honest
   test; false for a managed/background daemon whose stdio is a log file or a pipe."
  []
  (try (if-let [c (System/console)]
         (.isTerminal ^java.io.Console c)
         false)
       (catch Throwable _ false)))

(defn- signal-disposition
  "PURE policy: what a delivered signal DOES to this daemon — `:exit` or `:ignore`.

   SIGTERM is the deliberate stop (`kill`, a supervisor, system shutdown) and always
   exits, draining in-flight turns. SIGINT/SIGHUP only MEAN 'the operator stopped me'
   when this process owns the terminal they came from. A managed/background gateway
   that receives one is collateral — a child tool signalling its own process group, a
   `kill 0`, a terminal closing on some other member of the group — and a daemon that
   is serving other sessions' live turns must not die of someone else's Ctrl-C. It
   logs loudly and keeps serving; `/v1/admin/stop` and SIGTERM still stop it."
  [{:keys [signal managed? interactive?]}]
  (if (and (contains? #{"INT" "HUP"} signal) (or managed? (not interactive?))) :ignore :exit))

(def ^:private exit-frame-re
  ;; A rendered frame carries its MODULE ("java.base/java.lang.Shutdown.exit(…)"), so
  ;; this must not anchor at the start of the line.
  #"java\.lang\.(?:Shutdown\.exit|Runtime\.(?:exit|halt)|System\.exit)\(")

(defn- exit-culprit
  "Given `traces` (thread NAME -> stack frames, top frame first), name the thread that
   is INSIDE `System/exit` and the first frames of whatever called it.

   A `System/exit` anywhere in the daemon kills every live turn in every session, and
   it needs no signal to happen: an extension, a library that thinks it owns the
   process, or a script the linter compiled can all reach it. The shutdown hook is the
   LAST place that can still see the caller — by then the thread is parked in
   `Shutdown.runHooks` with its own frames still on the stack. Nil when no thread is
   exiting (a signal handled by the JVM default, or a normal end of `-main`)."
  [traces]
  (some (fn [[nm frames]]
          (let [fv
                (mapv str frames)

                i
                (first (keep-indexed (fn [idx f]
                                       (when (re-find exit-frame-re f) idx))
                                     fv))]

            (when i
              {"thread" (str nm)
               "frames"
               (into []
                     (comp (remove #(re-find exit-frame-re %))
                           ;; reflection/method-handle plumbing names nobody
                           (remove #(re-find #"(?:^|/)(?:jdk\.internal|java\.lang\.reflect)\." %))
                           (take 6))
                     (subvec fv i))})))
        traces))

(defn- thread-stacks
  "Every live thread as NAME -> frame strings, top frame first."
  []
  (persistent! (reduce (fn [acc [^Thread t frames]]
                         (assoc! acc (.getName t) (mapv str frames)))
                       (transient {})
                       (Thread/getAllStackTraces))))

(def ^:private SHUTDOWN_LIMIT_MS
  "How long the shutdown hook can run before the process halts: the turn drain (8 s at
   most), the resource reap and the worker stop."
  30000)

;; The thread of the running shutdown hook, or nil before the shutdown starts.
(defonce ^:private shutdown-thread (atom nil))

(defn- halt!
  "End the process at once. The shutdown hooks do not run again."
  [status]
  (.halt (Runtime/getRuntime) (int status)))

(defn- halt-stuck-shutdown!
  "End a shutdown that does not finish. A hook that hangs blocks each later
   `System/exit`, so SIGTERM and Ctrl-C cannot stop the process. Log where the stop
   thread waits, end the confined processes, flush the log, then halt."
  [reason status]
  (let [frames (when-let [^Thread t @shutdown-thread] (mapv str (take 40 (.getStackTrace t))))]
    (try (tel/log! :error
                   ["gateway: shutdown did not finish -" reason "- halting; stop thread at"
                    (str/join " <- " frames)])
         (catch Throwable _ nil))
    (deref (future (try (process-jail/end-owner-run!) (catch Throwable _ nil))
                   (try (tel/stop-handlers!) (catch Throwable _ nil)))
           5000
           nil)
    (halt! status)))

(defn- watch-shutdown!
  "Record `hook` as the shutdown thread. Halt the process when it still runs after
   [[SHUTDOWN_LIMIT_MS]]. Returns the watchdog thread."
  [^Thread hook]
  (reset! shutdown-thread hook)
  (doto (Thread. ^Runnable
                 (fn []
                   (try (.join hook (long SHUTDOWN_LIMIT_MS))
                        (when (.isAlive hook)
                          (halt-stuck-shutdown! (str "limit of " SHUTDOWN_LIMIT_MS " ms") 1))
                        (catch InterruptedException _ nil)))
                 "vis-gateway-shutdown-watchdog")
    (.setDaemon true)
    (.start)))

(defn- exit-on-signal!
  "Exit for a stopping signal. While the shutdown hook runs, `System/exit` blocks for
   ever, so a repeated signal halts the process."
  [signal-name signum]
  (if @shutdown-thread
    (halt-stuck-shutdown! (str "repeated SIG" signal-name) (+ 128 (long signum)))
    (System/exit (+ 128 (long signum)))))

(defn- install-signal-forensics!
  "Name — and, when it is collateral, SURVIVE — the signal that reaches a daemon.

   A FOREGROUND `vis-agent gateway start` shares its process group and controlling
   terminal with anything that was spawned before children were detached, so a
   group-directed SIGINT/SIGHUP — Ctrl-C in that tab, the terminal closing, or a child
   tool signalling its own process group — reached the JVM and ran the shutdown hook.
   In the log that death looked exactly like an explicit `/v1/admin/stop`.

   [[signal-disposition]] decides: a stray INT/HUP on a detached daemon is LOGGED and
   IGNORED (the daemon keeps serving every other session), everything else logs first
   and then `System/exit`s 128+signum so the shutdown hook still drains in-flight turns
   exactly as before.

   Idempotent: returns a map of signal name -> previously installed handler on the
   first call (so a caller/test can restore them), nil afterwards."
  ([] (install-signal-forensics! nil))
  ([{:keys [managed?]}]
   (when (nil? @signal-forensics)
     (let [interactive?
           (interactive-terminal?)

           installed
           (reduce
             (fn [acc ^String nm]
               (try
                 (let [prev
                       (sun.misc.Signal/handle
                         (sun.misc.Signal. nm)
                         (reify
                           sun.misc.SignalHandler
                             (handle [_ sig]
                               (let [^sun.misc.Signal s sig
                                     action (signal-disposition {:signal (.getName s)
                                                                 :managed? (boolean managed?)
                                                                 :interactive? interactive?})]

                                 (try
                                   (if (= :ignore action)
                                     (tel/log! :warn
                                               ["gateway: ignoring SIG" (.getName s)
                                                "- a detached daemon is not stopped by a stray"
                                                "group signal;" (running-turn-count)
                                                "turn(s) running; use /v1/admin/stop or SIGTERM"])
                                     (tel/log! :warn
                                               ["gateway: received SIG" (.getName s) "- stopping;"
                                                (running-turn-count) "turn(s) running"]))
                                   (catch Throwable _ nil))
                                 (when (= :exit action) (exit-on-signal! (.getName s) (.getNumber s)))))))]
                   (assoc acc nm prev))
                 (catch Throwable _ acc)))
             {}
             ["INT" "TERM" "HUP"])]

       (reset! signal-forensics installed)
       installed))))

#_{:clj-kondo/ignore [:unused-private-var]}

(defn- restore-signal-forensics!
  "Undo [[install-signal-forensics!]] by re-installing the captured handlers."
  [installed]
  (doseq [[^String nm prev] installed]
    (when prev (try (sun.misc.Signal/handle (sun.misc.Signal. nm) prev) (catch Throwable _ nil))))
  (reset! signal-forensics nil)
  nil)

(defn serve-main!
  "Blocking entry for the `vis-agent gateway start` command: start, print the
   connection line, park forever (Ctrl-C / SIGTERM stops the JVM)."
  [{:keys [port host token-file require-token? db managed? pair? advertise]}]
  ;; Profile the daemon into its own JFR file when VIS_JFR is inherited from the
  ;; client that spawned us (idempotent with the -main call for direct callers).
  (try ((requiring-resolve 'com.blockether.vis.internal.jfr/maybe-start!) "gateway")
       (catch Throwable _ nil))
  (let [;; `--pair` is a request for PHONE access, so it selects the bind. With no
        ;; explicit `--host` the loopback default printed a QR for an address
        ;; nothing listened on — the failure landed on the phone, looking like a
        ;; broken app. Bind every interface, which is what the QR's `alt=` hosts
        ;; promise; it is non-loopback, so `start!` forces the bearer token.
        auto-host
        (when (and pair? (str/blank? host)) (pairing/pair-bind-host))

        ;; Before the first confined spawn, so each one carries this run's owner.
        _
        (try (let [ended (process-jail/start-owner-run!)]
               (when (pos? ended)
                 (tel/log! :info ["gateway: ended" ended "confined process(es) of an ended run"])))
             (catch Throwable t
               (tel/log! :warn
                         ["gateway: could not end confined processes of an ended run"
                          (ex-message t)])))

        _
        (try (when-let [gap (process-jail/signal-scope-gap)]
               (tel/log! :warn ["gateway: jail limit:" gap]))
             (catch Throwable t
               (tel/log! :warn ["gateway: could not read the jail signal scope" (ex-message t)])))

        _
        (reset! extension-startup {:stage "initializing"})

        ;; The shared Python worker starts while the database opens and Jetty binds.
        ;; The startup load below then finds it warm, and so does the first session.
        _
        (python-extensions/prestart-shared-worker!)

        {:keys [port host token-file require-token?]}
        (start! {:port (some-> port
                               parse-long)
                 :host (or auto-host host)
                 :token-file token-file
                 :require-token? require-token?
                 :db db
                 :managed? managed?
                 :advertise advertise})

        ;; `config/init-cli!` has already redirected System/out AND `*out*` into
        ;; the gateway's role-labelled file under ~/.vis/logs/, so a plain
        ;; `println` here is invisible — the daemon looked completely silent.
        ;; Write the human banner to the process' ORIGINAL stdout instead.
        emit!
        (fn [line]
          (.println config/original-stdout ^String (str line))
          (.flush config/original-stdout))]

    (emit! (str "vis-agent gateway listening on http://" (util/url-host host) ":" port))
    (when (web/configured-root)
      (emit!
        (str "web app: http://" (if (pairing/wildcard-bind? host) "127.0.0.1" host) ":" port "/")))
    (if require-token?
      (emit! (str "bearer token: " token-file))
      (emit! "auth: disabled (loopback default; pass --require-token to enable)"))
    (when auto-host
      (emit! (str "--pair with no --host: bound "
                  auto-host
                  (if (= auto-host "0.0.0.0")
                    " (all interfaces) so your phone can reach it"
                    " (your Tailscale IP) so your phone can reach it")))
      (when-not (= auto-host "0.0.0.0")
        (emit! (str "127.0.0.1:" port " is served too, so the local TUI still attaches"))))
    (when pair?
      (pairing/print-pairing! {:host host
                               :port port
                               :token (some-> token-file
                                              slurp
                                              str/trim)
                               :require-token? require-token?
                               :advertise advertise
                               :emit emit!}))
    ;; Forensics BEFORE the hook: a signal-driven death and an explicit
    ;; /v1/admin/stop both surface as "gateway: draining before stop", so name
    ;; the trigger in the log or an unexplained daemon exit stays unexplainable.
    ;; `managed?` also decides POLICY: a detached daemon survives a stray INT/HUP.
    (install-signal-forensics! {:managed? managed?})
    (.addShutdownHook
      (Runtime/getRuntime)
      (Thread. ^Runnable
               (fn []
                 (watch-shutdown! (Thread/currentThread))
                 ;; Name the caller while the stack still exists: an
                 ;; in-process `System/exit` (extension, library,
                 ;; compiled script) leaves no other trace at all.
                 (let [culprit (try (exit-culprit (thread-stacks)) (catch Throwable _ nil))]
                   (tel/log! :info
                             (into ["gateway: JVM shutdown hook fired"
                                    "(signal or System/exit) - stopping;" (running-turn-count)
                                    "turn(s) running"]
                                   (when culprit
                                     ["- exit called on thread" (get culprit "thread")
                                      (str/join " <- " (get culprit "frames"))]))))
                 ;; Last: the workers are confined by this run too, and the sweep
                 ;; kills without the graceful stop that `python-worker/stop!` gives.
                 (try (stop!)
                      (python-worker/stop!)
                      (finally (try (process-jail/end-owner-run!)
                                    (catch Throwable t
                                      (tel/log! :warn
                                                ["gateway: could not end confined processes"
                                                 (ex-message t)]))))))
               "vis-gateway-shutdown"))
    (prepare-startup-extensions!)
    @serve-exit
    (System/exit 0)))
