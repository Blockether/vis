(ns com.blockether.vis.internal.python.worker
  "Process boundaries for model Python and trusted Python extensions.

   Each session's sandbox owns a confined runtime worker. Its trusted extension
   namespaces run in a separate worker, preserving their host APIs and native
   library support without sharing interpreter memory or host-call authority
   with model code. Registration outside a session uses the shared trusted worker.

   Confinement, imports, native libraries and interpreter state are process-wide.
   A per-session extension worker keeps that state separate from other sessions
   as well as from the sandbox. Only the host chooses a worker's role.

   The wire is ONE line of JSON per message over a unix socket, both ways. The
   parent asks (`install-runtime`, `install-tool`, `exec`, `run`, `run-block`,
   `eval`, `confine`, `network`, `stdin`, `interrupt`, `stack-diagnostics`,
   `dump-stacks`, `close`); the child asks
   back with `host`, because the registry that knows what a name may call, the
   persistence handle and the caller's dynamic binding frame all live in the
   parent (`python-host/dispatch`). stdout is NOT the wire: Python that prints,
   or a native library writing to fd 1, would corrupt it, so a child's own stdio
   goes to a log file instead.

   A message carrying `op` is a request, one without is its reply, so each side
   numbers its own requests and no id can collide. Work has no timeout: a block
   or extension tool may legitimately run for minutes. CONTROL is different:
   an interrupt that cannot reach the child is bounded, because cancellation
   must be able to retire that process instead of parking its caller forever.
   A child that DIES is what the pump reports — every call waiting on it fails
   at once with the child's log to read.

   An interrupt reaches BOTH ends of a host call. The child's async exception
   lands only when the guest next runs Python, and a guest parked in `host`
   (a shell handle's `wait`, a long tool) runs none until the parent answers —
   so `interrupt!` also fails every host call the worker has in flight, and the
   tool thread serving it is interrupted. Measured before that: the unwind
   watch expired, the worker was killed, and the next block silently started a
   FRESH interpreter that had the runtime but none of the session's tools. A
   retired key now refuses to restart until the session is rebuilt."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.gateway.discovery :as discovery]
            [com.blockether.vis.internal.gateway.runtime :as gateway-runtime]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.python.host :as python-host]
            [com.blockether.vis.internal.sandbox.jail :as process-jail]
            [com.blockether.vis.internal.runtime.worker-lifecycle :as lifecycle]
            [com.blockether.vis.internal.python.runtime :as python-runtime]
            [com.blockether.vis.internal.python.sdk-payload :as sdk-payload]
            [com.blockether.vis.internal.python.worker-peer :as child]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.util :as util]
            [com.blockether.vis-python-runtime :as runtime]
            [com.blockether.vis.internal.task :as task]
            [taoensso.telemere :as tel])
  (:import
    (com.blockether.vispython Locations Sources)
    (java.io File FileOutputStream IOException)
    (java.lang ProcessHandle)
    (java.lang.management ManagementFactory)
    (java.net StandardProtocolFamily UnixDomainSocketAddress)
    (java.nio.channels SelectionKey Selector ServerSocketChannel SocketChannel)
    (java.nio.charset StandardCharsets)
    (java.nio.file CopyOption FileAlreadyExistsException Files LinkOption Path StandardCopyOption)
    (java.nio.file.attribute FileAttribute PosixFilePermissions)
    (java.util.concurrent Callable
                          ExecutionException
                          ExecutorService
                          Future
                          SynchronousQueue
                          ThreadFactory
                          ThreadPoolExecutor
                          TimeUnit)
    (java.util.concurrent.locks ReentrantLock)))

(set! *warn-on-reflection* true)

(defn- materialize-guest-sources!
  "Publish complete modules atomically under their content identity, even during concurrent starts.

   The directory is named `<release>-<digest>`: the release so a person reading
   `~/.vis/python/vis-guest` sees which build left it there, the digest because
   the NAME is the identity. Two builds shipping different guest modules never
   share a directory, so a live worker's modules are never rewritten under it.
   This process CLAIMS the directory it uses, which is what lets another
   process' cleanup tell a served generation from an abandoned one. It creates
   and claims the directory under the claim lock before it checks the modules,
   so a sweep of this process cannot delete them after the check."
  [root sources]
  (let [digest
        ;; Stream the bytes: printing 660 KB of sources first cost about 30 ms per start.
        (let [md (util/sha256-digest)]
          (doseq [[^String name ^String source] (into (sorted-map) sources)]
            (.update md (util/utf8 name))
            (.update md (byte 0))
            (.update md (util/utf8 source))
            (.update md (byte 0)))
          (util/bytes->hex (.digest md)))

        release
        (str/replace (gateway-runtime/release-version) #"[^A-Za-z0-9._-]" "_")

        dir
        (io/file root (str release "-" (subs digest 0 12)))]

    (paths/with-claim-lock root
                           (fn []
                             (.mkdirs dir)
                             (paths/claim-dir! dir)))
    (doseq [[name source] sources]
      (let [target (io/file dir name)]
        (.mkdirs (.getParentFile target))
        (when-not (and (.isFile target) (= source (slurp target)))
          (let [staged (Files/createTempFile (.toPath dir)
                                             ".vis-guest-"
                                             ".tmp"
                                             (make-array FileAttribute 0))]
            (try (spit (.toFile staged) source)
                 (Files/move staged
                             (.toPath target)
                             (into-array CopyOption
                                         [StandardCopyOption/ATOMIC_MOVE
                                          StandardCopyOption/REPLACE_EXISTING]))
                 (finally (Files/deleteIfExists staged)))))))
    (.getCanonicalPath dir)))

(defmacro ^:private sdk-source-map
  "Index the SDK at compile time. The native image cannot list classpath resources."
  []
  (sdk-payload/source-map io/resource))

(def ^:no-doc engine-sources
  "SDK files and schemas exposed to the worker as one Python package."
  (sdk-source-map))

(defn sdk-root
  "Return the verified SDK next to the native engine, or nil on the JVM."
  []
  (when (= "runtime" (System/getProperty "org.graalvm.nativeimage.imagecode"))
    (let [expected (some-> (io/resource sdk-payload/digest-resource) slurp str/trim)]
      (when-not expected
        (throw (ex-info "This Vis build has no Python SDK payload identity" {})))
      (sdk-payload/checked-root (first (discovery/base-argv)) expected (keys engine-sources)))))

(defn sdk-source
  "Read a host-used SDK module from the same payload the worker imports."
  [path]
  (slurp (if-let [root (sdk-root)] (io/file root path) (io/resource path)) :encoding "UTF-8"))

(defn sdk-root-source
  "Pin the native SDK in the bootstrap shim before any session code runs."
  [root]
  (str "__import__('vis_sdk')._ENGINE = " (python-runtime/source-string root) "\n"))

(defonce ^:private guest-sources
  (delay (into {}
               (map (fn [[name path]]
                      (let [resource (or (io/resource path)
                                         (throw (ex-info (str "Missing Vis guest module " name)
                                                         {:module name})))]
                        [name (slurp resource)])))
               (concat (map (fn [name]
                              [name (str "vis-host-python/" name)])
                            ["vis_introspection.py" "vis_results.py" "vis_sdk.py"])
                       (when-not (= "runtime" (System/getProperty "org.graalvm.nativeimage.imagecode"))
                         (map (fn [[name path]] [(str "vis_engine/" name) path])
                              engine-sources))))))

(defonce ^:private staged-guest-dirs
  ;; `{guest root path published directory}` for the guest sources of this build.
  ;; This process claims each directory, so its own sweep never deletes one.
  (atom {}))

(defn guest-source-dir
  "Stage Vis-owned Python guest modules in the current home, restoring missing files.

   The first call in a process compares every module with the shipped source.
   Each worker start and snapshot calls this again, so a later call checks only
   that the modules exist and publishes again when one is missing."
  []
  (let [root
        (io/file (Locations/stateRoot) "vis-guest")

        k
        (.getAbsolutePath root)

        staged
        (get @staged-guest-dirs k)]

    (if (and staged
             (every? (fn [name]
                       (.isFile (io/file staged name)))
                     (keys @guest-sources)))
      staged
      (let [dir (materialize-guest-sources! root @guest-sources)]
        (swap! staged-guest-dirs assoc k dir)
        dir))))

(def ^:private guest-thread-doors
  "The host doors that a thread of a trusted extension can call. The request door
   allows reads, Council and the sessions that the extension created. The live door
   drives only the views that the extension already owns. State, logs and event
   streams stay in the extension's namespace."
  #{"__vis_host_request__" "__vis_host_live__" "__vis_host_state_get__" "__vis_host_state_put__"
    "__vis_host_state_del__" "__vis_host_state_keys__" "__vis_host_log__"
    "__vis_host_stream_open__" "__vis_host_stream_poll__" "__vis_host_stream_close__"
    ;; Task observers validate incoming records on a worker thread.
    "__vis_host_contract_problems__"
    ;; #507: answers nil to a thread, so the thread never reads the provider of a call.
    "__vis_host_tool_call_provider__"
    ;; The shell door accepts only a process capability admitted by this binding.
    "__vis_host_shell_task__"})

(defn- serve-host-call!
  "Serve only identities the host assigned to this connection. Worker claims do
   not authorize access to another worker's host bindings. This does not separate
   trust levels within one worker. Interrupts retain ownership of reply delivery."
  [peer message]
  (let [id
        (get message "id")

        caller
        (get message "session")

        ;; Guest-created threads have no runtime activation identity. Only the
        ;; doors in [[guest-thread-doors]] may use a trusted connection's assigned
        ;; namespace from such a thread, and each door limits what the call does.
        ;; Model workers and every other host op still refuse.
        guest-thread?
        (and (= "" caller)
             (true? (:trusted? peer))
             (contains? guest-thread-doors (get message "tool")))

        caller
        (if guest-thread?
          (try (get (json/read-json (str (get message "payload"))) "session")
               (catch Exception _ nil))
          caller)

        ^SocketChannel channel
        (:channel peer)

        reply
        (try (if (and (string? caller)
                       (lifecycle/live-grant? (or (nil? channel) (.isOpen channel))
                                             @(:host-sessions peer) caller))
               {"value"
                (binding [python-host/*guest-thread?* guest-thread?
                          python-host/*callback-call* (get message "call")]
                  (python-host/dispatch caller (get message "tool") (get message "payload")))}
               {"error" "Worker is not authorized for this host session"})
             (catch Exception e
               (tel/log! {:level :error :id ::host-callback-failed :error e}
                         "Python worker host callback failed")
               {"error" "Vis could not serve this Python host callback"}))]
    (when (child/claim-reply! peer id) (child/send-line! peer (assoc reply "id" id)))))

(defn- cancel-host-request!
  [peer {:strs [event id]}]
  (when (= "host_cancel" event)
    (let [[before after] (swap-vals! (:serving peer)
                                    #(if (= "_task_invoke" (get-in % [id :tool])) (dissoc % id) %))]
      (when-not (identical? before after)
        (.cancel ^Future (get-in before [id :task]) true)))))

(defn- fail-host-calls!
  "Release matching callbacks that still owe a reply."
  [peer matches? reason]
  (let [[before _] (swap-vals! (:serving peer) #(into {} (remove matches?) %))
        claimed (filter matches? before)]
    (doseq [[id {:keys [^Future task]}] claimed]
      (.cancel task true)
      (child/send-line! peer {"id" id "error" (str reason)}))
    (count claimed)))

;; The parent half

(defonce
  ^:private
  ^{:doc
    "worker key -> {:process :peer :log}. One entry per live worker: a
          SESSION's key gives that session its own interpreter, and the shared
          key is what everything not owned by a session runs in."}
  workers
  (atom {}))

(defonce ^:private worker-starts
  ;; Generation changes and worker publication share the `workers` lock.
  (atom {:generation 0 :stopping 0}))

(defonce
  ^:private
  ^{:doc
    "worker key -> 0-arg session policy fn. A session worker is refused until
          its launch policy exists; the shared trusted worker is deliberately absent."}
  worker-policy-fns
  (atom {}))

(defonce
  ^:private
  ^{:doc
    "worker key -> why its worker was retired. A retired key never restarts on
          its own: the fresh interpreter would carry the runtime but none of the
          session's tools, and the block that reached it would fail one call at a
          time. The mark lifts when the session is rebuilt (`configure!`) or
          disposed (`forget-policy!`)."}
  retired-workers
  (atom {}))

(defonce ^:private worker-locks
  ;; Count holders AND waiters so a key never gets two lifecycle locks. Entries
  ;; disappear after their last user; disposed sessions leave no lock registry.
  (atom {}))

(defn- with-worker-lock
  "Serialize one worker's lifecycle, never another worker's startup or control.
   Requests can cancel while waiting; teardown must also run on an interrupted thread."
  [k interruptible? f]
  (let [^ReentrantLock gate (locking worker-locks
                              (let [entry (or (get @worker-locks k)
                                              {:lock (ReentrantLock.) :users 0})]
                                (swap! worker-locks assoc k (update entry :users #(inc (long %))))
                                (:lock entry)))]
    (try (if interruptible? (.lockInterruptibly gate) (.lock gate))
         (try (f) (finally (.unlock gate)))
         (finally (locking worker-locks
                    (swap! worker-locks (fn [locks]
                                          (let [users (long (get-in locks [k :users]))]
                                            (if (= 1 users)
                                              (dissoc locks k)
                                              (assoc-in locks [k :users] (dec users)))))))))))

(def shared-key
  "The worker for Python that belongs to no single session: extension files
   loading at startup, whose REGISTRATION is the gateway's and not a session's."
  "shared")

(defrecord ^:private TrustedExtensionWorker [session packages])

(defn extension-worker-key
  "Host-owned worker identity for a session's trusted extensions, not its sandbox.
   The key is never accepted from Python or reconstructed from a wire payload.
   A declared project's package directory is immutable startup data, not a later
   sys.path override; nil keeps the shared-package default."
  ([session] (->TrustedExtensionWorker session nil))
  ([session packages]
   (->TrustedExtensionWorker session
                             (some-> packages
                                     io/file
                                     .getCanonicalPath))))

(defonce ^:private closed-extension-sessions
  ;; New sandboxes have new keys. A caller can keep an old key after teardown.
  (atom #{}))

(defn extension-session-closed?
  "True after teardown closes admission for the sandbox key `session`."
  [session]
  (contains? @closed-extension-sessions session))

(defn close-extension-admission!
  "Refuse new work for every trusted worker of `session`, including a caller
   that already selected a peer. Call this before stopping any worker."
  [session]
  (locking closed-extension-sessions
    (swap! closed-extension-sessions conj session))
  nil)

(defn- check-extension-admission! [k]
  (when (and (instance? TrustedExtensionWorker k) (extension-session-closed? (:session k)))
    (throw (ex-info "Python extension session is no longer running"
                    {:type :vis/python-extension-session-closed :worker k}))))

(defn- with-extension-admission! [k f]
  (if (instance? TrustedExtensionWorker k)
    (locking closed-extension-sessions
      (check-extension-admission! k)
      (f))
    (f)))

(defn- request-meta [k]
  (cond-> {:task task/*task*}
    (instance? TrustedExtensionWorker k) (assoc :admit! #(with-extension-admission! k %))))

(defn- trusted-worker? [k] (or (= k shared-key) (instance? TrustedExtensionWorker k)))

(defn- worker-role
  "What a worker with key `k` runs, for logs that count workers and their memory."
  [k]
  (cond (= k shared-key) "shared"
        (and (instance? TrustedExtensionWorker k) (:packages k)) "extension-packages"
        (instance? TrustedExtensionWorker k) "extension"
        :else "sandbox"))

(defn- worker-jvm-options
  "Keep runtime flags, not the parent's recording, repository or diagnostic destinations.
   Worker diagnostic files belong to its own writable log directory."
  [options]
  (remove #(or (str/starts-with? % "-XX:StartFlightRecording")
               (str/starts-with? % "-XX:FlightRecorderOptions")
               (str/starts-with? % "-XX:ErrorFile=")
               (str/starts-with? % "-XX:HeapDumpPath="))
    options))

(defn- child-argv
  "Prefer the selected runtime's packaged worker, including from a JVM host.
   A source-only runtime uses its Java entrypoint; native Vis requires the executable.
   Source roots are the same pre-confinement snapshot used by the boot policy."
  ([library socket guest-dir run-directory runtime-roots]
   (child-argv library socket guest-dir run-directory runtime-roots nil))
  ([library socket guest-dir run-directory runtime-roots scratch]
   (let [arguments (into [socket "--resolved-sources"] (conj runtime-roots guest-dir))
         tmp-option (when scratch [(str "-Djava.io.tmpdir=" scratch)])]
     (if-let [executable (runtime/resolve-worker {:path library})]
       (into (into [executable (str "-Duser.home=" (System/getProperty "user.home"))] tmp-option)
             arguments)
       (if (util/native-image?)
         (throw (ex-info "The Python runtime archive has no worker executable"
                         {:type :vis/python-worker-missing}))
         (vec (concat
                [(str (System/getProperty "java.home") File/separator "bin" File/separator "java")]
                (worker-jvm-options (.getInputArguments (ManagementFactory/getRuntimeMXBean)))
                tmp-option
                [(str "-XX:ErrorFile=" (io/file run-directory "jvm-crash-%p.log"))
                 (str "-XX:HeapDumpPath=" (io/file run-directory "jvm-heap.hprof")) "-cp"
                 (System/getProperty "java.class.path") "com.blockether.vispython.Worker"]
                arguments)))))))

(defn- worker-dir
  ^File [stamp]
  (doto (io/file (paths/ensure-log-date-dir!) (str "pyext-" stamp)) (.mkdirs)))

(defn- prune-empty-run-dir!
  "Delete a stopped worker's run directory when every file in it is empty.
   Output, hang evidence or a crash file keeps the directory for diagnosis."
  [^Process process ^File log]
  (when-let [^File dir (and log (not (.isAlive process)) (.getParentFile log))]
    (let [files (vec (.listFiles dir))]
      (when (every? (fn [^File file]
                      (and (.isFile file) (zero? (.length file))))
                    files)
        (doseq [^File file files]
          (.delete file))
        (.delete dir)))))

(defn- prune-run-dir-on-exit!
  "Prune the run directory on every exit of `process`, also a crash or a forced
   kill after `stop-worker!` returned."
  [^Process process ^File log]
  (.thenRun (.onExit process)
            ^Runnable
            (fn []
              (try (prune-empty-run-dir! process log) (catch Throwable _ nil)))))

(defn configure!
  "Register the live session policy used whenever worker `k` starts or restarts.
   Must happen before the first interpreter request; a missing policy fails closed.
   A session being (re)built under a key that was retired is that key's new life."
  [k policy-fn]
  (when (or (trusted-worker? k) (not (ifn? policy-fn)))
    (throw (ex-info "A session Python worker requires a launch policy"
                    {:type ::worker-policy-missing :worker k})))
  (swap! worker-policy-fns assoc k policy-fn)
  (swap! retired-workers dissoc k)
  k)

(defn- launch-policy!
  [k run-directory control-socket boot-read-paths]
  (when-not (trusted-worker? k)
    (let [policy-fn
          (get @worker-policy-fns k)

          policy
          (when policy-fn (policy-fn))]

      (when-not policy
        (throw (ex-info "A session Python worker has no live launch policy"
                        {:type ::worker-policy-missing :worker k})))
      (let [host-paths {:run-directory (str run-directory)
                        :control-socket (str control-socket)
                        :boot-read-paths (vec boot-read-paths)}]
        (process-jail/runtime-worker-policy policy host-paths host-paths)))))

(defn- boot-read-paths
  "Existing working directory, JVM classpath, Java home, package cache, runtime
   tree and Vis guest modules needed before the child can connect. They are
   read-only, not session roots."
  [library guest-dir runtime-roots packages]
  (->> (concat [(System/getProperty "user.dir") (System/getProperty "java.home") packages
                (Locations/sourcesDir) guest-dir]
               runtime-roots
               (str/split (System/getProperty "java.class.path" "")
                          (re-pattern (java.util.regex.Pattern/quote File/pathSeparator)))
               (when library
                 [(some-> library
                          io/file
                          .getParentFile
                          .getParentFile
                          .getAbsolutePath)]))
       (remove str/blank?)
       (map #(.getCanonicalPath (io/file %)))
       distinct
       vec))

(defn- drain-output!
  "Drain process output without buffering; startup and hang evidence stays visible while alive."
  [^Process process ^File log]
  (let [thread (Thread. ^Runnable
                        (fn []
                          (try (with-open [out (FileOutputStream. log true)]
                                 (io/copy (.getInputStream process) out))
                               (catch Throwable _ nil)))
                        "vis-python-worker-log")]
    (.setDaemon thread true)
    (.start thread)
    thread))

(def ^:private START_LIMIT_MS
  "Maximum time for one worker start. The spawn, the connection and the first
   exchange share it."
  60000)

(defn- start-deadline
  "The `System/nanoTime` value at which a start that began at `start-ns` must end."
  ^long [^long start-ns]
  (+ start-ns (* 1000000 (long START_LIMIT_MS))))

(defn- ms-until
  "Milliseconds from now to `deadline`, a `System/nanoTime` value. Never negative."
  ^long [^long deadline]
  (max 0 (quot (- deadline (System/nanoTime)) 1000000)))

(defn- await-worker-connection
  "Wait only while the child can still connect. No blocked accept future survives
   an early child exit or a startup timeout. The selector bounds exit detection.
   `deadline` is a `System/nanoTime` value, by default the start limit from now.
   That clock is monotonic, so a host sleep does not use the limit up."
  ([server process] (await-worker-connection server process (start-deadline (System/nanoTime))))
  ([^ServerSocketChannel server ^Process process deadline]
   (.configureBlocking server false)
   (with-open [selector (Selector/open)]
     (.register server selector SelectionKey/OP_ACCEPT)
     (loop []

       (when (.isInterrupted (Thread/currentThread))
         (throw (InterruptedException. "Python worker startup interrupted")))
       (or (.accept server)
           (when (and (.isAlive process) (neg? (- (System/nanoTime) (long deadline))))
             (.select selector 100)
             (.clear (.selectedKeys selector))
             (recur)))))))

(defonce
  ^{:private true
    :tag ExecutorService
    :doc
    "Threads that start worker processes. A thread here never ends: on Linux a
     confined child gets a signal when the thread that started it ends
     (`--die-with-parent`, `PR_SET_PDEATHSIG`), so the child would stop with it.
     Each start gets a free thread or a new one, so one spawn that does not
     return cannot delay another."}
  spawn-threads
  (ThreadPoolExecutor. 0
                       Integer/MAX_VALUE
                       Long/MAX_VALUE
                       TimeUnit/NANOSECONDS
                       (SynchronousQueue.)
                       (reify
                         ThreadFactory
                           (newThread [_ task]
                             (doto (Thread. task "vis-python-worker-spawn") (.setDaemon true))))))

(defn- discard!
  "Destroy a process that no caller owns. Nothing reads its output to the end, so
   close the stream here: it holds a descriptor until then."
  [^Process process]
  (.destroyForcibly process)
  (try (.close (.getInputStream process)) (catch Throwable _ nil)))

(defn- spawn-within!
  "Answer the process of `spawn`, a function of no arguments, or throw when it
   does not return before `deadline`. The spawn is native code that an interrupt
   does not stop, so it runs on a thread of `spawn-threads`. A process that
   arrives after the caller left is destroyed."
  [spawn deadline]
  (let [claim
        (atom ::waiting)

        ^Callable start
        (bound-fn []
                  (let [^Process process (spawn)]
                    (when-not (compare-and-set! claim ::waiting process) (discard! process))
                    process))

        task
        (.submit spawn-threads start)]

    (try (let [process (deref task (ms-until deadline) ::timed-out)]
           (when (= ::timed-out process)
             (throw (ex-info "the python worker did not start"
                             {:type :vis/python-worker :reason :spawn-timeout})))
           process)
         (catch ExecutionException e (throw (or (.getCause e) e)))
         (catch Throwable t
           (when-not (compare-and-set! claim ::waiting ::abandoned)
             (discard! @claim))
           (throw t)))))

(def ^:private STACK_CONTROL_MS
  "Maximum wait for a stack-control exchange, including a blocked socket write."
  200)

(defn- stack-control!
  [peer message]
  (let [control (cancellation/worker-future "vis-python-stack-control"
                                            #(child/request! peer message)
                                            {:platform? true})]
    (try (let [reply (deref control STACK_CONTROL_MS ::timed-out)]
           (if (= ::timed-out reply)
             {:status :timed-out}
             (case (get reply "status")
               "ready"
               {:status :ready}

               "written"
               {:status :written}

               "unavailable"
               {:status :unavailable}

               "busy"
               {:status :busy}

               "failed"
               {:status :failed}

               {:status :failed :reason :invalid-reply})))
         (catch ExecutionException _ {:status :failed :reason :control-failed})
         (finally (future-cancel control)))))

(declare stop!)

(defonce ^:private stop-on-exit
  ;; One JVM hook for every host. A worker that outlives this process only sees EOF
  ;; and exits alone, so the children in its process group keep running. `stop!`
  ;; kills each worker's whole group. A hook added during shutdown is refused.
  (delay (try (.addShutdownHook (Runtime/getRuntime)
                                (Thread. ^Runnable
                                         (fn []
                                           (stop!))
                                         "vis-python-workers-stop"))
              (catch IllegalStateException _ nil))))

(def ^:private MAX_SOCKET_PATH_BYTES
  "The portable AF_UNIX path limit: macOS has 104 bytes of `sun_path`, and the JDK
   takes two bytes fewer."
  102)

(defn- fits-socket-path?
  [path]
  (<= (alength (.getBytes (str path) StandardCharsets/UTF_8)) (long MAX_SOCKET_PATH_BYTES)))

(defn- refuse-runtime-dir!
  [setting reason]
  (throw (ex-info (str "VIS_RUNTIME_DIR "
                       (wire/json-str setting)
                       " "
                       reason
                       ". Python workers do not start until it names a private directory.")
                  {:type :vis/python-worker :runtime-dir setting})))

(defn- runtime-dir
  "[[paths/runtime-dir]], the parent of worker control directories. A refusal is
   a worker failure, so no worker starts and the error card names the reason."
  ^java.nio.file.Path []
  (try (paths/runtime-dir)
       (catch clojure.lang.ExceptionInfo e
         (let [{:keys [type runtime-dir reason]} (ex-data e)]
           (if (= :vis/runtime-dir type) (refuse-runtime-dir! runtime-dir reason) (throw e))))))

(defn- create-control-dir!
  "A new private directory for ONE worker's control socket. A short random name
   keeps concurrent workers and tasks apart and leaves room in the AF_UNIX limit.
   Mode 0700 keeps other users from connecting first. A set runtime directory must
   belong to this user."
  ^java.nio.file.Path []
  (let [task-dir
        (runtime-dir)

        parent
        (or task-dir (.toPath (io/file "/tmp")))

        private
        (into-array FileAttribute
                    [(PosixFilePermissions/asFileAttribute (PosixFilePermissions/fromString
                                                             "rwx------"))])

        dir
        (loop [attempt 0]
          (let [name (str "vis-py-" (subs (str (java.util.UUID/randomUUID)) 0 8))
                created (try (Files/createDirectory (.resolve parent name) private)
                             (catch FileAlreadyExistsException error
                               (when (>= attempt 15) (throw error))))]

            (or created (recur (inc attempt)))))]

    (when (and task-dir
               (not= (Files/getOwner dir (make-array LinkOption 0))
                     (Files/getOwner task-dir (make-array LinkOption 0))))
      (Files/deleteIfExists dir)
      (refuse-runtime-dir! (str task-dir) "belongs to another user"))
    dir))

(defn- socket-names
  "How the parent binds and the child dials `socket`, each within the AF_UNIX limit.
   An absolute path that fits serves both. A longer one is relative to each process'
   own directory: the JVM start directory for the bind, `child-dir` for the dial.
   Both name the same file: each is relative to a real directory."
  [^java.nio.file.Path socket ^String child-dir]
  (if (fits-socket-path? socket)
    {:bind (str socket) :dial (str socket)}
    (let [real
          (.resolve (.toRealPath (.getParent socket) (make-array LinkOption 0))
                    (.getFileName socket))

          from
          (fn [^java.nio.file.Path base]
            (str (.relativize (.toRealPath base (make-array LinkOption 0)) real)))

          names
          {:bind (from (.toAbsolutePath (Path/of "" (make-array String 0))))
           :dial (from (Path/of child-dir (make-array String 0)))}]

      (when-not (every? fits-socket-path? (vals names))
        (throw (ex-info (str "The Python worker control socket " socket
                             " is longer than " MAX_SOCKET_PATH_BYTES
                             " bytes, also relative to the working"
                             " directory. Set VIS_RUNTIME_DIR to a shorter directory.")
                        {:type :vis/python-worker :socket (str socket)})))
      names)))

(defn- bind-control!
  "Bind `server` at `name`, or fail closed with the socket in the error."
  [^ServerSocketChannel server ^String name ^java.nio.file.Path socket]
  (try (.bind server (UnixDomainSocketAddress/of name))
       (catch IOException error
         (throw (ex-info (str "The Python worker control socket " socket
                              " cannot bind: " (ex-message error)
                              ". Start Vis from the directory in -Duser.dir,"
                              " or set VIS_RUNTIME_DIR to a shorter directory.")
                         {:type :vis/python-worker :socket (str socket)}
                         error)))))

(defn start-runtime-peer!
  "Start a verified guest with the session jail and the worker control transport."
  [base-policy cwd boot-paths argv extra-environment serve]
  (when-not base-policy
    (throw (ex-info "A session worker requires a launch policy" {})))
  @stop-on-exit
  (let [control-dir (create-control-dir!)
        socket (.resolve control-dir "control.sock")
        directory (or cwd (str control-dir))
        deadline (start-deadline (System/nanoTime))
        paths {:run-directory (str control-dir) :control-socket (str socket) :boot-read-paths boot-paths}
        process-ref (volatile! nil)]
    (try
      (let [names (socket-names socket directory)
            policy (process-jail/runtime-worker-policy base-policy paths paths)]
        (with-open [server (ServerSocketChannel/open StandardProtocolFamily/UNIX)]
          (bind-control! server (:bind names) socket)
          (let [^Process process (spawn-within!
                                   #(process-jail/spawn! (argv (:dial names)) directory policy
                                      {:merge-stderr? true :extra-environment extra-environment})
                                   deadline)]
            (vreset! process-ref process)
            (try
              ;; Only the control channel can report block output. Do not retain
              ;; process output, which could contain data the model did not print.
              (.start (.newThread (util/daemon-thread-factory "vis-runtime-worker-output")
                                  ^Runnable
                                  #(try (with-open [in (.getInputStream process)]
                                          (.transferTo in (java.io.OutputStream/nullOutputStream)))
                                        (catch IOException _ nil))))
              (if-let [accepted (await-worker-connection server process deadline)]
                (let [peer (child/peer-over accepted)
                      thread (.newThread (util/daemon-thread-factory "vis-runtime-worker-pump")
                                         ^Runnable
                                         #(child/pump! peer serve (constantly "The runtime worker stopped.")))]
                  (.start thread)
                  {:process process :peer peer :deadline deadline
                   :close! (fn [] (try (.close ^SocketChannel (:channel peer))
                                       (finally (.destroyForcibly process))))})
                (throw (ex-info "The runtime worker did not connect."
                         {:exit (when-not (.isAlive process) (.exitValue process))})))
              (catch Throwable t (discard! process) (throw t))))))
      (finally
        (Files/deleteIfExists socket)
        (if-let [^Process process @process-ref]
          (.thenRun (.onExit process) ^Runnable #(Files/deleteIfExists control-dir))
          (Files/deleteIfExists control-dir))))))

(defn- start!
  "Start `k` behind its live session policy and answer it connected. The parent
   binds first; the run directory is the worker's only host-owned writable grant."
  [k]
  @stop-on-exit
  (let [stamp
        (str (discovery/current-pid)
             "-" (util/now-ms)
             "-" (subs (str (java.util.UUID/randomUUID)) 0 8))

        ;; Keep logs under HOME, but not the AF_UNIX endpoint: home paths can
        ;; exceed the portable 104-byte limit. The endpoint is in /tmp, or in the
        ;; task runtime directory (#423); remove it after the handshake.
        control-dir
        (create-control-dir!)

        dir
        (worker-dir stamp)

        socket
        (.toFile (.resolve control-dir "control.sock"))

        log
        (io/file dir "worker.log")

        ;; #420: the child starts in user.dir, which the boot policy grants.
        child-dir
        (System/getProperty "user.dir")]

    (with-open [server (ServerSocketChannel/open StandardProtocolFamily/UNIX)]
      (try
        (let [start-ns (System/nanoTime)
              deadline (start-deadline start-ns)
              names (socket-names (.toPath socket) child-dir)
              _ (bind-control! server (:bind names) (.toPath socket))
              library (try (python-runtime/ensure-library!)
                           (catch Throwable t
                             (tel/log! {:level :debug
                                        :id ::no-library-to-hand-over
                                        :data {:error (ex-message t)}})
                             nil))
              declared (when (instance? TrustedExtensionWorker k) (:packages k))
              ;; #377: create only shared packages. A created project site-packages
              ;; leaves an invalid .venv that uv rejects on every /reload.
              packages (if declared
                         (let [dir (io/file declared)]
                           (when-not (.isDirectory dir)
                             (throw (ex-info (str "Extension packages directory " declared
                                                  " does not exist. Run /reload to prepare"
                                                  " the extension environment.")
                                             {:type :vis/python-worker :packages declared})))
                           dir)
                         (some-> (runtime/packages-dir)
                                 io/file))
              _ (when (and packages (not declared))
                  (Files/createDirectories (.toPath packages)
                                           (make-array java.nio.file.attribute.FileAttribute 0)))
              guest-dir (guest-source-dir)
              sdk-dir (sdk-root)
              ;; The interpreter treats its startup import paths as read-only roots.
              runtime-roots (cond-> (vec (Sources/roots)) sdk-dir (conj sdk-dir))
              policy (launch-policy! k
                                     (.getAbsolutePath dir)
                                     (.getAbsolutePath socket)
                                     (boot-read-paths library
                                                      guest-dir
                                                      runtime-roots
                                                      (some-> packages
                                                              .getCanonicalPath)))
              policy (cond-> policy
                       (and policy sdk-dir) (update :deny-write (fnil conj []) sdk-dir))
              ;; #455: a confined worker gets a scrubbed environment. The packaged worker
              ;; can be an older build, so the host names its state directories.
              extra (cond-> {"VIS_PYTHON_TLS_STRICT" (str (python-runtime/tls-strict?))
                             Locations/HOME_ENV (paths/vis-home)
                             Locations/PYCACHE_PREFIX_ENV (Locations/pycachePrefix)}
                      packages
                      (assoc Locations/PACKAGES_ENV (.getCanonicalPath packages))

                      library
                      (assoc runtime/native-path-env (str library)))]

          (spit log "" :append true)
          (let [^Process process
                ;; #420: start in user.dir, which the boot policy grants. A host can set
                ;; -Duser.dir apart from its process directory, which the jail does not grant.
                (spawn-within! #(process-jail/spawn!
                                  (child-argv library (:dial names) guest-dir dir runtime-roots
                                              (:session/scratch policy))
                                  child-dir
                                  policy
                                  {:extra-environment extra :merge-stderr? true})
                               deadline)
                _ (drain-output! process log)
                _ (prune-run-dir-on-exit! process log)
                accepted (await-worker-connection server process deadline)]

            (when-not accepted
              (.destroy process)
              (throw (ex-info "the python worker did not start"
                              {:type :vis/python-worker :log (.getAbsolutePath log)})))
            (let [peer (assoc (child/peer-over accepted)
                         :host-sessions (atom #{})
                         :trusted? (trusted-worker? k))
                  state {:process process :peer peer :log log}
                  thread (Thread. ^Runnable
                                  #(child/pump! peer
                                                (with-meta serve-host-call!
                                                  {:receive-event! (partial cancel-host-request! peer)})
                                                (fn []
                                                  (str "the python worker exited; see "
                                                       (.getAbsolutePath log))))
                                  "vis-python-extension-pump")]

              (.setDaemon thread true)
              (.start thread)
              (try
                ;; #194: preserve the host's pinned import order before install-runtime.
                ;; Bootstrap already uses these roots without extracting bundled sources.
                (child/request!
                  peer
                  {"op" "exec"
                   "session" runtime/default-session
                   "code" (str "import json, sys\n__vis_runtime_roots__ = json.loads("
                               (python-runtime/source-string (util/json-str runtime-roots))
                               ")\nsys.path[:] = __vis_runtime_roots__ + [p for p in sys.path"
                               " if p not in __vis_runtime_roots__]\n"
                                (when sdk-dir (sdk-root-source sdk-dir)))}
                  (ms-until deadline))
                (tel/log! {:level :info
                           :id ::started
                           :data {:pid (.pid process)
                                  :role (worker-role k)
                                  ;; The session, `::spare` or "shared": which caller holds it.
                                  :owner (str
                                           (if (instance? TrustedExtensionWorker k) (:session k) k))
                                  :start-ms (quot (- (System/nanoTime) start-ns) 1000000)}}
                          (str "python worker pid " (.pid process)))
                ;; The runtime retains a private sink before interpreter confinement.
                ;; No trace is emitted until retirement requests one for this process.
                (let [path (.getAbsolutePath (io/file dir "python-stacks.log"))
                      setup (stack-control! peer {"op" "stack_diagnostics" "code" path})]

                  (assoc state
                    :python-stacks (cond-> setup
                                     (= :ready (:status setup))
                                     (assoc :path path))))
                (catch Throwable error (.destroy process) (throw error))))))
        (finally (Files/deleteIfExists (.toPath socket)) (Files/deleteIfExists control-dir))))))

(defn- alive? [state] (and state (.isAlive ^Process (:process state))))

(def ^:dynamic *keep-children?*
  "True while a stop only puts a session to sleep, such as an idle sandbox. Such a
   stop ends the worker process but keeps the processes that it started. They stay
   in [[kept-children]] until [[stop!]]. Every other stop ends the whole tree."
  false)

(defonce ^:private kept-children
  ;; ProcessHandle of each process that a sleeping worker left running. `stop!`
  ;; ends them and their descendants. A handle checks the start time, so a reused
  ;; pid is never signalled.
  (atom #{}))

(defn- process-tree
  "Every descendant of `handle` that is alive now, also one that left the process
   group with `setsid`. A process started after this call is not in it."
  [^ProcessHandle handle]
  (try (with-open [stream (.descendants handle)]
         (vec (iterator-seq (.iterator stream))))
       (catch Throwable _ [])))

(defn- end-processes!
  "Send SIGTERM to each of `handles`, wait at most `wait-ms` for all, then send
   SIGKILL to each one that is still alive."
  [handles wait-ms]
  (doseq [^ProcessHandle handle handles]
    (try (.destroy handle) (catch Throwable _ nil)))
  (let [deadline (+ (long (util/now-ms)) (long wait-ms))]
    (doseq [^ProcessHandle handle handles]
      (try (.get (.onExit handle) (max 0 (- deadline (long (util/now-ms)))) TimeUnit/MILLISECONDS)
           (catch Throwable _ nil))))
  (doseq [^ProcessHandle handle handles]
    (try (when (.isAlive handle) (.destroyForcibly handle)) (catch Throwable _ nil))))

(defn- stop-state!
  "Stop one started worker process. Closing the socket releases every pending
   parent call; a child that does not leave promptly is force-killed. Without
   [[*keep-children?*]], also end every process that the worker started."
  [state]
  (when-let [grants (:host-sessions (:peer state))]
    (reset! grants nil))
  ;; Lifecycle cancellation is explicit, not an authorization or crash error.
  (let [[pending _] (reset-vals! (:pending (:peer state)) {})]
    (doseq [[_ waiting] pending]
      (deliver waiting
               (child/lifecycle-stop-reply
                 "Python worker stopped by session lifecycle cancellation"))))
  (let [^Process process
        (:process state)

        ;; A JailedProcess has no handle once its process is gone.
        ^ProcessHandle handle
        (try (.toHandle process) (catch Throwable _ nil))

        ;; Take the tree before the worker dies: its orphans move to init.
        tree
        (if handle (process-tree handle) [])]

    (try (.close ^SocketChannel (:channel (:peer state))) (catch Throwable _ nil))
    (if *keep-children?*
      (do (swap! kept-children (fn [kept]
                                 (into (into #{} (filter #(.isAlive ^ProcessHandle %)) kept) tree)))
          ;; EOF ends the worker alone. Signal its pid, never its process group.
          (when handle
            (try (when-not (.waitFor process 200 TimeUnit/MILLISECONDS)
                   (.destroy handle)
                   (when-not (.waitFor process 200 TimeUnit/MILLISECONDS)
                     (.destroyForcibly handle)))
                 (catch Throwable _ (try (.destroyForcibly handle) (catch Throwable _ nil))))))
      (do (.destroy process)
          (try (when-not (.waitFor process 200 TimeUnit/MILLISECONDS) (.destroyForcibly process))
               (catch Throwable _ (try (.destroyForcibly process) (catch Throwable _ nil))))
          ;; A process that left the group with `setsid` gets no group signal.
          (end-processes! tree 200)))
    (try (prune-empty-run-dir! process (:log state)) (catch Throwable _ nil))))

(defonce ^:private spare-warmup
  ;; Python that a spare trusted worker runs before its first context. Nil keeps no spares.
  (atom nil))

(defonce ^:private spares
  ;; Package directory (nil for the shared packages) -> future of one warm trusted worker.
  (atom {}))

(def ^:private spare-session
  "The namespace in which a spare worker warms up. It is closed before the first context."
  "__vis_spare__")

(defn- warm-up!
  "Import the runtime of `peer` in a throwaway namespace and run `code` there, so the
   first real context only binds a session (#407)."
  [peer code]
  (try (child/request! peer {"op" "install_runtime" "session" spare-session})
       (when code (child/request! peer {"op" "exec" "session" spare-session "code" code}))
       (finally (child/request! peer {"op" "close" "session" spare-session}))))

(defn- start-spare!
  "Start and warm a trusted worker for `packages` in the background: it imports the
   runtime and runs the warm-up, so its first context only binds a session (#407)."
  [packages]
  (future (let [state (start! (->TrustedExtensionWorker ::spare packages))]
            (try (warm-up! (:peer state) @spare-warmup)
                 state
                 (catch Throwable t (stop-state! state) (throw t))))))

(defonce ^:private spare-dirs
  ;; Package directories that keep a spare: those of the loaded extensions. Only
  ;; `keep-spares!` and `retain-spares!` write it, under the `spares` lock.
  (atom #{}))

(defn- refill-spare!
  "Keep one spare for `packages` while spares are on and a loaded extension uses `packages`."
  [packages]
  (locking spares
    (when (and @spare-warmup (contains? @spare-dirs packages) (not (contains? @spares packages)))
      (swap! spares assoc packages (start-spare! packages)))))

(declare stop-spares!)

(defn- await-spare
  "The state of `spare`, or nil when it failed or is not ready in the start limit.
   The caller took `spare` out of `spares`, so nothing else can stop it: a spare
   that the caller does not get is stopped in the background."
  [spare]
  (let [state (try (deref spare START_LIMIT_MS ::not-ready)
                   (catch InterruptedException e (stop-spares! [spare]) (throw e))
                   (catch Throwable _ nil))]
    (if (= ::not-ready state) (do (stop-spares! [spare]) nil) state)))

(defn- take-spare!
  "The warm spare for the trusted extension worker `k`, or nil. Every request for
   such a worker keeps one new spare ready for the next context."
  [k]
  (when (and @spare-warmup (instance? TrustedExtensionWorker k) (not= ::spare (:session k)))
    (let [packages
          (:packages k)

          spare
          (locking spares
            (let [spare (get @spares packages)]
              (swap! spares dissoc packages)
              spare))]

      (refill-spare! packages)
      (let [state (when spare (await-spare spare))]
        (if (alive? state) state (when state (stop-state! state)))))))

(defn- stop-spares!
  "Stop the spare futures `stopped` in the background, also one still starting."
  [stopped]
  (doseq [spare stopped]
    (future (when-let [state (try @spare (catch Throwable _ nil))]
              (stop-state! state)))))

(defn retain-spares!
  "Keep spares only for `packages`, the package directories of the loaded extensions
   (nil names the shared packages), while spares are on. Stop each other spare: an
   updated extension must not leave a warm worker for its old directory."
  [packages]
  (let [dirs
        (into #{} (map #(:packages (extension-worker-key nil %))) packages)

        stopped
        (locking spares
          (when @spare-warmup
            (reset! spare-dirs dirs)
            (let [[old _] (swap-vals! spares select-keys dirs)]
              (vals (apply dissoc old dirs)))))]

    (stop-spares! stopped)
    (doseq [dir dirs]
      (refill-spare! dir))
    nil))

(defn keep-spares!
  "Keep one warm trusted worker ready for each package directory in `packages` (nil
   names the shared packages). `warmup` is Python that runs in a spare before its first
   context; nil stops every spare. A gateway calls this at start and
   [[retain-spares!]] after each extension load; tests and one-shot commands keep none."
  [warmup packages]
  (let [stopped (locking spares
                  (reset! spare-warmup warmup)
                  (when-not warmup
                    (reset! spare-dirs #{})
                    (let [[old _] (reset-vals! spares {})]
                      (vals old))))]
    (stop-spares! stopped)
    (when warmup (retain-spares! packages))
    nil))

(defn worker-live?
  "True when `k` already owns a live worker; never starts one."
  [k]
  (boolean (alive? (get @workers k))))

(defn worker-lost?
  "True when `k` was retired, or its started worker exited; never starts one.
   A key that never started a worker is not lost."
  [k]
  (boolean (or (contains? @retired-workers k)
               (when-let [state (get @workers k)]
                 (not (alive? state))))))

(def ^:private READY_REPLY_MS
  "Maximum between-turn wait for an existing worker to enter its Python namespace."
  5000)

(defn- start-ready-probe
  "Start one readiness request to the existing worker of `k` in namespace `session`.
   Nil when `k` has no live worker that is not retired."
  [k session]
  (when-let [state (get @workers k)]
    (when (and (alive? state) (not (contains? @retired-workers k)))
      {:k k
       :state state
       :reply
       (cancellation/worker-future
         "vis-python-readiness"
         (bound-fn [] (child/request! (:peer state) {"op" "eval" "session" session "code" "True"}))
         {:platform? true})})))

(defn workers-ready?
  "Can each existing worker in `probes`, pairs of a worker key and a namespace,
   enter its namespace before a new turn starts?

   Process liveness alone does not prove the interpreter can acquire its GIL.
   The requests run at the same time under one deadline, so two workers wait no
   longer than one. Bound the entire exchange, including a blocked socket write.
   Only call between turns: a running block may legitimately occupy the
   interpreter for minutes. Never starts or replaces a worker; the engine owns
   recovery after a false result. Caller cancellation propagates instead of
   declaring a healthy worker broken."
  [probes]
  (let [started
        (mapv (fn [[k session]]
                (start-ready-probe k session))
              probes)

        ;; Monotonic, so a host sleep during the probes does not use up the wait.
        deadline
        (+ (System/nanoTime) (* (long READY_REPLY_MS) 1000000))]

    (try (every? (fn [probe]
                   (boolean (when probe
                              (try (and (= "True"
                                           (deref
                                             (:reply probe)
                                             (max 0 (quot (- deadline (System/nanoTime)) 1000000))
                                             ::not-ready))
                                        (identical? (:state probe) (get @workers (:k probe))))
                                   (catch ExecutionException _ false)))))
                 started)
         (finally (doseq [probe
                          started

                          :when probe]

                    (future-cancel (:reply probe)))))))

(defn worker-ready?
  "Can the existing worker of `k` enter `session` before a new turn starts? See
   [[workers-ready?]]."
  [k session]
  (workers-ready? [[k session]]))

(defn worker-pids
  "PIDs of every live session or shared Python worker this process owns."
  []
  (->> (vals @workers)
       (keep (fn [state]
               (when (alive? state) (.pid ^Process (:process state)))))
       vec))

(defn worker-pid
  "PID of the live worker for `k`, or nil."
  [k]
  (when-let [state (get @workers k)]
    (when (alive? state) (.pid ^Process (:process state)))))

(defn- start-current? [generation]
  (let [current @worker-starts]
    (and (= generation (:generation current)) (zero? (long (:stopping current))))))

(defn- worker-stopping [k]
  (ex-info "Python worker shutdown interrupted startup"
           {:type :vis/python-worker-stopping :worker k}))

(defn- publish-worker! [k state generation]
  (when-not (locking workers
              (when (start-current? generation)
                (swap! workers assoc k state)))
    (binding [*keep-children?* false] (stop-state! state))
    (throw (worker-stopping k)))
  (when-let [context (cond (instance? TrustedExtensionWorker k) (:session k)
                           (and (string? k) (not= k shared-key)) k)]
    (.thenRun (.onExit ^Process (:process state))
              ^Runnable
              (fn []
                (with-worker-lock k false
                  (fn []
                    (when (identical? state (get @workers k))
                      (task/sweep! (python-host/task-session context) :worker-death
                                    (python-host/prior-shells context) (python-host/task-admission context))))))))
  state)

(defn- with-worker-start-lock [k f]
  (let [{:keys [generation stopping]} @worker-starts]
    (when (pos? (long stopping)) (throw (worker-stopping k)))
    (with-worker-lock k true
      (fn []
        (when-not (start-current? generation) (throw (worker-stopping k)))
        (f generation)))))

(defn- live
  "Start a worker only for a new key. A dead or retired worker has lost its
   namespace and host bindings; only a rebuilt environment may replace it."
  [k]
  (with-worker-start-lock
    k
    (fn [generation]
      (let [state
            (with-extension-admission! k #(get @workers k))

            reason
            (or (get @retired-workers k)
                (when (and state (not (alive? state))) "exited unexpectedly"))]

        (when reason
          (swap! retired-workers assoc k reason)
          (throw (ex-info
                   (str "this session's Python worker was retired (" reason
                        "). Its sandbox — every variable, import and tool — is gone until "
                        "the next turn starts a fresh one; finish this turn with what you have.")
                   {:type :vis/python-worker-retired :worker k :reason reason})))
        (or state
            (let [started (or (take-spare! k) (start! k))]
              (publish-worker! k started generation)))))))

(defn start-worker!
  "Start the worker for `k` before its first request, so that independent
   workers can start in parallel. Never replaces a dead or retired worker."
  [k]
  (live k)
  nil)

(defn prestart-worker!
  "Start the worker for `k` before anything asks for it, and run `warmup` Python in a
   throwaway namespace of it. Its first context then skips those imports and compiles.
   The start and the warm-up hold the lock of `k`, and the worker is published only
   after its warm-up. A caller that asks for `k` meanwhile waits, because a warm-up
   that runs next to an extension load breaks that load. An existing worker, also a
   dead or retired one, is left as it is."
  [k warmup]
  (with-worker-start-lock k
    (fn [generation]
      (when-not (with-extension-admission! k #(or (get @workers k) (get @retired-workers k)))
        (let [started (or (take-spare! k) (start! k))]
          (try (warm-up! (:peer started) warmup)
               (catch Throwable t (stop-state! started) (throw t)))
          (publish-worker! k started generation)))))
  nil)

(def ^:private INTERRUPT_REPLY_MS
  "Maximum wait for the whole interrupt exchange, including socket writes."
  1000)

(defn- ask
  [k op session code & [call]]
  (let [peer
        (:peer (live k))

        installing?
        (= "install_runtime" op)

        sessions
        (:host-sessions peer)

        newly-assigned?
        (and installing? (not (contains? @sessions session)))]

    ;; Assign before bootstrap can call the host; revoke before closing a namespace.
    (when installing? (swap! sessions #(when % (conj % session))))
    (when (= "close" op) (swap! sessions disj session))
    (try
      (child/request! peer
                      (with-meta (cond-> {"op" op "session" session}
                                   code (assoc "code" code)
                                   call (assoc "call" call))
                        (request-meta k)))
      (catch Throwable error (when newly-assigned? (swap! sessions disj session)) (throw error)))))

(defn install-runtime!
  [k session]
  (let [installed (ask k "install_runtime" session nil)]
    (ask k "exec" session (python-runtime/version-globals-python))
    installed))

(defn install-sync-tool! [k session tool-name] (ask k "install_sync_tool" session tool-name))

(defn install-tool! [k session tool-name] (ask k "install_tool" session tool-name))

(defn install-module! [k session module] (ask k "install_module" session module))

(defn- run-call [k op session code]
  (let [[ctx call] python-host/*driver-call*]
    (ask k op session code (if (= ctx session) call (task/call-id)))))

(defn exec! [k session code] (run-call k "exec" session code))

(defn run [k session code] (run-call k "run" session code))

(defn run-block [k session code] (run-call k "run_block" session code))

(defn eval-str [k session code] (run-call k "eval" session code))

(defn close-session! [k session] (ask k "close" session nil))

(defn pending-replies
  "Snapshot the replies still owed by `k`, without starting a worker. These settle
   only when the guest replies or exits, even if its host caller was cancelled."
  [k]
  (some-> (get @workers k)
          :peer
          :pending
          deref
          vals
          vec))

(defn- matching-replies [peer matches?]
  (into [] (keep (fn [[id active]]
                   (when (matches? active) (get @(:pending peer) id))))
        (get-in @(:rpc-state peer) [:outbound :active])))

(defn pending-call-replies
  "The replies still owed by one invocation; never include background work."
  [k call]
  (when-let [peer (:peer (get @workers k))]
    (matching-replies peer #(= call (:call %)))))

(defn pending-task-replies
  "The trusted extension replies still owed by the selected Tasks of this worker."
  [k tasks]
  (into [] (mapcat (fn [[key {:keys [peer]}]]
                     (when (and (instance? TrustedExtensionWorker key) (= k (:session key)))
                       (matching-replies peer #(contains? tasks (:task %))))))
        @workers))

(defn task-replies
  "The replies that Tasks still wait for from the trusted workers of sandbox `session`,
   as `[task reply]` pairs. `task` is the `[session id]` of the Task."
  [session]
  (into [] (mapcat (fn [[key {:keys [peer]}]]
                     (when (and peer (instance? TrustedExtensionWorker key) (= session (:session key)))
                       (keep (fn [[id {:keys [task]}]]
                               (when-let [reply (when task (get @(:pending peer) id))]
                                 [task reply]))
                             (get-in @(:rpc-state peer) [:outbound :active])))))
        @workers))

(defn- interrupt-request!
  "Interrupt the current worker for `session` without starting a replacement.
   Fail its host calls too, so a guest parked in one can unwind. The entire
   exchange is bounded, including writes; on timeout the caller must retire
   the unresponsive worker. Answer whether the child acknowledged the interrupt."
  [k session call kind]
  (when-let [state (let [state (get @workers k)]
                     (when (alive? state) state))]
    (let
      [peer (:peer state)
       ;; A blocked writer must not park the cancellation caller or pin a
       ;; virtual-thread carrier. Retirement closes this same peer on timeout.
       control
       (cancellation/worker-future
         "vis-python-interrupt"
         (bound-fn
           []
           (let [;; A Task can start cleanup as soon as the exception lands.
                 ;; Keep its new host calls out of the interrupt's reply claim.
                 pending (when (= :cancel kind) @(:serving peer))
                 matches? (fn [[id serving]]
                            (and (or (nil? call) (= call (:call serving)))
                                 (or (nil? pending) (contains? pending id))))]
             (try
                (child/request! peer
                                (with-meta (cond-> {"op" "interrupt" "session" session}
                                             call (assoc "call" call "kind" (name kind)))
                                  (request-meta k)))
               (finally
                 (fail-host-calls!
                   peer matches?
                   "the block was interrupted while this host call was still running; its result is discarded")))))
         {:platform? true})]

      (try (let [reply (deref control INTERRUPT_REPLY_MS ::interrupt-timed-out)]
             (when (identical? ::interrupt-timed-out reply)
               (throw (ex-info "the python worker did not answer interrupt"
                               {:type :vis/python-worker-timeout
                                :op "interrupt"
                                :timeout-ms INTERRUPT_REPLY_MS})))
             reply)
           (catch ExecutionException error (throw (.getCause error)))
           (finally (future-cancel control))))))

(defn interrupt!
  "Interrupt the entire worker. Use only for a legacy invocation without an ID."
  [k session]
  (interrupt-request! k session nil :interrupt))

(defn interrupt-call!
  "Request a Python exception in one invocation and release only its host callbacks."
  [k session call kind]
  (interrupt-request! k session call kind))

(defn call-interrupter
  "Retry only while the target invocation is still active."
  [k session call]
  (fn [kind]
    (cancellation/worker-future
      "vis-task-interrupt"
      (fn []
        (loop []
          (when (and (python-host/active-call? session call)
                     (not (interrupt-call! k session call kind)))
            (Thread/sleep 10)
            (recur)))))))

(defn stdin! [k session text] (ask k "stdin" session (str text)))

(defn trust! [k session trusted?] (ask k "trust" session (if trusted? "1" "0")))

(defn confine!
  "Confine `k`'s interpreter to `read`/`write`, or lift it with two empty lists.
   The policy is that PROCESS's, which is why one worker per session is the whole
   point: what used to be every session in the gateway is now this session."
  [k session read write refusal]
  (ask k
       "confine"
       session
       (json/write-json-str {"read" (vec read) "write" (vec write) "refusal" (str refusal)})))

(defn network!
  [k session enabled? refusal]
  (ask k
       "network"
       session
       (json/write-json-str {"enabled" (boolean enabled?) "refusal" (str refusal)})))

(defn stop-worker!
  "Stop the worker for `k`, if there is one. Idempotent. Closing the socket
   releases every pending parent call; a child that does not leave promptly is
   force-killed so retired sessions cannot accumulate processes."
  [k]
  (with-worker-lock k
                    false
                    (fn []
                      (when-let [state (get @workers k)]
                        (swap! workers dissoc k)
                        (stop-state! state))))
  nil)

(def ^:private HANG_DIAGNOSTIC_MS
  "Maximum added retirement delay for best-effort local hang evidence."
  500)

(defn- python-stack-diagnostic!
  [state]
  (let [setup (:python-stacks state)]
    (if (= :ready (:status setup))
      (let [result (stack-control! (:peer state) {"op" "dump_stacks"})]
        (cond-> result
          (= :written (:status result))
          (assoc :path (:path setup))))
      (or setup {:status :unavailable :reason :not-configured}))))

(defn write-hang-report!
  "Write `report` with limited JVM stacks to `dir`/hang.json, atomically and
   private to the user. Return the absolute path. Python and Babashka workers
   both use this format."
  [^File dir report]
  (let [file
        (io/file dir "hang.json")

        jvm-stacks
        (Thread/getAllStackTraces)

        report
        (assoc report
          :schema-version 1
          :recorded-ms (util/now-ms)
          :jvm-thread-count (count jvm-stacks)
          :jvm-threads (mapv (fn [[^Thread thread stack]]
                               {:id (.threadId thread)
                                :name (.getName thread)
                                :state (str (.getState thread))
                                :stack (mapv str (take 64 stack))})
                             (take 128
                                   (sort-by (fn [[^Thread thread _]]
                                              (.threadId thread))
                                            jvm-stacks))))

        staged
        (Files/createTempFile (.toPath dir)
                              ".hang-"
                              ".json"
                              (into-array FileAttribute
                                          [(PosixFilePermissions/asFileAttribute
                                             (PosixFilePermissions/fromString "rw-------"))]))]

    (try (spit (.toFile staged) (str (wire/json-str report) "\n") :encoding "UTF-8")
         (Files/move staged
                     (.toPath file)
                     (into-array CopyOption
                                 [StandardCopyOption/ATOMIC_MOVE
                                  StandardCopyOption/REPLACE_EXISTING]))
         (.getAbsolutePath file)
         (finally (Files/deleteIfExists staged)))))

(defn- write-hang-diagnostic!
  [k state reason]
  (let [^File log
        (:log state)

        ;; Capture the stalled operation before diagnostic control changes last-RPC metadata.
        rpc
        (child/rpc-snapshot (:peer state))]

    (write-hang-report! (.getParentFile log)
                        {:worker (str k)
                         :runtime "python"
                         :pid (.pid ^Process (:process state))
                         :reason (str reason)
                         :rpc rpc
                         :python-stacks (python-stack-diagnostic! state)})))

(defn capture-hang-evidence!
  "Run `write!`, which returns the report path, for at most [[HANG_DIAGNOSTIC_MS]],
   and log the result. Call it only before the host stops a worker that did not
   answer, never for a planned stop. Failure, cancellation or slow disk must not
   prevent the stop. No guest code, arguments, replies or exception text enter
   the report; local stack frames can still contain file and function names."
  [worker pid write!]
  (let [interrupted?
        (Thread/interrupted)

        capture
        (cancellation/worker-future "vis-python-hang-diagnostic" write! {:platform? true})]

    (try (let [path (deref capture HANG_DIAGNOSTIC_MS ::timed-out)]
           (tel/log! {:level :warn
                      :id ::hang-diagnostic
                      :data (cond-> {:worker worker
                                     :pid pid
                                     :status (if (= ::timed-out path) :timed-out :written)}
                              (string? path)
                              (assoc :path path))}
                     (if (= ::timed-out path)
                       "Worker hang evidence timed out; the stop will continue"
                       "Worker hang evidence collected before the stop")))
         (catch Throwable error
           (when (instance? InterruptedException error) (.interrupt (Thread/currentThread)))
           (tel/log! {:level :warn
                      :id ::hang-diagnostic
                      :data {:worker worker :status :failed :error-type (str (class error))}}
                     "Could not collect worker hang evidence; the stop will continue"))
         (finally (future-cancel capture)
                  (when interrupted? (.interrupt (Thread/currentThread)))))))

(defn- capture-hang-diagnostic!
  [k state reason]
  (capture-hang-evidence! (str k)
                          (.pid ^Process (:process state))
                          #(write-hang-diagnostic! k state reason)))

(defn retire-worker!
  "Stop `k` and prevent a restart until it is rebuilt or disposed. By default,
   collect local RPC, JVM and Python hang evidence before the stop."
  ([k reason] (retire-worker! k reason true))
  ([k reason capture-hang?]
   (with-worker-lock k
                     false
                     (fn []
                       (swap! retired-workers assoc k (str reason))
                       (when capture-hang?
                         (when-let [state (get @workers k)]
                           (capture-hang-diagnostic! k state reason)))
                       (stop-worker! k)))))

(defn retired?
  "True when `k` was retired and not yet rebuilt or disposed."
  [k]
  (contains? @retired-workers k))

(defn forget-policy!
  "Forget `k` after ordinary session disposal; stopping a wedged worker alone keeps
   the policy so no late call can restart outside the boundary."
  [k]
  (swap! worker-policy-fns dissoc k)
  (swap! retired-workers dissoc k)
  nil)

(def ^:private STOP_ALL_MS
  "Maximum wait of `stop!` for all workers and spares, so a worker that is still
   starting cannot hold up the exit of this process."
  10000)

(defn- stop-thread!
  "Run `f` on a new daemon thread and return the thread. The exit hook calls
   `stop!` after a CLI's `shutdown-agents`, so `stop!` cannot use `future`."
  ^Thread [f]
  (doto (Thread. ^Runnable
                 (fn []
                   (try (f) (catch Throwable _ nil)))
                 "vis-python-worker-stop")
    (.setDaemon true)
    (.start)))

(defn- stop-all-workers! [worker-keys]
  (let [spare-futures
        (locking spares
          (reset! spare-warmup nil)
          (let [[old _] (reset-vals! spares {})]
            (vals old)))

        deadline
        (+ (long (util/now-ms)) (long STOP_ALL_MS))

        stops
        (doall (concat (map (fn [k]
                              (stop-thread! #(binding [*keep-children?* false] (stop-worker! k))))
                            worker-keys)
                       ;; The join deadline bounds shutdown, not the spare's cleanup owner.
                       (map (fn [spare]
                              (stop-thread! #(when-let [state @spare]
                                               (binding [*keep-children?* false]
                                                 (stop-state! state)))))
                            spare-futures)))]

    (doseq [^Thread stop stops]
      (let [wait-ms (- deadline (long (util/now-ms)))]
        (when (pos? wait-ms) (try (.join stop wait-ms) (catch InterruptedException _ nil)))))
    (let [[kept _]
          (reset-vals! kept-children #{})

          alive
          (filter #(.isAlive ^ProcessHandle %) kept)]

      (end-processes! (distinct (concat (mapcat process-tree alive) alive))
                      (min 1000 (max 0 (- deadline (long (util/now-ms)))))))))

(defn stop!
  "Stop every worker and every spare, in parallel, and end every process that a
   worker started, also those that sleeping workers kept. Idempotent. A worker that
   outlives this process exits on EOF alone and leaves its children running, so a
   JVM shutdown hook calls this for every host."
  []
  (let [worker-keys (locking workers
                     (swap! worker-starts #(-> % (update :generation inc) (update :stopping inc)))
                     (keys @workers))]
    (try
      (stop-all-workers! worker-keys)
      (reset! worker-policy-fns {})
      (reset! retired-workers {})
      (finally (locking workers (swap! worker-starts update :stopping dec)))))
  nil)
