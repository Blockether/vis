(ns com.blockether.vis.internal.gateway.discovery
  "Gateway daemon discovery + registry (build order step 1).

   One long-lived gateway per DB owns execution; every TUI/web/whatever is a
   thin client of it. This namespace answers the boot-time question: \"is a
   gateway already running for my DB — attach; else spawn one, DETACHED (nobody's
   child), then hand back where to connect.\"

   Registry: one EDN file per DB at `~/.vis/gateway/registry/<sha256(db)>.edn`
   holding `{:pid :port :host :secret :db :created-at}`. Freshness = the recorded
   `:pid` is still alive AND a caller-supplied `probe` confirms the port+secret
   are really OUR daemon (guards OS pid reuse — see D4/Q3 in TODO-gateway-daemon).

   Design decisions (locked, see TODO-gateway-daemon.md):
   - Q2 registry key = the DB path (two dirs sharing `--db` share one daemon).
   - Q3 race = port-bind winner is the daemon; the loser attaches. The daemon
     SELF-REGISTERS on startup (via [[register-self!]] from `serve-main!`), so a
     spawner never needs the child pid — it just polls for a fresh registry.
   - Q5 `:memory` never registers/spawns (headless one-shot stays in-process).

   Effects (`spawn`, `probe`, pid-liveness) are injectable so the orchestration
   in [[discover-or-start!]] is unit-testable without a real process."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.util :as util])
  (:import (java.io RandomAccessFile)
           (java.lang ProcessBuilder$Redirect ProcessHandle)
           (java.lang.management ManagementFactory)
           (java.net InetSocketAddress Socket)
           (java.nio.channels FileChannel FileLock OverlappingFileLockException)
           (java.nio.file AtomicMoveNotSupportedException Files StandardCopyOption)
           (java.nio.file.attribute FileAttribute)))

;; Paths + registry key

(defn- vis-home ^java.io.File [] (io/file (paths/vis-home)))

(defn registry-dir
  "Directory holding the per-DB registry files. Not created here."
  ^java.io.File []
  (io/file (vis-home) "gateway" "registry"))

(defn default-token-file
  "Stable bearer-token file shared by managed gateway daemons and local clients.
   A client can use it to authenticate a loopback `/healthz` probe and repair a
   missing registry without spawning a second daemon onto an occupied port."
  ^java.io.File []
  (io/file (vis-home) "gateway.token"))

(defn db-target
  "Normalize a DB target/spec to the value that identifies a daemon. SQLite specs
   use their `:path`; `:memory` stays ephemeral; other values pass through."
  [db]
  (cond (map? db) (or (:path db) db)
        :else db))

(defn memory-db?
  "True for the ephemeral in-memory DB target — it never spawns/attaches a
   daemon (Q5). Accepts raw `--db` values and resolved DB specs."
  [db]
  (let [target (db-target db)]
    (or (nil? target) (= target :memory) (contains? #{":memory" "memory"} (str target)))))

(defn- canonical-db
  "Canonical string identity of a DB path for keying the registry. A real path is
   canonicalized (so `./x` and an absolute `x` collapse); a non-path token is
   used verbatim. Resolved SQLite specs key by their `:path`."
  ^String [db]
  (let [s (str (db-target db))]
    (try (.getCanonicalPath (io/file s)) (catch Throwable _ s))))

(defn registry-key
  "Stable key for a DB target: `sha256` of its canonical path (Q2)."
  ^String [db]
  (util/sha256-hex (canonical-db db)))

(defn registry-file
  "The registry EDN file for DB target `db`."
  ^java.io.File [db]
  (io/file (registry-dir) (str (registry-key db) ".edn")))

;; pid liveness

(defn current-pid ^long [] (.pid (ProcessHandle/current)))

(defn pid-alive?
  "Best-effort: is OS process `pid` still running? A nil pid is NOT alive (an
   entry with no pid can't own a live daemon)."
  [pid]
  (if (nil? pid)
    false
    (let [^ProcessHandle ph (.orElse (ProcessHandle/of (long pid)) nil)]
      (boolean (and ph (.isAlive ph))))))

(def ^:private ^:const PID_LIVENESS_TTL_MS 5000)

;; pid -> [expires-at alive?], the `util/ttl-cached` memo behind `pid-alive-cached?`.
(defonce ^:private pid-liveness-cache (atom {}))

(defn pid-alive-cached?
  "Like `pid-alive?` but memoized per pid for up to ~5s (`PID_LIVENESS_TTL_MS`).
   Hot refcount/status polling probes the same handful of pids many times a
   second, and each `pid-alive?` is a macOS proc-info syscall — that raw call
   rate, not the work, is what pins the gateway CPU. The TTL trades up to ~5s of
   liveness staleness (harmless for refcount shutdown, which also has a 30s
   startup grace) for removing the `ProcessHandle/of` syscall storm. A nil pid
   is NOT alive."
  [pid]
  (if (nil? pid)
    false
    (util/ttl-cached pid-liveness-cache PID_LIVENESS_TTL_MS pid #(pid-alive? pid))))

;; Registry read / write / delete

(defonce ^:private registry-mutation-monitor (Object.))

(defn- registry-mutation-lock-file
  ^java.io.File [db]
  (io/file (registry-dir) (str (registry-key db) ".registry.lock")))

(defn- with-registry-mutation-lock
  "Serialize registry replacement/conditional deletion across threads and JVMs.
   This is deliberately separate from the spawn lock: the spawning client holds
   that lock while the child daemon self-registers, so sharing it would deadlock."
  [db f]
  (locking registry-mutation-monitor
    (.mkdirs (registry-dir))
    (with-open [raf
                (RandomAccessFile. (registry-mutation-lock-file db) "rw")

                channel
                (.getChannel raf)

                _lock
                (.lock channel)]

      (f))))

(defn- read-registry-file
  [^java.io.File f]
  (when (.exists f)
    (try (let [m (edn/read-string (slurp f))]
           (when (map? m) m))
         (catch Throwable _ nil))))

(defn- delete-registry-file!
  [^java.io.File f]
  (try (boolean (and (.exists f) (.delete f))) (catch Throwable _ false)))

(defn read-registry
  "Read the registry entry for `db`, or nil when absent/unreadable/garbage."
  [db]
  (read-registry-file (registry-file db)))

(defn- write-edn-file!
  "Replace `file` with a complete EDN value."
  [^java.io.File file value]
  (let [tmp (java.io.File/createTempFile (.getName file) ".tmp" (registry-dir))]
    (try (spit tmp (util/content-str value))
         (try (Files/move (.toPath tmp)
                          (.toPath file)
                          (into-array StandardCopyOption
                                      [StandardCopyOption/ATOMIC_MOVE StandardCopyOption/REPLACE_EXISTING]))
              (catch AtomicMoveNotSupportedException _
                (Files/move (.toPath tmp)
                            (.toPath file)
                            (into-array StandardCopyOption [StandardCopyOption/REPLACE_EXISTING]))))
         (finally (when (.exists tmp) (.delete tmp))))))

(defn- boot-file
  ^java.io.File [db]
  (io/file (registry-dir) (str (registry-key db) ".boot.edn")))

(defn write-registry!
  "Atomically write `entry` (a map, `:db`/`:created-at` filled in if absent) as
   the registry for `db`. Registry readers therefore never observe a partial EDN
   file and mistake a live daemon for a missing one. Returns the written entry."
  [db entry]
  (let [f
        (registry-file db)

        entry
        (merge {:db (canonical-db db) :created-at (util/now-ms)} entry)]

    (with-registry-mutation-lock
      db
      (fn []
        (write-edn-file! f entry)
        (let [boot (boot-file db)]
          (when-let [pid (:pid (read-registry-file boot))]
            (when (= pid (:pid entry)) (delete-registry-file! boot))))))
    entry))

(defn delete-registry!
  "Remove the registry file for `db`. Never throws. Returns true when a file was
   removed."
  [db]
  (try (with-registry-mutation-lock db #(delete-registry-file! (registry-file db)))
       (catch Throwable _ false)))

(defn delete-registry-if!
  "Atomically remove `db`'s registry only when `(pred current-entry)` is truthy.
   The read + delete share the registry mutation lock, preventing an old daemon
   or stale discoverer from deleting a successor's freshly-written ownership."
  [db pred]
  (try (with-registry-mutation-lock db
                                    (fn []
                                      (let [f
                                            (registry-file db)

                                            entry
                                            (read-registry-file f)]

                                        (boolean
                                          (and entry (pred entry) (delete-registry-file! f))))))
       (catch Throwable _ false)))

;; Freshness

(defn registry-fresh?
  "True when `entry` describes a LIVE daemon: it has a pid, that pid is alive,
   AND `probe` confirms it (defaults to trusting pid-liveness alone). The client
   adapter injects a real `probe` that hits `http://host:port` with `:secret` to
   defeat pid reuse (Q3)."
  ([entry] (registry-fresh? entry (constantly true)))
  ([{:keys [pid] :as entry} probe]
   (boolean (and (map? entry) pid (pid-alive? pid) (try (probe entry) (catch Throwable _ false))))))

;; Self-registration (called by the daemon at startup)

(defn register-self!
  "Called by the daemon (`serve-main!`) once it is listening: write this process
   as the owner of `db`. `secret` should be the gateway bearer token (or any
   nonce a client can echo back on [[registry-fresh?]]'s probe). Returns the
   entry, or nil for a `:memory` DB (which never registers)."
  [db {:keys [port host secret]}]
  (when-not (memory-db? db)
    (write-registry! db {:pid (current-pid) :port port :host host :secret secret})))

(defn deregister-self!
  "Called from the daemon's shutdown hook: delete OUR registry entry for `db`,
   but only if it still points at us (never clobber a successor that took over)."
  [db]
  (when-not (memory-db? db) (delete-registry-if! db #(= (:pid %) (current-pid)))))

;; One daemon per DB (split-brain guard)

(def ^:private ENDPOINT_PROBE_TIMEOUT_MS 400)

(defn endpoint-listening?
  "True when something ACCEPTS a TCP connection at `host`:`port` right now.

   A wildcard bind (`0.0.0.0`, `::`) is probed on loopback, an address it also
   answers on. Never throws: a blank host, an unusable port and a refused or
   timed-out connect are all simply false."
  [host port]
  (let [port
        (long (or (parse-long (str port)) 0))

        raw
        (str/trim (str (or host "")))

        host
        (if (or (str/blank? raw) (contains? #{"0.0.0.0" "::" "[::]" "*"} raw)) "127.0.0.1" raw)]

    (if (or (< port 1) (> port 65535))
      false
      (let [socket (Socket.)]
        (try (.connect socket (InetSocketAddress. host (int port)) (int ENDPOINT_PROBE_TIMEOUT_MS))
             true
             (catch Throwable _ false)
             (finally (try (.close socket) (catch Throwable _ nil))))))))

(defn foreign-owner
  "The registry entry of a gateway ANOTHER live process already runs for `db`, or
   nil when this process is free to start one.

   ONE gateway per DB is the whole design (Q2): its in-memory registry owns each
   session's `:current-turn`, its queue and every cancellation token. A second
   daemon on the same DB is a SPLIT BRAIN, not a spare - both append to the same
   session journals and write the same SQLite, so two halves narrate one session
   while a cancel, a queue drain or a `:current-turn` lookup only ever reaches
   whichever half answered that client: the stop says \"cancelling\" forever and
   the other half keeps iterating a turn nobody can see. The bind is no guard
   either, because BSD lets `0.0.0.0:P` listen beside an existing `127.0.0.1:P`,
   and [[write-registry!]] would then hand the newcomer the identity of a daemon
   that is still serving turns.

   Live = the recorded pid is alive, is NOT us, AND something still accepts TCP
   on the recorded endpoint, so a crashed daemon - even one whose pid the OS has
   recycled - never blocks a legitimate start. Effects are injectable for tests.
   A `:memory` DB never registers, so it never has an owner."
  ([db] (foreign-owner db {}))
  ([db {:keys [alive? listening?] :or {alive? pid-alive? listening? endpoint-listening?}}]
   (when-not (memory-db? db)
     (let [{:keys [pid host port] :as entry} (read-registry db)]
       (when (and pid
                  (not= (str pid) (str (current-pid)))
                  (boolean (alive? pid))
                  (boolean (listening? host port)))
         entry)))))

;; Spawn argv + detached launch

(defn- java-bin
  ^String []
  (str (System/getProperty "java.home") java.io.File/separator "bin" java.io.File/separator "java"))

(defn- self-executable
  "The command that launched THIS process (the `vis` native binary), best-effort."
  ^String []
  (or (some-> (ProcessHandle/current)
              .info
              .command
              (.orElse nil))
      "vis"))

(defn base-argv
  "Prefix argv that re-launches vis in a fresh process: the native binary as-is,
   or `java -cp … clojure.main -m com.blockether.vis.core` on the JVM (mirrors the
   self-restart trick). A native binary does not read `user.home` from HOME, so the
   prefix passes this process's home on; a container user without a passwd home needs it."
  []
  (if (util/native-image?)
    [(self-executable) (str "-Duser.home=" (System/getProperty "user.home"))]
    (vec (concat [(java-bin)]
                 (.getInputArguments (ManagementFactory/getRuntimeMXBean))
                 ["-cp" (System/getProperty "java.class.path") "clojure.main" "-m"
                  "com.blockether.vis.core"]))))

(defn launcher-argv
  "Prefix argv that runs this Vis from ANY directory, for a child that a tool starts in a
   project (#479).

   A native binary is its own launcher. On a JVM, the launcher is the `vis-agent` wrapper
   that started this process, which names itself in `vis.agent.launcher`: only the wrapper
   knows the Java, the trust store and the source that it selected. It is a property and
   not a variable, because a child process inherits a variable and can be another Vis.

   A JVM without a wrapper that can run uses its own `java` command. The host's own
   `-Duser.dir` would send the child to the directory where this process started. A
   relative classpath entry, and a relative Vis path such as `-Dvis.db.path`, name files
   of this process, so they become absolute against `directory`, the host's `user.dir`."
  ([]
   (launcher-argv (base-argv)
                  (when-not (util/native-image?) (System/getProperty "vis.agent.launcher"))
                  (System/getProperty "user.dir")))
  ([argv] (launcher-argv argv nil (System/getProperty "user.dir")))
  ([argv wrapper directory]
   (let [separator
         java.io.File/pathSeparator

         absolute
         (fn [path]
           (let [file (io/file path)]
             (if (.isAbsolute file) path (.getPath (io/file directory path)))))

         classpath
         (fn [entries]
           (->> (str/split entries (re-pattern (java.util.regex.Pattern/quote separator)))
                (map absolute)
                (str/join separator)))

         vis-path
         (fn [argument]
           (if-let [[_ property path] (re-matches #"(-Dvis(?:\.[^=]+)?\.(?:dir|path|home)=)(.+)"
                                                  argument)]
             (str property (absolute path))
             argument))

         argv
         (into [] (comp (remove #(str/starts-with? % "-Duser.dir=")) (map vis-path)) argv)

         at
         (.indexOf ^java.util.List argv "-cp")]

     (cond (some-> wrapper
                   io/file
                   .canExecute)
           [wrapper]
           (neg? at) argv
           :else (update argv (inc at) classpath)))))

(defn spawn-argv
  "Full argv to launch a fresh gateway daemon for `db` on `port`. Serve flags
   follow the `gateway start` subcommand. `:base` lets a caller override the
   re-exec prefix (tests do)."
  [{:keys [db port host token-file require-token? base]}]
  (let [target (db-target db)]
    (-> (vec (or base (base-argv)))
        (into ["gateway" "start"])
        (cond->
          (and target (not (memory-db? target)))
          (into ["--db" (str target)])

          port
          (into ["--port" (str port)])

          host
          (into ["--host" (str host)])

          token-file
          (into ["--token-file" (str token-file)])

          require-token?
          (conj "--require-token")))))

(defn- sh-quote
  "Single-quote `s` for a POSIX shell."
  ^String [s]
  (str "'" (str/replace (str s) "'" "'\\''") "'"))

(def ^:private spawn-argv0
  "argv[0] that a vis-spawned vis process presents to `ps` / Activity Monitor.
   ProcessBuilder always reuses the executable PATH as argv[0], so a daemon we
   launch would otherwise show up as `/long/abs/path/to/vis-agent gateway start …`.
   Forcing the bare program name makes the process line read `vis-agent gateway start`
   — the subcommand is the thing an operator scans for."
  "vis")

(defn- first-executable
  "First executable path in `candidates`, or nil."
  [candidates]
  (first (filter #(try (.canExecute (io/file ^String %)) (catch Throwable _ false)) candidates)))

(defn- argv0-shell
  "Absolute path of a shell whose `exec` implements `-a NAME` (argv[0] override),
   or nil when there is none. Only bash-family shells do; Debian/Ubuntu `/bin/sh`
   is dash and does not, so we must NOT assume `sh` here."
  ^String []
  (first-executable ["/bin/bash" "/usr/bin/bash" "/usr/local/bin/bash" "/opt/homebrew/bin/bash"]))

(defn- setsid-command
  "Absolute `setsid` executable on Linux/WSL, or nil on systems without it."
  ^String []
  (first-executable ["/usr/bin/setsid" "/bin/setsid"]))

(defn unix-launch-cmd
  "Full command vector of a shell, its `-c` flag, and a script that backgrounds
   `argv` with its stdio in `log-path`, then prints the daemon's pid. Every step
   `exec`s in place.

   `set -m` gives the job its own process group. Without job control, a shell job
   in the background ignores SIGINT and SIGQUIT, and every process that the daemon
   starts inherits that. HUP and TSTP stay ignored across every exec.

   On Linux/WSL, `setsid` also gives the daemon a new session. `setsid` forks for a
   process-group leader, so `$!` is not the daemon. The shell after `setsid` writes
   its own pid to fd 3, and the wrapper prints it. The wrapper must print it itself:
   `Process` stops reading stdout when the wrapper exits.
   Bash preserves the readable `vis <subcommand> …` argv0; plain `sh` keeps the
   executable path.

   The three-arity form injects `{:bash path-or-nil :setsid path-or-nil}` for tests."
  ([argv log-path] (unix-launch-cmd argv log-path {:bash (argv0-shell) :setsid (setsid-command)}))
  ([argv log-path {:keys [bash setsid]}]
   (let [quoted-argv
         (str/join " " (map sh-quote argv))

         program-exec
         (if bash (str "exec -a " (sh-quote spawn-argv0) " " quoted-argv) (str "exec " quoted-argv))

         log
         (sh-quote log-path)

         script
         (if setsid
           (str "pid=$(set -m; { trap '' HUP TSTP; exec "
                (sh-quote setsid)
                " "
                (sh-quote (or bash "sh"))
                " -c "
                (sh-quote (str "echo $$ >&3; exec 3>&-; " program-exec))
                "; } 3>&1 >"
                log
                " 2>&1 &); echo \"$pid\"")
           (str "set -m; { trap '' HUP TSTP; " program-exec "; } >" log " 2>&1 & echo $!"))]

     [(or bash "sh") "-c" script])))

(defn spawn-detached!
  "Fire-and-forget launch of a gateway daemon for `db`, fully DETACHED so closing
   the spawner's terminal (SIGHUP) does NOT kill it (D4). On unix this runs the
   argv inside a throwaway shell that backgrounds and disowns it (the daemon is
   reparented to init) and renames it to `vis-agent gateway start …`. The daemon
   SELF-REGISTERS its pid/port on startup. Its stdout+stderr are captured to a
   unique per-start boot log under `~/.vis/logs/YYYY-MM-DD/` (UTC). Returns
   `{:pid daemon-pid :boot-log path}`: the throwaway shell reports the pid so a
   waiter can tell a slow start from a daemon that already exited. `:pid` is nil
   when no pid was reported; the registry is then the only readiness signal."
  [{:keys [db] :as opts}]
  (let [argv
        (spawn-argv opts)

        log
        (.toFile (Files/createTempFile (.toPath (io/file (paths/ensure-log-date-dir!)))
                                       (str "gateway-boot-" (registry-key db) "-" (util/now-ms) "-")
                                       ".log"
                                       (make-array FileAttribute 0)))

        pb
        (ProcessBuilder. ^java.util.List (vec (unix-launch-cmd argv (.getPath log))))]

    ;; The daemon's own stdio is redirected to `log` by the shell command; the
    ;; throwaway wrapper shell prints only the daemon pid.
    (.redirectError pb ProcessBuilder$Redirect/DISCARD)
    ;; Marks this `vis-agent gateway start` as client-managed rather than a user-owned
    ;; foreground daemon. The daemon should self-reap when the last client dies;
    ;; a manually-run `vis-agent gateway start` must not.
    (.put (.environment pb) "VIS_GATEWAY_MANAGED" "1")
    (let [wrapper (.start pb)]
      ;; Read one line, not to EOF: the wrapper prints the pid before it exits.
      {:pid (with-open [r (io/reader (.getInputStream wrapper))]
              (parse-long (str/trim (str (.readLine ^java.io.BufferedReader r)))))
       :boot-log (.getPath log)})))

(defn boot-log-tail
  "The last `n` non-blank lines of the boot log at `path`, or [] when it is missing
   or unreadable."
  [path n]
  (try (let [f (io/file (str path))]
         (if (.isFile f) (vec (take-last n (remove str/blank? (str/split-lines (slurp f))))) []))
       (catch Throwable _ [])))

;; Cross-process spawn lock (thundering-herd guard)

(defn lock-file
  "OS advisory-lock file guarding daemon SPAWN for `db`. Sits beside the registry
   file so it shares the per-DB key; a stale lockfile is harmless (the OS lock,
   not the file's existence, is what's held)."
  ^java.io.File [db]
  (io/file (registry-dir) (str (registry-key db) ".lock")))

(defn acquire-spawn-lock!
  "Try to grab the EXCLUSIVE cross-process spawn lock for `db` WITHOUT blocking.
   Returns a `{:channel :lock}` holder when THIS process won the right to spawn,
   or nil when another process already holds it (that process is the designated
   spawner — the caller should just await the registry instead of launching a
   competing daemon). Never throws."
  [db]
  (try (.mkdirs (registry-dir))
       (let [ch (.getChannel (RandomAccessFile. (lock-file db) "rw"))]
         (if-let [^FileLock lk (try (.tryLock ch) (catch Throwable _ nil))]
           {:channel ch :lock lk}
           (do (.close ch) nil)))
       (catch Throwable _ nil)))

(defn release-spawn-lock!
  "Release a holder from [[acquire-spawn-lock!]]. Never throws."
  [{:keys [^FileLock lock ^FileChannel channel]}]
  (when lock (try (.release lock) (catch Throwable _ nil)))
  (when channel (try (.close channel) (catch Throwable _ nil))))

(defn spawn-lock-held?
  "True while another holder keeps the spawn lock for `db`, i.e. its spawner is
   still launching or awaiting a daemon. Probes by taking and at once releasing
   the lock; an unusable lock file reads as not held. Never throws."
  [db]
  (try (with-open [ch (.getChannel (RandomAccessFile. (lock-file db) "rw"))]
         (if-let [^FileLock lk (.tryLock ch)]
           (do (.release lk) false)
           true))
       (catch OverlappingFileLockException _ true)
       (catch Throwable _ false)))

(defn- pid-start-ms
  [pid]
  (try (when-let [^ProcessHandle process (.orElse (ProcessHandle/of (long pid)) nil)]
         (when-let [^java.time.Instant start (.orElse (.startInstant (.info process)) nil)]
           (.toEpochMilli start)))
       (catch Exception _ nil)))

(defn- record-boot!
  [db pid]
  (let [boot {:pid pid :started-at (pid-start-ms pid)}]
    (with-registry-mutation-lock
      db
      #(when (not= pid (:pid (read-registry db)))
         (write-edn-file! (boot-file db) boot)))))

(defn- boot-owner
  "The live detached child recorded by a spawner, even after its wait expires."
  [db]
  (let [{:keys [pid started-at] :as boot} (read-registry-file (boot-file db))]
    (when (and pid (pid-alive? pid)
               (or (nil? started-at)
                   (if-let [current (pid-start-ms pid)] (= started-at current) true)))
      boot)))

(defn start-in-progress?
  "True while a client holds the spawn lock or its child still boots without a registry."
  [db]
  (or (spawn-lock-held? db) (some? (boot-owner db))))

;; Orchestration

(defn await-registry!
  "Poll for a FRESH registry entry for `db` up to `timeout-ms`, checking every
   `poll-ms`. `:alive?` (optional) says whether the start being awaited is still
   in progress: once it answers false the wait ends after one last registry read,
   and while it answers true the wait continues past `timeout-ms` up to
   `max-wait-ms` (default `timeout-ms`), so a slow cold start is not abandoned.
   `:on-tick` (optional) is called before each sleep with the elapsed millis so a
   caller can render live 'still waiting…' feedback. Neither callback ever breaks
   the poll loop. Returns the entry or nil."
  ([db probe] (await-registry! db probe {}))
  ([db probe
    {:keys [timeout-ms max-wait-ms poll-ms alive? on-tick] :or {timeout-ms 8000 poll-ms 100}}]
   (let [start
         (util/now-ms)

         deadline
         (+ start (long timeout-ms))

         hard-deadline
         (+ start (max (long timeout-ms) (long (or max-wait-ms timeout-ms))))

         fresh
         (fn []
           (let [entry (read-registry db)]
             (when (registry-fresh? entry probe) entry)))]

     (util/poll hard-deadline
                poll-ms
                (fn []
                  (if-let [entry (fresh)]
                    (reduced entry)
                    (let [now (util/now-ms)
                          alive (when alive? (try (boolean (alive?)) (catch Throwable _ nil)))]

                      (cond (false? alive) (reduced (fresh))
                            (or (< now deadline) (and alive (< now hard-deadline)))
                            (when on-tick (try (on-tick (- now start)) (catch Throwable _ nil)) nil)
                            :else (reduced nil)))))))))

(defn discover-or-start!
  "Resolve a gateway for `db`. Returns:
   - `{:mode :none}`                          for a `:memory` DB (Q5, never spawns);
   - `{:mode :attach  :entry {…}}`            a fresh daemon already runs — connect;
   - `{:mode :spawned :entry {…}}`            WE spawned one and it self-registered;
   - `{:mode :awaited :entry {…}}`            ANOTHER process was spawning — we waited
                                              on its daemon instead of piling on;
   - `{:mode :exited :pid p :boot-log f}`     the daemon WE spawned exited before it
                                              registered;
   - `{:mode :timeout}`                       nobody came up in time (with `:pid` and
                                              `:boot-log` when WE spawned the daemon).

   `probe` is the port+secret liveness check (defaults to pid-liveness alone).
   `spawn` (default [[spawn-detached!]]) and `now` are injectable for tests.

   `timeout-ms` bounds a wait that nothing reports progress on. While the daemon
   WE spawned is alive, or another process still holds the spawn lock, the wait
   continues up to `max-wait-ms`: a cold JVM start compiles the engine from source
   and a first start may prepare extensions, so a daemon that is still booting is
   not abandoned to exit unused. A spawned daemon that exits ends the wait at once.

   `:on-event` (optional) is a side-effecting callback the caller uses to surface
   live progress so waiters are NEVER left staring at a frozen screen. It fires
   only on the SLOW path (never on a plain `:attach`) with maps:
   `{:phase :spawning :pid p :boot-log f}` WE won the lock and launched the daemon;
   `{:phase :awaiting}`           another vis is starting it — we wait, not spawn;
   `{:phase :recovering}`         a live registered owner missed a probe — preserve
                                  it and wait for recovery instead of deleting it;
   `{:phase :tick :elapsed-ms n}` a poll heartbeat while awaiting either of those;
   `{:phase :ready :mode m :entry e}` the daemon came up;
   `{:phase :exited :pid p :boot-log f}` the daemon WE spawned exited while starting;
   `{:phase :timeout}`            nobody came up in time. It never throws upward.

   THUNDERING-HERD GUARD (see [[acquire-spawn-lock!]]): when the registry is not
   fresh, only the ONE process that wins the cross-process spawn lock actually
   launches a daemon; every other concurrent starter finds the lock held, learns
   'someone is already spawning', and just awaits the winner's self-registration.
   That replaces the old blind-port-bind race (N daemons launched, N-1 crashing)
   with a single spawn + N-1 cheap waiters. A registry whose PID is DEAD is
   conditionally deleted before spawning; a LIVE PID that merely missed a health
   probe is preserved and re-probed. This distinction is critical: deleting a
   live owner's only registry makes every new client spawn into its occupied port
   and time out forever. The lock is re-checked against a double-read so a daemon
   that came up between our read and the lock is attached, not re-spawned."
  [{:keys [db] :as opts} &
   {:keys [probe spawn timeout-ms max-wait-ms poll-ms on-event]
    :or {probe (constantly true) spawn spawn-detached!}}]
  (let [emit (fn [ev]
               (when on-event (try (on-event ev) (catch Throwable _ nil))))]
    (if (memory-db? db)
      {:mode :none}
      (let [existing (read-registry db)]
        (if (registry-fresh? existing probe)
          {:mode :attach :entry existing}
          (let [await-opts (cond-> {:on-tick (fn [elapsed-ms]
                                               (emit {:phase :tick :elapsed-ms elapsed-ms}))}
                             timeout-ms
                             (assoc :timeout-ms timeout-ms)

                             max-wait-ms
                             (assoc :max-wait-ms max-wait-ms)

                             poll-ms
                             (assoc :poll-ms poll-ms))]
            (if-let [holder (acquire-spawn-lock! db)]
              ;; We are the designated spawner for this DB.
              (try
                ;; Double-check under the lock: another spawner may have finished
                ;; between our read above and winning the lock.
                (let [boot (boot-owner db)
                      again (read-registry db)]
                  (cond (registry-fresh? again probe) {:mode :attach :entry again}
                        ;; A failed HTTP probe is not proof that a live JVM stopped
                        ;; owning the port. Preserve its registry and retry: if it is
                        ;; paused/overloaded it can recover; if it stays wedged the
                        ;; caller gets a timeout without a bind-storm of doomed
                        ;; replacement daemons. True stale PID reuse is rarer and
                        ;; safer to report than destructively racing a live owner.
                        (and (:pid again) (pid-alive? (:pid again)))
                        (do (emit {:phase :recovering})
                            (if-let [entry (await-registry! db probe await-opts)]
                              (do (emit {:phase :ready :mode :recovered :entry entry})
                                  {:mode :recovered :entry entry})
                              (do (emit {:phase :timeout}) {:mode :timeout})))
                        boot (do (emit {:phase :awaiting})
                                 (if-let [entry (await-registry! db probe
                                                                (assoc await-opts :alive? #(pid-alive? (:pid boot))))]
                                   (do (emit {:phase :ready :mode :awaited :entry entry})
                                       {:mode :awaited :entry entry})
                                   (do (emit {:phase :timeout :pid (:pid boot)})
                                       {:mode :timeout :pid (:pid boot)})))
                        :else (do
                                (delete-registry-file! (boot-file db))
                                ;; Ownership-safe: a successor that registers between
                                ;; `again` and this mutation is not deleted.
                                (when again (delete-registry-if! db #(= again %)))
                                (let [launch (spawn opts)
                                      {:keys [pid boot-log]} (when (map? launch) launch)
                                      launched (cond-> {}
                                                 pid
                                                 (assoc :pid pid)

                                                 boot-log
                                                 (assoc :boot-log boot-log))
                                      alive-opts (cond-> await-opts
                                                   pid
                                                   (assoc :alive? #(pid-alive? pid)))]

                                  (when pid (record-boot! db pid))
                                  (emit (assoc launched :phase :spawning))
                                  (if-let [entry (await-registry! db probe alive-opts)]
                                    (do (emit {:phase :ready :mode :spawned :entry entry})
                                        {:mode :spawned :entry entry})
                                    (let [mode
                                          (if (and pid (not (pid-alive? pid))) :exited :timeout)]
                                      (emit (assoc launched :phase mode))
                                      (assoc launched :mode mode)))))))
                (finally (release-spawn-lock! holder)))
              ;; Lock is held by another process that's already spawning — don't
              ;; pile on a competing daemon, just wait for it to self-register
              ;; for as long as that process still holds the lock.
              (do (emit {:phase :awaiting})
                  (if-let [entry (await-registry! db
                                                  probe
                                                  (assoc await-opts
                                                    :alive? #(start-in-progress? db)))]
                    (do (emit {:phase :ready :mode :awaited :entry entry})
                        {:mode :awaited :entry entry})
                    (do (emit {:phase :timeout}) {:mode :timeout}))))))))))
