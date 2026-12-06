(ns com.blockether.vis.internal.sandbox.jail
  "OS-level process CONTAINMENT — the 'jail' — that wraps the shell executors'
   argv so an allowed child is physically confined to the session workspace roots
   and, when network is off, cannot open a socket. This is a real containment
   boundary — not a cooperative name/argv check, which can be walked around since
   argv[0] is `bash` and the real binary hides inside the `-lc` string; the jail
   constrains what the child can DO once it runs, regardless of what a script
   inside it tries (curl, python -c, /dev/tcp — all hit the same wall).

   POLICY, NOT GUARDS. The jail is driven by a declarative *policy* compiled from
   vis.yml + the LIVE session roots, not by hand-written guard functions. The
   policy is a plain VALUE passed per spawn (never a process-global singleton, so
   many concurrent sessions in one gateway never stomp each other). Its shape:

     {:roots-fn     (fn [] [root-strings])  ; live session RW roots, re-read/spawn
      :net-enabled? <bool>                  ; whole shell-child network on/off
      :allow-read-write [<path> …]           ; full read+write grant
      :deny-write       [<path> …]           ; protect within writable (deny wins)
      :allow-read       [<path> …]           ; additional read-only paths
      :deny-read        [<path> …]           ; protect a read region (deny wins)
      :deny-exec        [<path> …]           ; readable but never executable
      :keychain?        <bool>               ; the OS credential store is reachable
      :inbound-ports    [<int> …]            ; ports a child may ACCEPT on from
                                             ; other hosts (loopback is always open)
      :loopback-direct? <bool>               ; connect to loopback without the proxy
      :loopback-deny-ports [<int> …]         ; gateway ports that stay closed then
      :env-values       {<NAME> <value>}     ; RESOLVED project env (`.env` +
                                             ; `environment:`) with ONE call's own
                                             ; `env` delta merged on, per spawn
      :env-removals     #{<NAME> …}}         ; names THAT call asked to UNSET

   The filesystem model mirrors Anthropic's sandbox-runtime:
     - WRITE is allow-only: denied everywhere except the session roots + tmp +
       `:allow-read-write`; `:deny-write` wins.
     - READ is default-deny here (workspace-focused, stronger than srt's
       read-everywhere default): system code/config + RW paths + `:allow-read`
       are readable; `:deny-read` wins.

   This namespace owns WHAT a session's child may do: it turns the session's
   configuration, live roots, proxy endpoint and call environment into one
   platform-neutral policy value and the complete child environment. HOW the
   operating system enforces that value belongs to `com.blockether.vis.internal.sandbox.jail-native`
   (`spawn-process!` with `:policy`): the per-platform enforcement, the
   already-confined marker and the refusal on a host that cannot enforce all live
   there, beside the process launcher, so no enforcement text is assembled here."
  (:require [clojure.string :as str]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.sandbox.jail-native :as jail-native]
            [com.blockether.vis.internal.sandbox.policy :as security-policy]
            [com.blockether.vis.internal.util :as util]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [taoensso.telemere :as tel])
  (:import (java.io File IOException)
           (java.lang ProcessHandle)
           (java.nio.file DirectoryIteratorException FileSystems Files LinkOption Path PathMatcher Paths)
           (java.time Instant)
           (java.util HashMap)
           (java.util.concurrent Callable ExecutionException ExecutorService SynchronousQueue
                                 ThreadPoolExecutor TimeUnit)))

(defn unenforceable-reason
  "Nil when this host can confine a child, else the native provider's explanation."
  []
  (jail-native/jail-unsupported-reason))

(defn supported? "True when this host can confine a child at all." [] (nil? (unenforceable-reason)))

(defn- windows-host? [] (str/starts-with? (str (System/getProperty "os.name")) "Windows"))

(defn signal-scope-gap
  "Nil when a confined child can signal only the processes of its own jail, else why not
   (#471). Linux needs the Landlock signal scope; Seatbelt always has it."
  []
  (when (and (str/starts-with? (str (System/getProperty "os.name")) "Linux")
             (supported?)
             (not (jail-native/jail-signal-scoped?)))
    (str "this Linux kernel has no Landlock signal scope (ABI 6, kernel 6.12), so a jailed"
         " process can signal every process of this user")))

(defn- enforcing?
  "True when `policy` will actually confine the child: enabled, and either this
   process is itself already confined (the child inherits) or the host can
   confine. Decides whether the child gets the scrubbed environment."
  [policy]
  (boolean (and policy
                (not (:disabled? policy))
                (or (jail-native/jailed?) (supported?) (windows-host?)))))

(defn- inbound-ports
  "Distinct integers in the legal TCP range; nil, junk and out-of-range values are
   dropped so a bad config value can never widen the policy."
  [ports]
  (->> ports
       (keep (fn [p]
               (let [n (cond (integer? p) (long p)
                             (string? p) (parse-long (str/trim p)))]
                 (when (and n (<= 1 n 65535)) n))))
       distinct
       vec))

(def ^:private deny-rule-settings
  "Configured filesystem deny rules, by the `vis.yml` key that declared them and
   the host operations each one closes. A READ rule closes writing too: a file
   this session may not read is not one it may rewrite either."
  [{:rules :deny-read-rules
    :paths :deny-read
    :setting "jail.filesystem.deny_read"
    :closure "is closed to this session: nothing here can read or change it"
    :operations #{"file-read" "file-write"}}
   {:rules :deny-write-rules
    :paths :deny-write
    :setting "jail.filesystem.deny_write"
    :closure "is closed to writes in this session: nothing here can change it"
    :operations #{"file-write"}}])

(defn- compile-rule
  [rule]
  (try (.getPathMatcher (FileSystems/getDefault) (str "glob:" rule))
       (catch Throwable _ nil)))

;; Keep only compiled patterns, not file decisions. A live policy change selects a new key.
(def ^:private rule-matcher
  (util/bounded-memoize (fn [_policy rule] (compile-rule rule))
                        256 1048576 (fn [[policy rule] _]
                                      (+ (util/string-chars policy) (count (str rule))))))

(def ^:private no-path-parts (make-array String 0))

(defn- matches-ancestor?
  [^PathMatcher matcher ^Path path]
  (loop [ancestor path]
    (cond (nil? ancestor) false
          (.matches matcher ancestor) true
          :else (recur (.getParent ancestor)))))

(defn- rule-covers-path?
  [policy rule ^Path path]
  (when-let [matcher (rule-matcher policy rule)]
    (matches-ancestor? matcher path)))

(defn rule-covers?
  "True when `path` is the file that `rule` names or lies beneath it. Every ancestor is tested
   too, so a rule naming a directory covers the whole subtree and `**/.env` covers each file it
   matches, without a second spelling."
  [rule ^String path]
  (when-let [matcher (rule-matcher nil rule)]
    (matches-ancestor? matcher (Paths/get path ^"[Ljava.lang.String;" no-path-parts))))

;; Live subagent file grants, by session id: {:owner env-token :jail value :stale? bool}. Only a
;; session with a live environment has an entry; a new environment reads its grant from the store.
(defonce ^:private grants (atom {}))

(defn own-grants!
  "Make environment `owner` the holder of the live grant of session `sid`. Its policy comes from
   the store, so an older live grant no longer applies."
  [sid owner]
  (swap! grants assoc (str sid) {:owner owner})
  nil)

(defn release-grants!
  "Forget the live grant of session `sid` when environment `owner` still holds it."
  [sid owner]
  (swap! grants #(if (identical? owner (get-in % [(str sid) :owner])) (dissoc % (str sid)) %))
  nil)

(defn grant-jail!
  "Replace the :process-jail value of the live environment of session `sid` with `jail`, the
   result of a file grant. Its Python worker restarts before its next block, because its OS policy
   is fixed. Without a live environment, nothing changes."
  [sid jail]
  (swap! grants
    #(cond-> % (contains? % (str sid)) (update (str sid) assoc :jail jail :stale? true)))
  nil)

(defn live-jail
  "The :process-jail value of session `sid`: its latest live grant, else `built`."
  [sid built]
  (get-in @grants [(str sid) :jail] built))

(defn worker-grant
  "Read the current policy generation if `owner` still holds it."
  [sid owner]
  (let [grant (get @grants (str sid))]
    (when (identical? owner (:owner grant)) grant)))

(defn worker-grant-current!
  "Acknowledge a worker build only if it built the policy that is still current."
  [sid grant]
  (let [k (str sid)
        [before] (swap-vals! grants #(if (identical? grant (get % k))
                                       (assoc-in % [k :stale?] false)
                                       %))]
    (identical? grant (get before k))))

(defn take-stale-worker!
  "True once for session `sid` after a grant: its Python worker must restart."
  [sid]
  (let [k
        (str sid)

        [old]
        (swap-vals! grants #(cond-> % (get-in % [k :stale?]) (assoc-in [k :stale?] false)))]

    (boolean (get-in old [k :stale?]))))

(defn grant-refusal
  "A short refusal for a write outside a subagent file grant with `write-rules`."
  [write-rules]
  (let [shown
        (map paths/abbreviate-home (take 3 write-rules))

        more
        (- (count write-rules) 3)]

    (str "Subagent file grant: "
         (if (seq write-rules)
           (str "write only " (str/join ", " shown) (when (pos? more) (str " (+" more " more)")))
           "no file writes")
         ". Ask your parent with council.ask_files.")))

(defn deny-refusal
  "Actionable refusal when a configured `jail.filesystem` deny rule covers `path`
   for `operation` (`\"file-read\"` / `\"file-write\"`), else nil.

   The kernel stops a confined child; the host file tools run in THIS process,
   which no sandbox confines, so they ask here for the same rules. Matching is on
   the canonical path, so a symlink or a `..` spelling cannot dodge a rule."
  [env operation path]
  (when-let [canonical (workspace/normalize-root path)]
    (let [policy (live-jail (:session-id env) (:process-jail (:security-policy env)))
          operation (str operation)
          path (Paths/get ^String canonical ^"[Ljava.lang.String;" no-path-parts)
          write-rules (:write-rules policy)
          limited? (or (:write-limited? policy) (seq write-rules))]

      (or (when (.startsWith path (Paths/get (paths/extension-approvals-dir) no-path-parts))
            "The extension approval catalog is host-only.")
          (some (fn [{:keys [rules paths setting closure operations]}]
                  (when (contains? operations operation)
                    (when-let [rule (some #(when (rule-covers-path? policy % path) %)
                                         (or (get policy rules) (get policy paths)))]
                      (str "Blocked by " setting
                           ": " rule
                           " " closure
                           " — continue without that file, or ask the operator to change"
                           " the rule."))))
                deny-rule-settings)
          ;; A subagent file grant: only its write rules stay writable.
          (when (and (= "file-write" operation)
                     limited?
                     (not (when-let [scratch (:session/scratch env)]
                            (rule-covers-path? policy scratch path)))
                     (not-any? #(rule-covers-path? policy % path) write-rules))
            (grant-refusal write-rules))))))

;; ── Processes that outlive their gateway ───────────────────────────────────
;; A confined process can leave its spawner's tree (a double fork, a crashed worker)
;; and outlive the process that started it. Its profile denies only the ports of ITS
;; gateway, so it could reach the session ports of the next run (#469). Each Vis process
;; marks what it confines with its own owner. A gateway ends its own processes when it
;; stops, and those of each ended Vis process when it starts.

(defonce ^:private run-owner
  ;; Written only by `claim-owner!`, under its lock.
  (atom nil))

(defn- owners-dir ^File [] (File. (paths/vis-home) "gateway/jail-owners"))

(defn- process-owner
  "A process as an owner: its pid and start time, which no later process has."
  ^String [^ProcessHandle handle]
  (when-let [^Instant start (.orElse (.startInstant (.info handle)) nil)]
    (str (.pid handle) "-" (.toEpochMilli start))))

(defn owner-state
  "Whether `owner` is live, ended, or unknown because its PID has no start time."
  [owner]
  (if-let [pid (parse-long (first (str/split owner #"-")))]
    (let [^ProcessHandle handle (.orElse (ProcessHandle/of pid) nil)]
      (if (and handle (.isAlive handle))
        (if-let [actual (process-owner handle)]
          (if (= owner actual) :live :ended)
          :unknown)
        :ended))
    :unknown))

(defn claim-owner!
  "This process as the owner of what it confines, recorded at the first use, so that a
   later gateway start ends what this process left. Each Vis process confines, not
   only the gateway: a one-shot prompt does too."
  ^String []
  (or @run-owner
      (locking run-owner
        (or @run-owner
            (let [dir
                  (owners-dir)

                  own
                  (or (process-owner (ProcessHandle/current))
                      (throw (ex-info "This process has no start time to name its jail owner" {})))]

              ;; A launch must have a record. It holds the root where a later sweep
              ;; finds this process's socket directories.
              (.mkdirs dir)
              (spit (File. ^File dir ^String own) (str (paths/runtime-dir-setting)))
              (reset! run-owner own))))))

(defn- socket-dir
  "The private directory that the runtime gives each confined child for Unix sockets
   (#474), as its `:socket-dir` option. A `vis-agent` that the child starts finds the
   directory in `VIS_RUNTIME_DIR` and puts its worker control sockets there; Seatbelt
   allows a Unix bind nowhere else. It is in `parent`, the task runtime directory, or
   in `/tmp` without one. The runtime makes it and deletes it when the child exits; an
   owner sweep deletes what a killed process left."
  [parent]
  {:variable "VIS_RUNTIME_DIR"
   :parent (some-> parent
                   str)})

(defn- recorded-runtime-dir
  "The task runtime directory in the owner record `file`, or nil when it had none."
  [^File file]
  (not-empty (str/trim (slurp file))))

(defn- sockets-cleared?
  "The runtime sweep can return before deletion. Confirm that no matching entry stays."
  [owner parent]
  (let [^String path (or parent "/tmp")
        root (.toPath (File. path))
        ;; Match SocketDirectory's owner prefix.
        prefix (str "vis-" owner "@")]
    (try
      (or (Files/notExists root (make-array LinkOption 0))
          (with-open [entries (Files/newDirectoryStream root)]
            (not-any? #(.startsWith (str (.getFileName ^Path %)) prefix) entries)))
      (catch IOException _ false)
      (catch DirectoryIteratorException _ false))))

(defn- sweep-ended-owner!
  [^File file]
  (let [owner (.getName file)
        ;; nil means the record specified the default root, not that the read failed.
        parent (try (recorded-runtime-dir file) (catch IOException _ ::unreadable))]
    (or (when-not (= ::unreadable parent)
          (when-some [ended (try (jail-native/end-confined-processes! owner (socket-dir parent))
                                 (catch Exception e
                                   (tel/log! :warn ["Could not sweep jail owner" owner (ex-message e)])
                                   nil))]
            (when (sockets-cleared? owner parent)
              (.delete file))
            ended))
        0)))

(defn start-owner-run!
  "Mark each process that this gateway confines from now on, and end the processes of
   each ended Vis process: a crash or a kill skips its own sweep. Keep records
   for another sweep if the scan fails or socket deletion is incomplete.
   Returns how many processes ended."
  []
  (let [dir (owners-dir)
        own (claim-owner!)]
    (transduce (comp (filter (fn [^File file]
                               (let [owner (.getName file)]
                                 (and (re-matches #"\d+-\d+" owner)
                                      (not= own owner)
                                      (= :ended (owner-state owner))))))
                     (map sweep-ended-owner!))
               +
               0
               (.listFiles dir))))

(defn end-owner-run!
  "End every process that this run confined, also a detached one. Its record stays:
   a process confined after this sweep is ended by the next start. Returns how many
   ended, or nil when no run started."
  []
  ;; The setting, not the checked directory: a sweep must not fail with the directory.
  (some-> @run-owner
          (jail-native/end-confined-processes! (socket-dir (paths/runtime-dir-setting)))))

(defn runtime-policy
  "The platform-neutral confinement value that the process jail compiles, from a session
   policy: the LIVE session roots via `:roots-fn` plus `:allow-read-write` are
   read-write, `:allow-read` read-only, the deny lists win, `:unix-connect` names
   exact local control sockets, egress is the session proxy when one is up (plus direct
   loopback when `:loopback-direct?` grants it), otherwise
   open or off with `:net-enabled?`, and inbound is the managed listener port plus
   `:inbound-ports`. Called per spawn, so each child gets the CURRENT live roots
   without re-reading model-writable config.

   Each deny list is sent in both spellings: the concrete paths, which also cover the
   symlinks they resolve, and the configured rules themselves, so a pattern keeps closing
   files the session creates later (#263). A jail that binds paths gets each glob expanded
   from one shared walk, because it cannot compile a pattern (#396)."
  [{:keys [roots-fn net-enabled? allow-read-write allow-read deny-write deny-read deny-exec exec-files exec-root
           deny-read-rules deny-write-rules write-rules write-limited? proxy-port loopback-port
           keychain? unix-connect loopback-direct? loopback-deny-ports]
    :as policy}]
  (let [session-roots
        (when roots-fn (try (roots-fn) (catch Throwable _ nil)))

        ;; A subagent file grant keeps the session roots readable only.
        limited?
        (boolean (or write-limited? (seq write-rules)))

        expanded
        (security-policy/jail-deny-paths {:deny-read deny-read-rules :deny-write deny-write-rules})

        ;; A read rule closes writing too, as for the host tools: a file that this session
        ;; may not read is not one that it may write (#420).
        closed
        (vec (distinct (concat deny-read (:deny-read expanded) deny-read-rules
                               [(paths/extension-approvals-dir)])))]

    {:read-write (cond-> (vec (if limited? allow-read-write (concat session-roots allow-read-write)))
                   (:session/scratch policy) (conj (:session/scratch policy)))
     :read-only (vec (if limited? (concat allow-read session-roots) allow-read))
     :deny-write (vec (distinct (concat deny-write (:deny-write expanded) deny-write-rules closed)))
     :deny-read closed
     :deny-exec (vec deny-exec)
     :exec-files (vec exec-files)
     :exec-root exec-root
     :unix-connect (vec unix-connect)
     :network (cond proxy-port (cond-> {:proxy proxy-port}
                                 loopback-direct?
                                 (assoc :loopback?
                                   true :loopback-deny
                                   (vec loopback-deny-ports)))
                    net-enabled? :open
                    :else :off)
     :inbound (inbound-ports (cons loopback-port (:inbound-ports policy)))
     :keychain? (boolean keychain?)}))

(defn- worker-path
  [value]
  (when (string? value)
    (let [file (File. ^String value)]
      (when (.isAbsolute file) (.getCanonicalPath file)))))

(defn runtime-worker-policy
  "Check worker manifest requests against the host allocation and verified boot
   files. Apply only host paths and host policy; the manifest grants nothing."
  [base manifest authority]
  (let [requested (:boot-read-paths manifest)
        verified (into {} (map (juxt worker-path identity)) (:boot-read-paths authority))
        run-directory (:run-directory authority)
        control-socket (:control-socket authority)
        run-path (worker-path run-directory)
        socket-path (worker-path control-socket)]
    (when-not (and (= #{:run-directory :control-socket :boot-read-paths} (set (keys manifest)))
                   (vector? requested)
                   run-path socket-path
                   (not (contains? verified nil))
                   (= run-path (worker-path (:run-directory manifest)))
                   (= socket-path (worker-path (:control-socket manifest)))
                   (every? #(contains? verified (worker-path %)) requested))
      (throw (ex-info "Runtime worker manifest exceeds host authority" {:type ::worker-policy-refused})))
    (let [boot-read-paths (map #(get verified (worker-path %)) requested)]
  (cond-> base
    (and base (not (:disabled? base)))
    (-> (update :allow-read-write #(vec (conj (or % []) (str run-directory))))
        (update :allow-read
                #(vec (concat (or % [])
                              boot-read-paths
                              [(.getParent (java.io.File. (str control-socket)))]
                              (when-let [ca-file (:ca-file base)]
                                [ca-file]))))
        (assoc :unix-connect [(str control-socket)]
               :all-proxy-http? true))

    (and base (not (:disabled? base)) (:worker-proxy-port base))
    (assoc :proxy-port (:worker-proxy-port base))))))

(def ^:private keychain-denial-markers
  "How the macOS Security framework reports a lookup it could not complete. The
   first two are exactly what a DENIED credential-store lookup produces inside the jail."
  ["SecKeychainSearchCreateFromAttributes" "SecKeychainItemCopyContent"
   "errSecInteractionNotAllowed" "User interaction is not allowed"
   "could not be found in the keychain"])

(defn keychain-denial?
  "True when captured output shows a macOS Keychain lookup that failed the way a
   denied Mach lookup fails. Pure text test; `keychain-denial-hint` decides
   whether confinement is the explanation. ONE `output` string, because a command
   runs under a pty where stdout and stderr are one stream."
  [output]
  (let [text (str output)]
    (boolean (some #(str/includes? text %) keychain-denial-markers))))

(defn keychain-denial-hint
  "One actionable line when a command's output shows a Keychain lookup THIS jail
   denied, else nil. Silent when the jail is off (`:disabled?`) or the keychain
   is already granted (`:keychain?`) — the failure is then a real Keychain miss
   and naming the sandbox would send the caller the wrong way."
  [{:keys [disabled? keychain?]} output]
  (when (and (not disabled?) (not keychain?) (keychain-denial? output))
    (str "Keychain lookup blocked by the sandbox: a confined child cannot reach the OS"
         " credential store by default. Set `jail.keychain: true` in config to grant it.")))

(defn- java-trust-options
  [{:keys [java-trust-store java-trust-store-password]}]
  (when java-trust-store
    (str "\"-Djavax.net.ssl.trustStore=" java-trust-store "\""
         " -Djavax.net.ssl.trustStoreType=PKCS12"
         " -Djavax.net.ssl.trustStorePassword=" java-trust-store-password)))

(defn- java-proxy-options
  [{:keys [proxy-port java-proxy? java-trust? loopback-port] :as policy}]
  (when proxy-port
    (if java-proxy?
      (str (when loopback-port
             ;; An inbound loopback listener must bind on AF_INET.
             "-Djava.net.preferIPv4Stack=true ")
           "-Dhttp.proxyHost=127.0.0.1"
           " -Dhttp.proxyPort=" proxy-port
           " -Dhttps.proxyHost=127.0.0.1"
           " -Dhttps.proxyPort=" proxy-port
           ;; Loopback HTTP must also use the policy proxy.
           " -Dhttp.nonProxyHosts="
           (when-let [trust (java-trust-options policy)] (str " " trust)))
      (when java-trust? (java-trust-options policy)))))

(defn proxy-env
  "Environment additions for a child of an enabled policy. When a gateway proxy
   endpoint is present, common proxy and CA variables cover curl/git/Python/Bun/
   etc.; a host can also supply JVM options for the proxy, for its ephemeral
   trust store, or for both. The already-confined marker
   is not ours: the runtime stamps it on every child it confines."
  [policy]
  (if (:disabled? policy)
    {}
    (let [jail-env {}]
      (if-let [port (:proxy-port policy)]
        (let [token (:proxy-token policy)
              ;; Userinfo carries the session token, and BOTH halves matter to the
              ;; clients that read it. With no `:` at all, uv (reqwest) silently drops
              ;; the proxy and resolves the index host itself, which a jail has no DNS
              ;; for, while wget and requests send no credentials and get 407. With an
              ;; EMPTY password `urllib.request` still sends none: it authenticates only
              ;; when user AND password are set. The proxy reads the username alone (see
              ;; `egress-proxy/proxy-auth-token`), so the password is a constant filler,
              ;; never a secret.
              credentials (when token (str token ":vis@"))
              url (str "http://" credentials "127.0.0.1:" port)
              ;; Generic children use SOCKS5 on the multiplexed loopback port for
              ;; non-HTTP schemes. Python package and HTTP stacks inconsistently
              ;; prioritize `ALL_PROXY`; workers keep it on the HTTP lane so every
              ;; request retains verb/path policy enforcement.
              socks-url
              (if (:all-proxy-http? policy) url (str "socks5h://" credentials "127.0.0.1:" port))
              ca (:ca-file policy)
              java-opts (java-proxy-options policy)]

          (cond-> (merge jail-env
                         {"http_proxy" url
                          "https_proxy" url
                          "all_proxy" socks-url
                          "HTTP_PROXY" url
                          "HTTPS_PROXY" url
                          "ALL_PROXY" socks-url
                          "no_proxy" ""
                          "NO_PROXY" ""
                          ;; Node's `fetch` is undici, which ignores the proxy variables
                          ;; unless this is set (Node >= 22.21/24.5; older runtimes ignore
                          ;; an unknown variable, unlike an unknown NODE_OPTIONS flag).
                          "NODE_USE_ENV_PROXY" "1"})
            ca
            (merge {"CURL_CA_BUNDLE" ca
                    "SSL_CERT_FILE" ca
                    "REQUESTS_CA_BUNDLE" ca
                    "NODE_EXTRA_CA_CERTS" ca
                    "GIT_SSL_CAINFO" ca
                    "PIP_CERT" ca
                    "AWS_CA_BUNDLE" ca
                    "CARGO_HTTP_CAINFO" ca
                    "DENO_CERT" ca})

            java-opts
            (assoc "JAVA_TOOL_OPTIONS"
              (str (when-let [existing (not-empty (System/getenv "JAVA_TOOL_OPTIONS"))]
                     (str existing " "))
                   java-opts))))
        jail-env))))

(def ^:private env-passthrough-names
  "Non-secret operator vars a confined child may inherit. Everything else in the
   operator environment — API keys, tokens, credentials — is dropped; a variable
   a child legitimately needs is DECLARED in `environment:` and arrives as a
   resolved value (`:env-values`), not by widening this list. Only a disabled
   jail hands a child the ambient environment whole."
  #{"PATH" "HOME" "USER" "LOGNAME" "SHELL" "LANG" "LANGUAGE" "TERM" "TERMINFO" "TZ" "TMPDIR" "PWD"
    "HOSTNAME" "COLORTERM" "DISPLAY" "VIS_RUNTIME_DIR"})

(def ^:private env-passthrough-prefixes ["LC_"])

(def ^:private windows-env-passthrough-names
  "Non-secret Windows variables, in upper case, that a confined child may inherit.
   Windows compares variable names without case. Programs cannot find a command
   without `PATHEXT`, and many start only with the system directory variables."
  #{"PATH" "PATHEXT" "SYSTEMROOT" "SYSTEMDRIVE" "WINDIR" "COMSPEC" "OS" "PROCESSOR_ARCHITECTURE"
    "PROCESSOR_IDENTIFIER" "PROCESSOR_LEVEL" "PROCESSOR_REVISION" "NUMBER_OF_PROCESSORS"
    "PROGRAMFILES" "PROGRAMFILES(X86)" "PROGRAMW6432" "COMMONPROGRAMFILES" "COMMONPROGRAMFILES(X86)"
    "COMMONPROGRAMW6432" "PROGRAMDATA" "USERNAME" "USERDOMAIN" "COMPUTERNAME" "LANG" "TZ" "TERM"
    "VIS_RUNTIME_DIR"})

;; ── Variables that hijack the PRE-POLICY child bootstrap ───────────────────────
;;
;; `libvisjail` creates the child and installs its kernel policy before the requested
;; command starts. Loader and runtime variables still affect native setup before the
;; command reaches `main`, and can redirect code loading outside the policy's intended
;; executable graph. They therefore never cross this trust boundary.
;;
;; These names are therefore refused UNCONDITIONALLY — declaring one under
;; `environment:` cannot re-enable it, because the whole point of a declaration
;; is to hand a variable to the CONFINED child, and these never reach it: they
;; are consumed earlier, outside the jail. Declaring `LD_PRELOAD` for a sandbox
;; is not a use case, it is the exploit.

(def ^:private pre-exec-hijack-names
  "Exact names that run attacker code during another program's startup."
  #{"GCONV_PATH" "LOCPATH" "NLSPATH" "HOSTALIASES" "RESOLV_HOST_CONF" "BASH_ENV" "ENV" "SHELLOPTS"
    "BASHOPTS" "IFS"})

(def ^:private pre-exec-hijack-prefixes
  "Prefix families with the same power. `LD_*`/`DYLD_*` are the dynamic loader's
   own injection hooks (`LD_PRELOAD`, `LD_AUDIT`, `LD_LIBRARY_PATH`,
   `DYLD_INSERT_LIBRARIES`); `PERL*` configures the detacher itself (`PERL5OPT`
   loads arbitrary modules); `BASH_FUNC_*` smuggles shell functions. Matched by
   prefix on purpose — enumerating each name is a losing game."
  ["LD_" "DYLD_" "PERL" "BASH_FUNC_"])

(defn- pre-exec-hijack?
  "True when `k` can execute code in the unconfined detacher/enforcer hops."
  [^String k]
  (or (contains? pre-exec-hijack-names k)
      (boolean (some #(str/starts-with? k %) pre-exec-hijack-prefixes))))

(defn- env-passthrough?
  [^String k]
  (and (not (pre-exec-hijack? k))
       (if (windows-host?)
         (contains? windows-env-passthrough-names (str/upper-case k))
         (or (contains? env-passthrough-names k)
             (boolean (some #(str/starts-with? k %) env-passthrough-prefixes))))))

(def ^:private ambient-env-drops
  "Names that no child inherits from the operator's ambient environment.
   The gateway keeps the environment of the terminal that started it. A terminal
   tool such as cmux can point `NODE_OPTIONS` at a `--require` preload in a temp
   file and delete that file later. Every Node child then fails at startup. A
   project that needs Node options declares `NODE_OPTIONS` under `environment:`
   or in `.env`, and [[declared-env]] still applies it."
  #{"NODE_OPTIONS"})

(defn requestable-host-env-name?
  "True when a runtime can request this host variable. Deny credentials and startup controls."
  [k]
  (and (not (pre-exec-hijack? k))
       (not (contains? ambient-env-drops k))
       (not (contains? #{"DATABASE_URL" "SSH_AUTH_SOCK" "GPG_AGENT_INFO"} k))
       (not (util/secret-key? k))))

(def ^:private child-env-defaults
  "Values that every child gets when nothing else sets the same name.
   A child runs in a PTY that no person answers. A tool that asks a question
   there waits forever. Each value makes one tool stop with an error instead:

   - `npm_config_yes=false`: `npx` with a missing package names the package.
   - `GIT_TERMINAL_PROMPT=0`: git does not ask for a username or password.
   - `GH_PROMPT_DISABLED=1`: `gh` names the flags that it needs.
   - `PIP_NO_INPUT=1`: `pip` names the question that it cannot ask."
  {"npm_config_yes" "false" "GIT_TERMINAL_PROMPT" "0" "GH_PROMPT_DISABLED" "1" "PIP_NO_INPUT" "1"})

(defn- with-child-env-defaults
  "`env` plus each [[child-env-defaults]] name that `env` does not set. The match
   ignores case, because npm reads `NPM_CONFIG_YES` and `npm_config_yes` alike."
  [env]
  (let [present (into #{} (map str/lower-case) (keys env))]
    (merge (into {}
                 (remove (fn [[k _]]
                           (contains? present (str/lower-case k))))
                 child-env-defaults)
           env)))

(defn- ambient-env
  "The operator's ambient environment without [[ambient-env-drops]]. With a task
   runtime directory, `TMPDIR` names its private temporary directory (#423)."
  ([] (ambient-env (System/getenv)))
  ([env] (merge (apply dissoc (into {} env) ambient-env-drops) (paths/temp-env))))

(defn declared-env
  "The policy's RESOLVED project environment, as string pairs: the workspace's
   `.env`/`.env.local` with the operator's `environment:` declarations on top
   (`config/child-environment-values`). Every value already came from the source
   that produced it, so the jail hands them over verbatim — a confined child can
   read `.env` out of the workspace it was granted anyway, so withholding those
   values would confine nothing. A [[pre-exec-hijack?]] name is dropped even
   here, whether it came from a declaration or from a project `.env`: it would
   run code in the UNCONFINED detacher/enforcer hops, so nothing can buy it
   back."
  [policy]
  (into {}
        (keep (fn [[k v]]
                (let [k (str k)]
                  (when (and (not (str/blank? k)) (not (pre-exec-hijack? k)) (some? v))
                    [k (str v)]))))
        (:env-values policy)))

(declare child-env-additions)

(defn jailed-child-env
  "The COMPLETE environment for a confined child: an allowlist of non-secret
   operator variables, plus the policy's resolved project environment (the
   workspace's `.env` plus the `environment:` declarations), plus this session's
   proxy + CA variables. Every API key / token / credential the operator happens
   to have exported is DROPPED — an AMBIENT variable a child needs is named in
   `environment:` — and so is every [[pre-exec-hijack?]] name, which would run
   code in the unconfined launcher before the jail exists.

   Returns nil when the policy is not enforcing — the caller keeps the parent
   environment and merges [[child-env-additions]] instead (unjailed
   platforms/`jail.enabled: false`), so non-confined behavior is unchanged."
  [policy]
  (when (enforcing? policy)
    (let [inherited
          (into {}
                (filter (fn [[k _]]
                          (env-passthrough? k)))
                (ambient-env))

          ;; A name ONE call asked to unset is simply never built into the map —
          ;; a confined child's environment is assembled here from nothing, so
          ;; there is nothing to remove later.
          removals
          (set (:env-removals policy))]

      ;; Total: the scrub also covers the declared + proxy additions, so no later
      ;; edit to either can reintroduce a pre-exec hijack name.
      (into {}
            (remove (fn [[k _]]
                      (or (pre-exec-hijack? k) (contains? removals k))))
            (with-child-env-defaults (merge inherited (child-env-additions policy)))))))

(defn child-env-additions
  "What an UNCONFINED child gets ON TOP of the inherited host environment: the
   resolved project environment (workspace `.env` + `environment:` declarations)
   plus this session's proxy + CA variables. They apply whether or not the jail
   is enabled — the project says where a variable comes from, and the jail only
   decides what ELSE a child may keep."
  [policy]
  (merge (declared-env policy) (proxy-env policy) (paths/scratch-env (:session/scratch policy))))

(defn process-environment
  "Build the COMPLETE child environment for `policy`, then overlay trusted
   host-owned `extra`. Confined children start from the scrubbed allowlist;
   disabled policies preserve the ambient environment without
   [[ambient-env-drops]] and apply removals. Both get [[child-env-defaults]]."
  ([policy] (process-environment policy nil))
  ([policy extra]
   (let [^HashMap environment (if-let [full (jailed-child-env policy)]
                                (HashMap. ^java.util.Map full)
                                (HashMap. ^java.util.Map
                                          (with-child-env-defaults
                                            (merge (ambient-env) (child-env-additions policy)))))]
     (doseq [k (:env-removals policy)]
       (.remove environment ^String k))
     (when (seq extra) (.putAll environment ^java.util.Map extra))
     (when-let [scratch (paths/scratch-env (:session/scratch policy))]
       (.putAll environment ^java.util.Map scratch))
     environment)))

(defn windows-grants
  "The host directory grants of a Windows jail for a [[runtime-policy]] value, as
   `[directory write?]` pairs. Each existing directory comes once; write wins for
   the same directory. The Windows jail refuses grants that overlap, so a directory
   inside an earlier grant is dropped and the outer grant keeps its own access.
   A Windows grant has no deny rules: a deny path inside a grant stays open."
  [{:keys [read-write read-only]}]
  (let [access (reduce (fn [m [p write?]]
                         (let [f (File. (str p))]
                           (if (.isDirectory f)
                             (update m (.toPath (.getCanonicalFile f)) #(boolean (or % write?)))
                             m)))
                       {}
                       (concat (map vector read-write (repeat true))
                               (map vector read-only (repeat false))))]
    (reduce (fn [kept [^Path p write?]]
              (if (some (fn [[^Path outer _]] (.startsWith p outer)) kept)
                kept
                (conj kept [p write?])))
            []
            (sort-by (fn [[^Path p _]] [(.getNameCount p) (str p)]) access))))

(defn- case-insensitive-environment
  "One entry per name ignoring case, as Windows reads it. A later entry wins."
  ^java.util.Map [environment]
  (let [m (java.util.TreeMap. String/CASE_INSENSITIVE_ORDER)]
    (doseq [[k v] environment] (.remove m k) (.put m k v))
    m))

(defn- spawn-windows!
  "Spawn `argv` in a new Windows jail that may use the policy's directories. The
   jail ends when the process exits. Windows has no path policy, so this is the
   only Windows process boundary, also for a disabled policy."
  ^Process [argv directory policy environment {:keys [pty? merge-stderr? rows columns]}]
  (let [jail (jail-native/windows-jail (System/getProperty "java.io.tmpdir"))]
    (try (doseq [[dir write?] (windows-grants (runtime-policy policy))]
           (jail-native/grant-windows-jail! jail dir write?))
         (let [^Process process
               (jail-native/spawn-windows-process! jail
                                                   (mapv str argv)
                                                   {:environment (case-insensitive-environment environment)
                                                    :directory (some-> directory
                                                                       str)
                                                    :pty? (boolean pty?)
                                                    :merge-stderr? (boolean merge-stderr?)
                                                    :rows (int (or rows 0))
                                                    :columns (int (or columns 0))})]
           (.thenRun (.onExit process) ^Runnable (fn [] (.close jail)))
           process)
         (catch Throwable t (.close jail) (throw t)))))

(defn spawn!
  "Spawn `argv` through the runtime-owned process boundary. An enabled policy
   becomes a [[runtime-policy]] value the native jail enforces (it refuses the spawn
   on a host that cannot); a disabled policy, or a process that is itself already
   confined, still gets libvisjail's detached process group, PTY and lifecycle
   implementation with no second layer. A confined child also gets its own
   [[socket-dir]] until it exits.

   Options: `:directory`, an exact `:environment` or trusted
   `:extra-environment`, `:pty?`, `:merge-stderr?`, `:rows`, and `:columns`."
  ([argv directory policy] (spawn! argv directory policy nil))
  ([argv directory policy {:keys [environment extra-environment pty? merge-stderr? rows columns]}]
   (let [confined? (and policy (not (:disabled? policy)) (not (jail-native/jailed?)))
         release! (paths/retain-session-scratch! (:session/scratch policy))]
     (try
       (when (and confined? (= "Linux" (System/getProperty "os.name")))
         (paths/ensure-extension-approvals-dir!))
       (let [^Process process
             (if (windows-host?)
               (spawn-windows! argv directory policy
                               (or environment (process-environment policy extra-environment))
                               {:pty? pty? :merge-stderr? merge-stderr? :rows rows :columns columns})
               (jail-native/spawn-process!
               (mapv str argv)
               {:environment (or environment (process-environment policy extra-environment))
                :directory (some-> directory
                                   str)
                :policy (when confined? (assoc (runtime-policy policy) :owner (claim-owner!)))
                :socket-dir (when confined? (socket-dir (paths/runtime-dir)))
                :pty? (boolean pty?)
                :merge-stderr? (boolean merge-stderr?)
                :rows (int (or rows 0))
                :columns (int (or columns 0))}))]
         (when release!
           (.thenRun (.onExit process) ^Runnable (fn [] (release!))))
         process)
       (catch Throwable t
         (when release! (release!))
         (throw t))))))

(defonce ^:private ^ExecutorService worker-spawners
  (ThreadPoolExecutor. 0 Integer/MAX_VALUE Long/MAX_VALUE TimeUnit/NANOSECONDS
                        (SynchronousQueue.)
                        (util/daemon-thread-factory "vis-worker-spawn")))

(defn- discard-worker! [^Process process]
  (.destroyForcibly process)
  (doseq [^java.io.Closeable stream [(.getOutputStream process) (.getInputStream process)
                                     (.getErrorStream process)]]
    (try (.close stream) (catch IOException _ nil))))

(defn spawn-worker!
  "Like [[spawn!]], but the worker can stay alive after the caller's thread exits."
  [argv directory policy options]
  (if (= "Linux" (System/getProperty "os.name"))
    ;; Bubblewrap ties parent death to the native thread that started the worker.
    ;; Keep that thread alive. If the caller leaves, stop the unclaimed worker.
    (let [claim (atom ::waiting)
          ^Callable start (bound-fn []
                            (let [process (spawn! argv directory policy options)]
                              (when-not (compare-and-set! claim ::waiting process)
                                (discard-worker! process))
                              process))]
      (try (.get (.submit worker-spawners start))
           (catch ExecutionException e (throw (.getCause e)))
           (catch InterruptedException e
             (when-not (compare-and-set! claim ::waiting ::abandoned)
               (try (discard-worker! @claim)
                    (catch Exception cleanup (.addSuppressed e cleanup))))
             (throw e))))
    (spawn! argv directory policy options)))

;; ── ONE call's own environment ──────────────────────────────────────────────
;; `environment:` says what EVERY child of Vis gets. A verb that SPAWNS also
;; carries what THIS child gets on top, and it carries it as an ARGUMENT of the
;; call — `bash(cmd, env={…})` — never as
;; an ambient binding wrapped around a block. The record of the call is what
;; says which variables the child ran with: a scope opened three lines earlier
;; is gone the moment that block is folded, and independent spawns awaited
;; together would turn "which one saw the variable" into a question about
;; coroutines instead of about arguments.

(def ^:private call-env-name-pattern
  "A POSIX environment variable name — nothing else can be exported at all."
  #"[A-Za-z_][A-Za-z0-9_]*")

(def ^:private call-env-source-keys
  "Declaration keys ONE call's value may name — `environment:`'s own vocabulary,
   resolved by its own funnel (`config/inline-environment-value`)."
  ["env" "dotenv" "keychain" "command" "literal"])

(defn- refuse-call-env
  "Refuse the spawn and NAME the key. A per-call delta is the author's own line
   of code, so a variable dropped quietly here would be debugged as a bug in the
   program that never received it — the opposite of the `environment:` scrub,
   which filters a standing declaration nobody is watching."
  ([name reason] (refuse-call-env name reason nil))
  ([name reason sdk-error]
   (throw (ex-info (str "env " name ": " reason)
                   (cond-> {:type ::call-env-refused :name name}
                     sdk-error (assoc :sdk-error sdk-error))))))

(defn- call-env-source [k v]
  (let [entry (into {} (map (fn [[ek ev]] [(if (keyword? ek) (name ek) (str ek)) ev])) v)
        sources (filterv #(contains? entry %) call-env-source-keys)
        source (first sources)
        value (get entry source)
        allowed (cond-> #{source} (= source "keychain") (conj "account"))]
    (when-not (and (= 1 (count sources)) (every? allowed (keys entry)))
      (refuse-call-env k "a map value must name its source: exactly one of env, dotenv, keychain, command, or literal."))
    (when-not (case source
                "command" (and (sequential? value) (seq value) (every? util/non-blank-string? value))
                "literal" (or (string? value) (number? value) (boolean? value))
                "keychain" (and (util/non-blank-string? value)
                                (or (nil? (get entry "account")) (string? (get entry "account"))))
                (util/non-blank-string? value))
      (refuse-call-env k (if (= source "command")
                          (str "command source must be a non-empty argv list of non-blank strings"
                               (if (string? value) ", not a shell string." "."))
                          (str "invalid " source " source value."))))
    entry))

(defn validate-call-env
  "Validate a call's environment map without resolving its sources."
  [env]
  (cond (nil? env) {}
        (not (map? env))
        (throw (ex-info "env must be a map of variable names to values or sources."
                        {:type ::call-env-refused}))
        :else (into {}
                    (map (fn [[k v]]
                           (let [k (str/trim (if (keyword? k) (name k) (str k)))]
                             (when-not (re-matches call-env-name-pattern k)
                               (refuse-call-env (wire/json-str k) "not an environment variable name." :bash-env-invalid-name))
                             (when (pre-exec-hijack? k)
                               (refuse-call-env k "runs code before the process jail. No call may set it." :bash-env-blocked-name))
                             [k (cond (map? v) (call-env-source k v)
                                      (or (nil? v) (string? v) (number? v) (boolean? v)) v
                                      :else (refuse-call-env k "value must be a string, number, boolean, source map, or null."))])))
                    env)))

(defn resolve-call-env
  "Resolve the source values in an environment map validated by [[validate-call-env]]."
  [env]
  (into {}
        (map (fn [[k v]]
               [k (if (map? v)
                    (or (config/inline-environment-value k v)
                        (refuse-call-env k (str "the " (some #(when (contains? v %) %) call-env-source-keys)
                                                ": source resolved to no value.")))
                    (some-> v str))]))
        env))

(defn call-env-values
  "Resolve ONE call's `env` delta into `{NAME value-or-nil}`, where nil means
   UNSET that name for this child. A DELTA: it is merged over the project
   environment (`config/child-environment-values`), never a replacement for it,
   so a workspace `.env` still reaches a child whose call names one variable.

   A value is either a LITERAL (string/number/boolean) or a SOURCE map — the
   same `{env|dotenv|keychain|command|literal}` shape `environment:` declares. That
   split is not style: this map is an ARGUMENT, so a literal is written into the
   session journal and the transcript for good. Literals are for SWITCHES
   (`NODE_ENV`, `RUST_LOG`, `PYTHONHASHSEED`); a secret names its source and
   only the child ever sees the value.

   Every refusal is LOUD and names the key: a name that is not a variable name,
   a [[pre-exec-hijack?]] name (which the jail would drop anyway, silently), a
   map naming no source, and a source that produced nothing — an explicit
   request for ONE variable that resolved to nothing is an error here, not the
   quiet `:unset` a standing declaration is allowed."
  [env]
  (resolve-call-env (validate-call-env env)))

(defn with-call-env
  "`policy` with ONE call's resolved delta merged over its project environment.
   Names set to nil become `:env-removals`: a confined child's environment is
   built from nothing so they are simply never added, while an UNCONFINED child
   inherits this process' environment and must have them removed before the
   complete map crosses the native spawn boundary.

   A nil policy is a spawn with no jail at all, and the delta still applies —
   a caller cannot lose its own variables by running where the jail is off."
  [policy overrides]
  (if (empty? overrides)
    policy
    (let [policy
          (or policy {:disabled? true})

          base
          (into {}
                (map (fn [[k v]]
                       [(str k) v]))
                (:env-values policy))

          removals
          (into #{} (comp (filter (comp nil? val)) (map key)) overrides)

          sets
          (into {} (remove (comp nil? val)) overrides)]

      (assoc policy
        :env-values (merge (apply dissoc base removals) sets)
        :env-removals (into (set (:env-removals policy)) removals)))))
