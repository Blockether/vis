(ns com.blockether.vis.internal.sandbox.jail-native
  "The Vis API for the standalone native process jail."
  (:require [com.blockether.vis.contract.wire :as wire])
  (:import [com.blockether.vis.jail Jail JailPolicy JailPolicy$Egress SocketDirectory WindowsJail]
           [java.nio.file Path]))

(defn verify-library!
  "Load the staged library and check that it supports this host."
  []
  (Jail/verify))

(defn- egress
  [network]
  (cond (map? network) (JailPolicy$Egress/proxy (int (:proxy network)) (boolean (:loopback?
                                                                                  network))
                         (mapv int (:loopback-deny network)))
        (= :open network) JailPolicy$Egress/OPEN
        :else JailPolicy$Egress/OFF))

(defn jail-policy
  "The confinement value `spawn-process!` compiles, from a map: path lists `:read-write`,
   `:read-only`, `:deny-read`, `:deny-write`, `:deny-exec` (`~` allowed; a deny wins; temp
   and platform code are the compiler's); `:network` is `:off` (default), `:open` or
   `{:proxy <port>}` (`:loopback? true` adds other loopback ports but `:loopback-deny`);
   `:unix-connect` exact local sockets; `:unix-socket-dirs` real paths where a child may
   write, bind and dial local sockets; `:inbound` ports on every interface; `:keychain?`
   the credential store; `:owner` for [[end-confined-processes!]]. macOS/Linux only:
   Windows uses [[windows-jail]] and private copies instead of host-path grants.
   `:exec-root` selects the worker profile. `:exec-files` names exact extra executables."
  [{:keys [read-write read-only deny-read deny-write deny-exec exec-files exec-root unix-connect unix-socket-dirs network
           inbound keychain? owner] :as policy}]
  (when-let [field (first (remove #{:read-write :read-only :deny-read :deny-write :deny-exec :exec-files :exec-root
                                   :unix-connect :unix-socket-dirs :network :inbound :keychain? :owner}
                                  (keys policy)))]
    (throw (ex-info (str "Unsupported jail policy field: " field) {:field field})))
  (JailPolicy. (vec read-write)
               (vec read-only)
               (vec deny-read)
               (vec deny-write)
               (vec deny-exec)
               (vec unix-connect)
               (vec unix-socket-dirs)
               (egress network)
               (mapv int inbound)
               (boolean keychain?)
               owner
               (vec exec-files)
               exec-root))

(defn- socket-directory
  "The `:socket-dir` option `{:variable <name> :parent <dir>}` as the native jail value: a
   directory (mode 0700, under `:parent`, default `/tmp`) where ONE confined child may
   bind and dial Unix sockets. Its path is in the child's environment variable
   `:variable`, and Vis deletes it when the child exits."
  ^SocketDirectory [{:keys [variable parent]}]
  (SocketDirectory. variable
                    (some-> parent
                            str)))

(defn end-confined-processes!
  "End every live process that a [[jail-policy]] with this `:owner` confined, also
   one that left its spawner's process tree, and return how many. macOS finds
   them through the kernel's sandbox; elsewhere no process carries an owner, so
   this returns 0. With the `socket-dir` that [[spawn-process!]] got, also delete
   each socket directory of this owner that a killed spawner left."
  ([owner] (end-confined-processes! owner nil))
  ([owner socket-dir]
   (Jail/endConfined (str owner)
                     (some-> socket-dir
                             socket-directory))))

(defn loopback-peer-confined?
  "Whether a live process that a [[jail-policy]] confined, with an `:owner` other than
   `owner` (nil: any owner), holds the TCP connection from loopback `peer-port` to
   loopback `server-port`. A server asks this once for each accepted connection. macOS
   only: on Linux a confined child reaches no host loopback port directly, so false."
  [server-port peer-port owner]
  (Jail/loopbackPeerConfined (int server-port)
                             (int peer-port)
                             (some-> owner
                                     str)))

(defn jail-signal-scoped?
  "Whether a confined child can signal only its own descendants. Always on macOS; on
   Linux only with Landlock ABI 6 (kernel 6.12), else it can signal every process of
   its user."
  []
  (Jail/signalScoped))

(defn jail-unsupported-reason
  "Why this host cannot confine a child — no Seatbelt or namespaces, WSL1, no
   no matching `libvisjail` — or nil when it can. Windows has a separate
   [[windows-jail-unsupported-reason]] and workspace contract."
  []
  (Jail/unsupportedReason))

(defn jailed?
  "True inside a child this jail already confined: `spawn-process!` then
   passes the inherited kernel policy on instead of applying a second one."
  []
  (Jail/inherited))

(defn spawn-process!
  "Spawn `command` as a detached process through `libvisjail`, returning a
   `java.lang.Process`. `:policy` (a [[jail-policy]] map) confines it — Seatbelt
   on macOS, embedded bubblewrap on Linux, compiled by Vis — and a spawn
   the host cannot enforce throws instead of running the child unconfined; no
   policy keeps only the process group and stream handling. `:environment` is
   the COMPLETE child environment; a confined child also carries `Jail/MARKER`.
   `:socket-dir` gives a child that this call confines its own Unix socket directory.
   On Windows use [[spawn-windows-process!]]; this function always refuses it."
  ([command] (spawn-process! command {}))
  ([command {:keys [environment directory policy socket-dir pty? merge-stderr? rows columns]}]
   (Jail/spawn (vec command)
               (or environment {})
               directory
               (some-> policy
                       jail-policy)
               (some-> socket-dir
                       socket-directory)
               (boolean pty?)
               (boolean merge-stderr?)
               (int (or rows 0))
               (int (or columns 0)))))

(defn windows-jail-unsupported-reason
  "Why the Windows workspace backend is unavailable, or nil when its platform
   archive is present. Creation still validates OS security prerequisites."
  []
  (WindowsJail/unsupportedReason))

(defn windows-jail
  "Create a new Windows LPAC workspace under an existing local parent directory.
   Use `with-open` to terminate its jobs and release native resources. The app,
   work and tmp directories remain afterward so you can inspect the outputs.
   This grants no host-path access and enables no network capabilities."
  ^WindowsJail [parent]
  (when (nil? parent) (throw (IllegalArgumentException. "Windows jail parent is required")))
  (WindowsJail/create (Path/of (str parent) (make-array String 0))))

(defn windows-jail-directories
  "Root directories belonging to an open or closed Windows jail. Prepare writable inputs
   in `:work`; [[stage-windows-jail!]] copies read-only inputs into `:application`.
   `:temporary` contains the child's per-profile TEMP/TMP and application-data directories."
  [^WindowsJail jail]
  {:directory (str (.directory jail))
   :application (str (.applicationDirectory jail))
   :work (str (.workDirectory jail))
   :temporary (str (.temporaryDirectory jail))})

(defn stage-windows-jail!
  "Copy a local file/tree into a new relative destination under the jail's app
   directory; return its absolute path. Refuse links, reparse points and unsafe
   destinations. Source ACLs stay unchanged. Call before the first spawn."
  [^WindowsJail jail source relative-destination]
  (when (nil? source) (throw (IllegalArgumentException. "Windows jail source is required")))
  (str (.stage jail (Path/of (str source) (make-array String 0)) relative-destination)))

(defn grant-windows-jail!
  "Let the child of a [[windows-jail]] read, or with `write?` also write, an existing
   host directory and everything under it. Call before the first spawn; closing the
   jail takes the grant back."
  [^WindowsJail jail directory write?]
  (when (nil? directory) (throw (IllegalArgumentException. "Windows jail grant directory is required")))
  (.grant jail (Path/of (str directory) (make-array String 0)) (boolean write?)))

(defn spawn-windows-process!
  "Run a command in a [[windows-jail]], returning `java.lang.Process`.
   The executable must be absolute, inside its staged app, Windows System32 or Program Files.
   `:directory` is work-relative (nil means work) or absolute at or below a grant;
   `:environment` replaces the host environment.
   TEMP/TMP/LOCALAPPDATA stay private; SystemRoot is OS-derived. Pipes are the default.
   `:pty?` needs positive `:rows`/`:columns`; unknown, network, host-path or credential options throw.
   Both destroy methods terminate the process job and its descendants."
  ([jail command] (spawn-windows-process! jail command {}))
  ([^WindowsJail jail command
    {:keys [environment directory pty? merge-stderr? rows columns] :as options}]
   (when-let [unknown (seq (remove #{:environment :directory :pty? :merge-stderr? :rows :columns}
                             (keys options)))]
     (throw (IllegalArgumentException. (str "Unsupported Windows jail options: "
                                            (wire/json-str unknown)))))
   (.spawn jail
           (vec command)
           (or environment {})
           directory
           (boolean pty?)
           (boolean merge-stderr?)
           (int (or rows 0))
           (int (or columns 0)))))
