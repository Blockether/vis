(ns com.blockether.vis.internal.workspace.core
  "Session workspaces, DB-pinned to session_state 1:1.

   A workspace is the directory in which a session works: the folder where the user
   started `vis`, or the folder that the session moved to. Vis does not require it
   to be a git repository.

   Vis never mutates JVM user.dir. Channels rebind *workspace-root* per
   turn from the active workspace; tools resolve paths via
   (workspace/cwd). There is NO process-cwd fallback in production -
   the env carries `:workspace/root` from `create-environment` onward."
  (:refer-clojure :exclude [get])
  (:require [babashka.fs :as fs]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.persistance.core :as p]
            [com.blockether.vis.internal.util :as util])
  (:import [java.io File]
           [java.nio.file Path]))

;; Dynamic cwd binding

(def ^:dynamic *workspace-root*
  "Canonical workspace root for the current tool call. Bound per-turn
   by the channel layer; never `nil` in normal operation."
  nil)

(def ^:dynamic *filesystem-roots*
  "Configured filesystem catalog entries available to the current tool call, as
   canonical `[{:root}]` entries. These are rebuilt from `vis.yml` on
   `/reload`; they are never session-persisted or mutable through a command."
  nil)

(def config-sources
  "Configuration tiers a session can read: `~/.vis` (global) and the workspace (project)."
  #{"global" "project"})

(def ^:dynamic *config-sources*
  "Configuration tiers the current session reads, a subset of `config-sources`. Nil
   reads every tier. Bound from the session environment beside `*workspace-root*`.
   Provider and sign-in settings in `~/.vis` load in every case."
  nil)

(def config-sources-setting
  "Session setting that keeps the tiers a session was created with. The colon keeps
   it apart from snake_case toggle ids."
  "launch:config_sources")

(defn source-enabled?
  "True when the current session reads configuration tier `tier`."
  [tier]
  (or (nil? *config-sources*) (contains? *config-sources* tier)))

(defn normalize-config-sources
  "Validate a tier collection. Return nil for every tier, else the set of tiers.
   Throw a 400 error for an unknown tier."
  [sources]
  (when (some? sources)
    (let [chosen
          (set (map str sources))

          unknown
          (remove config-sources chosen)]

      (when (seq unknown)
        (throw (ex-info (str "Unknown configuration source: "
                             (str/join ", " (sort unknown))
                             ". Use global or project.")
                        {:status 400 :type :config/unknown-source :sources (vec (sort unknown))})))
      (when-not (= chosen config-sources) chosen))))

(defn session-config-sources
  "Tiers that session `session-id` reads, from its saved setting. Nil reads every tier."
  [db-info session-id]
  (when (and db-info session-id)
    (some-> (clojure.core/get (p/db-scoped-settings db-info "session" session-id)
                              config-sources-setting)
            normalize-config-sources)))

(defn normalize-root
  "Canonicalize a workspace root string/File. Blank/nil → nil. Expand a leading
   `~` or `~/` against the current user's home directory."
  [root]
  (let [s (some-> root
                  str
                  str/trim)]
    (when (seq s)
      (let [s (cond (= s "~") (System/getProperty "user.home")
                    (or (str/starts-with? s "~/") (str/starts-with? s "~\\"))
                    (str (System/getProperty "user.home") (subs s 1))
                    :else s)]
        (.getCanonicalPath (io/file s))))))

(defonce ^:private canonical-roots
  ;; Raw root value -> `[[raw owner] canonical path]` for [[canonical-root]].
  (atom {}))

(defn- canonical-root
  "[[normalize-root]] of `raw`, reused while `raw` and `owner`, the value that holds it,
   stay the same objects. A workspace change brings a new owner, so it resolves again."
  [raw owner]
  (util/cached canonical-roots 256 raw [raw owner] #(normalize-root raw)))

(defn workspace-root
  "Extract a canonical workspace root from an env map or raw root value.

   For an env map, the live `:workspace-atom` wins over the static `:workspace/root`:
   it always holds the session's saved workspace (#364)."
  [env-or-root]
  (if (map? env-or-root)
    (let [ws (some-> (:workspace-atom env-or-root)
                     deref)]
      (if-let [root (:root ws)]
        (canonical-root root ws)
        (canonical-root (:workspace/root env-or-root) env-or-root)))
    (canonical-root env-or-root nil)))

(defn ancestor-roots
  "Canonical workspace root followed by each parent through the nearest ancestor
   containing `.git` (inclusive). Outside a Git repository, continue through the
   filesystem root. This is topology, not Git indexing: explicit project config
   remains visible even when its directory is gitignored."
  [env-or-root]
  (if-let [root (workspace-root env-or-root)]
    (let [start (.getCanonicalFile (io/file root))
          stop (paths/nearest-ancestor #(.exists (io/file % ".git")) start)
          chain (paths/ancestor-chain start)]

      (if stop (conj (vec (take-while #(not= stop %) chain)) stop) (vec chain)))
    []))

(defn- resolve-filesystem-roots
  "The entries of [[env-filesystem-roots]] for `env-or-roots`."
  [env-or-roots]
  (let [environment?
        (map? env-or-roots)

        host-roots
        (when (and environment? (false? (get-in env-or-roots [:security-policy :jail-enabled])))
          (keep (fn [^File root]
                  (.getCanonicalPath root))
                (File/listRoots)))

        configured
        (if environment?
          (concat (:security/filesystem-roots env-or-roots) host-roots [(:session/scratch env-or-roots)])
          env-or-roots)

        no-search
        (when environment?
          (into #{}
                (keep normalize-root)
                (concat host-roots (:security/no-search-roots env-or-roots) [(:session/scratch env-or-roots)])))]

    (into []
          (comp (keep normalize-root)
                (distinct)
                (map (fn [root]
                       (cond-> {:root root}
                         (contains? no-search root)
                         (assoc :no-search? true)))))
          configured)))

(defonce ^:private filesystem-roots-cache
  ;; Raw root strings -> `[input objects entries]` for [[env-filesystem-roots]].
  (atom {}))

(defn env-filesystem-roots
  "Canonical `[{:root}]` entries available to the current tool call: the configured
   workspace catalog entries and the immutable read/write roots from the environment
   security snapshot. Catalog `search: false` roots are marked `:no-search?` with the
   jail on or off. With the jail disabled, host filesystem roots are also granted and
   marked no-search so explicit paths are unrestricted without making default
   searches crawl the machine.

   Reuse the entries while each input stays the same object. A workspace change
   swaps the workspace value, so the roots resolve again on the next call."
  [env-or-roots]
  (if (map? env-or-roots)
    (util/cached filesystem-roots-cache
                 256
                 [::environment (:workspace/root env-or-roots)]
                 [(some-> (:workspace-atom env-or-roots)
                          deref) (:security-policy env-or-roots)
                  (:security/filesystem-roots env-or-roots)
                  (:security/no-search-roots env-or-roots) (:session/scratch env-or-roots)]
                 #(resolve-filesystem-roots env-or-roots))
    (util/cached filesystem-roots-cache
                 256
                 ::roots
                 [env-or-roots]
                 #(resolve-filesystem-roots env-or-roots))))

(defn cwd
  "Resolve the current workspace cwd. In production the channel
   wrapper binds `*workspace-root*` per turn, so the process-cwd
   fallback only fires from REPL / test / one-off CLI paths that have
   no session context."
  ^File []
  (io/file (or *workspace-root* (System/getProperty "user.dir"))))

(defn cwd-root
  "Canonical path of `cwd`: the key of the current project's scoped state."
  ^String []
  (canonical-root (str (cwd)) nil))

(defn allowed-roots
  "Canonical absolute paths the current tool call may operate under: the primary
   cwd FIRST, then each bound filesystem root. Deduped; the primary is always
   present. The confinement set the editing layer's `safe-path` checks the target
   against."
  []
  (into []
        (comp (keep identity) (distinct))
        (cons (.getCanonicalPath (cwd)) (map :root *filesystem-roots*))))

(defn no-search-roots
  "Canonical paths of bound filesystem roots flagged `search: false` in the
   workspace catalog. `resolve-search-roots` prunes these from the DEFAULT grep
   sweep; explicit paths still reach them."
  []
  (into #{}
        (keep (fn [e]
                (when (:no-search? e) (:root e))))
        *filesystem-roots*))

(def ^:private temp-roots
  "System temp dirs (`/tmp` and the JVM `java.io.tmpdir`, e.g. `$TMPDIR`) the file
   tools may ALWAYS reach, independent of the workspace roots. Canonical (symlinks
   resolved, so macOS `/tmp` -> `/private/tmp`), computed once on first use; a
   non-existent/unresolvable entry is dropped."
  (delay (->> [(System/getProperty "java.io.tmpdir") "/tmp"]
              (keep (fn [s]
                      (when-not (str/blank? (str s))
                        (try (.toPath (.getCanonicalFile (java.io.File. ^String (str s))))
                             (catch Throwable _ nil)))))
              distinct
              vec)))

(defn- vis-always-roots
  "The state directory of this Vis (`paths/vis-home`), which the file tools may
   always reach, independent of workspace roots. Read at each call: a Vis with
   its own `VIS_HOME` does not reach `~/.vis` (#520)."
  []
  (try [(.toPath (.getCanonicalFile (java.io.File. (paths/vis-home))))] (catch Throwable _ [])))

(defn canonical-path
  "Resolve an absolute, normalized path. Propagate errors to the caller."
  ^Path [x]
  (.toPath (.getCanonicalFile (.toFile (.normalize (.toAbsolutePath (fs/path x)))))))

(defn resolve-file-path
  "Resolve a host file path with the same canonical root and always-access rules as the file tools.
   Bind *workspace-root* and *filesystem-roots* for the session before calling it."
  ^File [p]
  ;; Resolve `p` and confine it to the union of ALLOWED ROOTS: the primary
  ;; workspace cwd plus any extra filesystem roots bound for this turn. Relative
  ;; paths resolve against the primary root; an absolute path is taken as-is so
  ;; it may land under an added filesystem root. The confinement check runs on
  ;; CANONICAL paths (symlinks resolved, e.g. macOS /tmp -> /private/tmp) so it
  ;; matches the canonical allowed roots AND a symlink that points outside every
  ;; root is rejected. `..` traversal that escapes all roots is rejected too.
  (when (str/blank? (str p))
    (throw (ex-info "Path must be a non-blank string" {:type :workspace/blank-path :path p})))
  (let [cwd
        (cwd)

        ;; Keep filesystem resolution fresh: a bound root can be a symlink.
        canonical
        (canonical-path (fs/path cwd (paths/expand-home (str p))))

        covered?
        (fn [^Path root]
          (.startsWith canonical root))

        resolved?
        (or (covered? (canonical-path cwd))
            (some #(covered? (canonical-path (str %))) (keep :root *filesystem-roots*))
            (some covered? @temp-roots)
            (some covered? (vis-always-roots)))

        file
        (.toFile canonical)]

    (when-not resolved?
      (throw (ex-info (str "Path '" p "' escapes the allowed workspace roots")
                      {:type :workspace/path-escape :path (str p)})))
    ;; A live database (or claim) this process locks: one read from a file tool
    ;; would release its locks (see `paths/held-file?`).
    (when (paths/held-file? file)
      (throw
        (ex-info
          (str
            "Path '"
            p
            "' is a file this Vis process keeps locked while it runs; opening it here would release that lock")
          {:type :workspace/path-denied :path (str p) :reason :held-lock})))
    file))

(defn- file-path ^String [f] (.getCanonicalPath (io/file f)))

(defn trunk-root
  "The user's real working directory — where they launched `vis`.
   Canonical absolute path, never required to be a git repo.
   (`bin/vis-agent` preserves the invocation cwd
   as JVM user.dir even though it cd's to the repo for deps.)"
  ^String []
  (file-path (System/getProperty "user.dir")))

(defn- sanitize-id
  [s]
  (let [s (-> (str (or s "ws"))
              str/lower-case
              (str/replace #"[^a-z0-9._-]+" "-")
              (str/replace #"(^-+|-+$)" ""))]
    (if (str/blank? s) "ws" s)))

(defn repo-id-for
  "Stable per-root grouping id (sanitized basename + path hash).
   Groups the workspaces of one root together in listings; no git involved."
  [root]
  (let [root
        (file-path root)

        name
        (sanitize-id (.getName (io/file root)))

        hash
        (Long/toUnsignedString (Integer/toUnsignedLong (hash root)) 36)]

    (str name "-" hash)))

(defn- git*
  "Run `git <args>` inside `dir` and return `{:exit :out}` — `:exit` is nil when
   git could not be spawned or timed out. `env` entries are added to the child's
   environment (used to point git at a PRIVATE index). Deliberately LOCAL:
   `internal.git` already requires this namespace, so requiring it back would
   close a load cycle — but it keeps `internal.git/git-argv`'s contract:
   `--no-optional-locks`, so a workspace read never takes `.git/index.lock`
   away from a concurrent git."
  ([^File dir args] (git* dir args nil nil))
  ([^File dir args env] (git* dir args env nil))
  ([^File dir args env input]
   (try (let [pb
              (doto (ProcessBuilder. ^java.util.List
                                     (into ["git" "--no-optional-locks"] (map str) args))
                (.directory dir)
                (.redirectErrorStream true))

              _
              (doseq [[k v] env]
                (if (nil? v)
                  (.remove (.environment pb) (str k))
                  (.put (.environment pb) (str k) (str v))))

              p
              (.start pb)

              _
              (with-open [stream (.getOutputStream p)]
                (when input
                  (.write stream
                          (.getBytes ^String input java.nio.charset.StandardCharsets/UTF_8))))

              out
              (slurp (.getInputStream p))

              done
              (.waitFor p 120 java.util.concurrent.TimeUnit/SECONDS)]

          (when-not done (.destroyForcibly p))
          {:exit (when done (.exitValue p)) :out out})
        (catch Throwable t
          (cancellation/preserve-interrupt! t)
          {:exit nil :out (str (ex-message t))}))))

(def ^:private workspace-files-ttl-ms
  "How long one listing of a root answers later callers. The language guards of a
   session list the same root at the start of the same block, so they share one."
  2000)

(defonce ^:private workspace-file-listings
  ;; canonical root -> {:at epoch-ms :files (delay [absolute-path ...] or nil)}
  (atom {}))

(defn- listed-files
  "Absolute paths of the files that git sees under `root`, or nil without git."
  [^String root]
  (let [{:keys [exit out]} (git* (io/file root)
                                 ["ls-files" "-z" "--cached" "--others" "--exclude-standard"])]
    (when (= 0 exit)
      ;; git* merges stderr into stdout; a warning line never is a NUL-separated name.
      (into []
            (comp (remove str/blank?)
                  (remove #(str/includes? % "\n"))
                  (map #(str root File/separator %)))
            (str/split (str out) #"\u0000")))))

(defn workspace-files
  "Absolute paths of the files under `root` that git sees: tracked or untracked,
   never ignored. nil when `root` is not in a Git working tree or git fails.

   One listing answers every caller of the same root for `workspace-files-ttl-ms`,
   and concurrent callers wait for the same listing. This is the one place where
   extensions list a workspace, instead of a child process for each extension."
  [root]
  (let [root
        (.getAbsolutePath (io/file (str root)))

        now
        (util/now-ms)

        fresh?
        #(and % (< (- now (long (:at %))) (long workspace-files-ttl-ms)))

        listings
        (swap! workspace-file-listings (fn [m]
                                         (if (fresh? (clojure.core/get m root))
                                           m
                                           (-> (into {} (filter (comp fresh? val)) m)
                                               (assoc root {:at now
                                                            :files (delay (listed-files
                                                                            root))})))))]

    @(:files (clojure.core/get listings root))))

;; Lookup

(defn get
  "Return the workspace with `workspace-id`, or nil."
  [db-info workspace-id]
  (p/db-workspace-get db-info workspace-id))

(defn for-session
  "Workspace pinned to `session-state-id`, or nil."
  [db-info session-state-id]
  (p/db-workspace-for-session db-info session-state-id))

(defn workspace-with-session
  "Hydrate `workspace-id` with its pinned `session_state`. Returns
   `{:workspace <ws> :session-state <ss>}`."
  [db-info workspace-id]
  (when-let [ws (p/db-workspace-get db-info workspace-id)]
    {:workspace ws
     :session-state (some->> workspace-id
                             (p/db-session-state-list-for-workspace db-info)
                             first)}))

;; Mutations

(defn- insert-trunk!
  "Insert a fresh workspace row at `root` (default: the bound project folder, then
   the real cwd) and pin it to `session-state-id` when given."
  ([db-info session-state-id] (insert-trunk! db-info session-state-id (cwd-root)))
  ([db-info session-state-id root]
   (let [root
         (normalize-root root)

         ws
         (p/db-workspace-insert! db-info {:repo-id (repo-id-for root) :root root :state :active})]

     (when session-state-id (p/db-session-state-set-workspace! db-info session-state-id (:id ws)))
     ws)))

(defn ensure-workspace!
  "Find-or-create the session's workspace. The DEFAULT is the bound project
   folder (`*workspace-root*`), else the user's real cwd.
   Resume returns whatever workspace the session was pinned to. Idempotent per
   session-state."
  [db-info {:keys [session-state-id]}]
  (or (for-session db-info session-state-id) (insert-trunk! db-info session-state-id)))

(defn create-trunk-at!
  "Mint an unpinned workspace at `root`. Channels may pass a directory other than
   the launch directory; returns the workspace row whose `:id` is passed as
   `:workspace-id` at session creation."
  [db-info root]
  (insert-trunk! db-info nil root))

(defonce ^:private root-changes
  ;; How many times a session root moved in this process. A reader that groups
  ;; sessions by root, such as the gateway's project overview, keys its cache on it.
  (atom 0))

(defn root-change-count
  "How many session roots moved in this process. Include it in a cache key that
   depends on session roots."
  []
  @root-changes)

(defn change-root!
  "Repoint `session-state-id`'s primary workspace root to `path`. Relative paths
   resolve from the session's current root."
  [db-info session-state-id path]
  (let [current
        (for-session db-info session-state-id)

        input
        (some-> path
                str
                str/trim
                not-empty
                paths/expand-home)

        file
        (some-> input
                io/file)]

    (when-not file (throw (ex-info "Path is blank" {:type :workspace/blank-path :path path})))
    (when (and (not (.isAbsolute ^File file)) (nil? (:root current)))
      (throw (ex-info "Session workspace is unavailable"
                      {:type :workspace/no-root :session-state-id session-state-id})))
    (let [canon
          (normalize-root (if (.isAbsolute ^File file) file (io/file (:root current) file)))

          dir
          (io/file canon)]

      (when-not (.isDirectory ^File dir)
        (throw (ex-info (str "Not a directory: " path)
                        {:type :workspace/not-a-directory :path path})))
      (if (= canon (normalize-root (:root current)))
        current
        (let [ws (insert-trunk! db-info session-state-id canon)]
          (swap! root-changes inc)
          ws)))))

(defn- refile-session-project!
  "Put session `session-id` into the project bound to the root of `ws`. A session
   in no project stays in no project. With no project bound to the new root, the
   session leaves its project. A move out of a project also leaves its group."
  [db-info session-id ws]
  (when-let [session (p/db-get-session db-info session-id)]
    (when-let [current (:project-id session)]
      (let [target (some->> (:root ws)
                            (p/db-get-project-by-root db-info (or (:owner-id session) "local"))
                            :id)]
        (when (not= (str current) (str target))
          (p/db-set-session-project! db-info session-id target))))))

(defn change-session-root!
  "Repoint session `session-id` at `path` with `change-root!`, then keep its project
   with its root. Clients list a session under the project of its root, so a session
   filed in the old project and its group was in no list."
  [db-info session-id session-state-id path]
  (let [before
        (for-session db-info session-state-id)

        ws
        (change-root! db-info session-state-id path)]

    (when (and session-id (not= (:id before) (:id ws)))
      (refile-session-project! db-info session-id ws))
    ws))

(defn path-bindings
  "Resolve the display workspace to absolute host paths before sending bindings to a guest."
  [workspace fallback home]
  (let [root (.getAbsoluteFile (io/file (paths/expand-home (or (clojure.core/get workspace "root") fallback) home)))]
    (into {"project_root_path" (.getPath root)}
          (keep (fn [{:strs [python_name cwd]}]
                  (when (and python_name cwd)
                    (let [path (io/file (paths/expand-home cwd home))]
                      [python_name (.getPath (if (.isAbsolute path) path (io/file root cwd)))]))))
          (clojure.core/get workspace "filesystem_roots"))))
