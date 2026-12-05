(ns com.blockether.vis.internal.paths
  "Cross-platform path helpers. A LEAF namespace (no project deps) so any
   layer — core, extensions, tests — can normalize without a require cycle."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.wire :as wire]
            [taoensso.telemere :as tel])
  (:import [java.io File IOException]
           [java.nio ByteBuffer]
           [java.nio.channels FileChannel FileLock]
           [java.nio.charset StandardCharsets]
           [java.nio.file AtomicMoveNotSupportedException CopyOption FileAlreadyExistsException
            Files InvalidPathException LinkOption OpenOption Path Paths StandardCopyOption
            StandardOpenOption]
           [java.nio.file.attribute AclEntry AclEntryFlag AclEntryPermission AclEntryType
            AclFileAttributeView FileAttribute PosixFilePermission PosixFilePermissions]
           [java.time Instant LocalDate ZoneOffset]
           [java.time.format DateTimeFormatter DateTimeParseException]
           [java.util EnumSet Locale Set]
           [java.util.regex Pattern]))

(defn unixify
  "Normalize a path string to `/` separators on every OS. Java's `File`/`Path`
   APIs can hand back platform-native separators — so this is the single
   canonical normalizer.

   Use it ONLY where a path is DATA: compared, glob-matched, shown to the model,
   or embedded in a URL / wire / DB. NEVER for real filesystem I/O — `io/file`,
   `.exists`, JGit, nio all take native paths fine. Returns nil for nil input."
  ^String [s]
  (when s (.replace (str s) "\\" "/")))

(defn expand-home
  "Expand a leading `~` path segment to the user's home directory for filesystem
   I/O. Bare `~` becomes home; `~/…` and `~\\…` use native separators; `~user`,
   mid-path tildes, and ordinary paths pass through unchanged. Nil-safe and a
   no-op when home is unavailable."
  (^String [path] (expand-home path (System/getProperty "user.home")))
  (^String [path home]
   (let [^String path
         (some-> path
                 str)

         ^String home
         (some-> home
                 str
                 not-empty)]

     (cond (nil? path) nil
           (nil? home) path
           (= path "~") home
           (or (.startsWith path "~/") (.startsWith path "~\\"))
           (.getPath (java.io.File. home (subs path 2)))
           :else path))))

(defn abbreviate-home
  "Shorten an absolute path for DISPLAY by replacing the user's home dir with
   `~`, matching the footer/navigator/dialogs. Only rewrites when `path` is at
   or under home (so `/etc/x` and relative paths stay unchanged). Rendered
   descendants always use `/` separators; nil-safe."
  (^String [path] (abbreviate-home path (System/getProperty "user.home")))
  (^String [path home]
   (let [path
         (some-> path
                 str)

         home
         (some-> home
                 str
                 not-empty)]

     (if-not (and path home)
       path
       (try (let [^Path raw-path
                  (Paths/get path (make-array String 0))

                  ^Path normalized-path
                  (.normalize (.toAbsolutePath raw-path))

                  ^Path normalized-home
                  (.normalize (.toAbsolutePath (Paths/get home (make-array String 0))))]

              (cond (not (.isAbsolute raw-path)) path
                    (= normalized-path normalized-home) "~/"
                    (.startsWith normalized-path normalized-home)
                    (str "~/" (unixify (.toString (.relativize normalized-home normalized-path))))
                    :else path))
            (catch Throwable _ path))))))

(def ^:private prefix-pattern-limit 8)

(defonce ^:private prefix-patterns
  ;; `{prefix Pattern}`. A rendered line carries at most three live prefixes (root, its
  ;; `~/` spelling, home), and building the matcher cost 4.6 us per call, so a pattern
  ;; is compiled once per prefix and the map is capped.
  (atom {}))

(defn- prefix-pattern
  "The compiled `compact-path-text` matcher for `prefix`, built once per prefix."
  ^Pattern [^String prefix]
  (or (get @prefix-patterns prefix)
      (let [pattern
            (re-pattern
              (str "(?<![\\p{L}\\p{N}_./\\\\:~%-])"
                   (str/join "[/\\\\]" (map #(Pattern/quote %) (str/split (unixify prefix) #"/")))
                   "(?:([/\\\\])(?=[^\\s\"'`),;\\]}])|[/\\\\]?(?=$|[\\s\"'`),;\\]}]))"))]
        (swap! prefix-patterns
               (fn [cache] (if (< (count cache) prefix-pattern-limit) (assoc cache prefix pattern) {prefix pattern})))
        pattern)))

(defn compact-path-text
  "Shorten absolute path prefixes inside DISPLAY text: `root` (and its `~/` spelling)
   becomes relative and the user's home dir becomes `~`, the spelling the footer,
   navigator and dialogs use. Embedded URL paths and sibling names that merely START
   with a prefix stay unchanged. A nil `root` shortens home alone; non-string `text`
   passes through. One matcher is compiled per prefix and reused."
  ([root text] (compact-path-text root text (System/getProperty "user.home")))
  ([root text home]
   (if-not (string? text)
     text
     (reduce (fn [text [prefix replacement]]
               (if (str/blank? prefix)
                 text
                 (str/replace text
                              (prefix-pattern prefix)
                              (fn [[_ separator]]
                                (if separator (if (= replacement ".") "" "~/") replacement)))))
             text
             (distinct [[root "."] [(when root (abbreviate-home root home)) "."] [home "~"]])))))

(defn shell-path
  "Render `path` for DISPLAY as one copyable POSIX shell word. A path at or under
   home reads `~/…` with `~/` left unquoted, so the shell still expands it; a
   remainder holding anything beyond `[A-Za-z0-9_@%+=:,./-]` is single-quoted.
   Nil-safe."
  (^String [path] (shell-path path (System/getProperty "user.home")))
  (^String [path home]
   (when-let [display (abbreviate-home path home)]
     (let [tilde? (str/starts-with? display "~/")
           word (if tilde? (subs display 2) display)]

       (str (when tilde? "~/")
            (if (re-matches #"[A-Za-z0-9_@%+=:,./-]*" word)
              word
              (str "'" (str/replace word "'" "'\\''") "'")))))))

(defn ancestor-chain
  "`dir` and each parent up to the filesystem root, nearest first, as a lazy seq.
   `dir` is a `File` or a `Path`, and each item has the same type. Nil gives an empty
   seq. Make `dir` absolute or canonical first, because a relative path stops at its
   first segment."
  [dir]
  (if (instance? Path dir)
    (take-while some?
                (iterate (fn [^Path p]
                           (.getParent p))
                         dir))
    (take-while some?
                (iterate (fn [^File f]
                           (.getParentFile f))
                         dir))))

(defn nearest-ancestor
  "The first item of [[ancestor-chain]] of `dir` for which `pred` is true, or nil.
   For example, `(nearest-ancestor #(.exists (File. ^File % \".git\")) dir)`."
  [pred dir]
  (some #(when (pred %) %) (ancestor-chain dir)))

(defn runtime-dir-setting
  "The task runtime directory: JVM property `vis.runtime.dir`, then `VIS_RUNTIME_DIR`.
   Empty is unset. A set value holds worker control endpoints and temporary files (#423)."
  []
  (or (not-empty (System/getProperty "vis.runtime.dir"))
      (not-empty (System/getenv "VIS_RUNTIME_DIR"))))

(defn- refuse-runtime-dir!
  [setting reason]
  (throw (ex-info (str "VIS_RUNTIME_DIR " (wire/json-str (str setting)) " " reason ".")
                  {:type :vis/runtime-dir :runtime-dir (str setting) :reason reason})))

(defn- shared-permissions
  "The group and other permissions of `path`, without following a symbolic link."
  [^Path path]
  (filter #{PosixFilePermission/GROUP_READ PosixFilePermission/GROUP_WRITE
            PosixFilePermission/GROUP_EXECUTE PosixFilePermission/OTHERS_READ
            PosixFilePermission/OTHERS_WRITE PosixFilePermission/OTHERS_EXECUTE}
          (Files/getPosixFilePermissions path (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))))

(defn runtime-dir
  "The checked task runtime directory, or nil when it is unset. A set value fails
   closed and never falls back to `/tmp`: it must be an existing absolute directory
   without symbolic links that only its owner can write. A refusal is
   `:vis/runtime-dir` and names its reason."
  ^Path []
  (when-let [setting (runtime-dir-setting)]
    (let [^Path path (try (Path/of ^String setting (make-array String 0))
                          (catch InvalidPathException _
                            (refuse-runtime-dir! setting "is not a path")))]
      (when-not (.isAbsolute path) (refuse-runtime-dir! setting "is not an absolute path"))
      (let [^Path real (try (.toRealPath path (make-array LinkOption 0))
                            (catch IOException _ (refuse-runtime-dir! setting "does not exist")))]
        (when-not (= real (.normalize path))
          (refuse-runtime-dir! setting (str "contains a symbolic link; use " real)))
        (when-not (Files/isDirectory real (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
          (refuse-runtime-dir! setting "is not a directory"))
        (when (some #{PosixFilePermission/GROUP_WRITE PosixFilePermission/OTHERS_WRITE}
                    (shared-permissions real))
          (refuse-runtime-dir! setting "is writable by other users"))
        real))))

(defn install-temp-dir!
  "Point `java.io.tmpdir` at the private `tmp` directory in the task runtime
   directory, and return it. Return nil and change nothing when the setting is
   unset. Run it at startup: the one-argument `createTempFile` forms keep the
   startup value, so their callers pass [[temp-dir]]. A second run keeps the same
   directory."
  ^Path []
  (when-let [^Path root (runtime-dir)]
    (let [dir (.resolve root "tmp")
          no-follow (into-array LinkOption [LinkOption/NOFOLLOW_LINKS])]

      (try (Files/createDirectory dir
                                  (into-array FileAttribute
                                              [(PosixFilePermissions/asFileAttribute
                                                 (PosixFilePermissions/fromString "rwx------"))]))
           (catch FileAlreadyExistsException _ nil))
      (when-not (and (Files/isDirectory dir no-follow)
                     (= (Files/getOwner dir no-follow) (Files/getOwner root no-follow))
                     (empty? (shared-permissions dir)))
        (refuse-runtime-dir! root
                             (str "has a " dir " that is not a private directory of its owner")))
      (System/setProperty "java.io.tmpdir" (str dir))
      dir)))

(defn temp-dir
  "The directory for temporary files: `java.io.tmpdir`, which [[install-temp-dir!]]
   moves into the task runtime directory. Give it to every `createTempFile` and
   `createTempDirectory` call."
  ^File []
  (File. (System/getProperty "java.io.tmpdir")))

(defn temp-env
  "The `TMPDIR` of a child process when the task runtime directory is set, else an
   empty map, so the child keeps its inherited value."
  []
  (if (runtime-dir-setting) {"TMPDIR" (str (temp-dir))} {}))

(defn vis-home
  "Vis' state directory: the `vis.home` system property, then `VIS_HOME`, then
   `~/.vis`. Empty is unset; a relative value or a leading `~` resolves to an
   absolute path. Every state path (database, logs, tokens, caches) is below it,
   so a Vis that runs with its own `VIS_HOME` never touches `~/.vis` (#455). A
   function, read at runtime, so native-image never folds the builder's home in."
  ^String []
  (if-let [setting (or (not-empty (System/getProperty "vis.home"))
                       (not-empty (System/getenv "VIS_HOME")))]
    (.getAbsolutePath (File. (expand-home setting)))
    (str (System/getProperty "user.home") "/.vis")))

(defn extension-approvals-dir
  "Return the host-only extension approval catalog path."
  ^String []
  (.getPath (File. (.getCanonicalFile (File. (vis-home))) "extension-approvals")))

(defn ensure-extension-approvals-dir!
  "Create the host catalog. A confinement layer that binds paths needs it to exist."
  ^Path []
  (let [dir (.toPath (File. (extension-approvals-dir)))
        attrs (make-array FileAttribute 0)
        no-follow (into-array LinkOption [LinkOption/NOFOLLOW_LINKS])]
    (Files/createDirectories (.getParent dir) attrs)
    (try (Files/createDirectory dir
                                (if (contains? (.supportedFileAttributeViews (.getFileSystem dir)) "posix")
                                  (into-array FileAttribute
                                              [(PosixFilePermissions/asFileAttribute
                                                 (PosixFilePermissions/fromString "rwx------"))])
                                  attrs))
         (catch FileAlreadyExistsException _))
    (when-not (and (Files/isDirectory dir no-follow)
                   (= dir (.toRealPath dir (make-array LinkOption 0))))
      (throw (ex-info "The approval catalog must be a directory, not a link." {:vis/user-error true})))
    dir))

(defn logs-dir
  "Root for diagnostic logs and reports: the `vis.logs.dir` system property, else
   `~/.vis/logs`. Writers use UTC date directories below it. This dedicated root
   is accessible to the file tools and sandbox without exposing configuration,
   session databases or gateway tokens. The `:test` alias points it at `target/`."
  ^String []
  (or (not-empty (System/getProperty "vis.logs.dir")) (str (vis-home) "/logs")))

(defn ensure-logs-dir!
  "Create `~/.vis/logs` (and parents) when absent; return its path string.
   Never throws."
  ^String []
  (let [d (logs-dir)]
    (try (.mkdirs (java.io.File. d)) (catch Throwable _ nil))
    d))

(defn log-date-dir
  "Diagnostic directory for an instant's UTC date: `~/.vis/logs/YYYY-MM-DD`.
   Defaults to now; does not create directories. Long-lived writers retain the
   path chosen at startup rather than switching files at midnight."
  (^String [] (log-date-dir (Instant/now)))
  (^String [^Instant instant]
   (str (logs-dir)
        "/"
        (.format DateTimeFormatter/ISO_LOCAL_DATE (.atOffset instant ZoneOffset/UTC)))))

(defn ensure-log-date-dir!
  "Create the UTC date directory and return its path. Filesystem errors propagate."
  (^String [] (ensure-log-date-dir! (Instant/now)))
  (^String [^Instant instant]
   (let [dir (log-date-dir instant)]
     (Files/createDirectories (.toPath (File. dir))
                              (make-array java.nio.file.attribute.FileAttribute 0))
     dir)))

(defn log-date-dirs
  "Existing UTC date directories, newest first. Ignores files, invalid dates and
   symlinks; retention and session log lookup share this directory boundary."
  []
  (->> (.listFiles (File. (logs-dir)))
       (filter (fn [^File dir]
                 (and (.isDirectory dir)
                      (not (Files/isSymbolicLink (.toPath dir)))
                      (re-matches #"\d{4}-\d{2}-\d{2}" (.getName dir))
                      (try (LocalDate/parse (.getName dir)) (catch DateTimeParseException _ nil)))))
       (sort-by #(.getName ^File %) #(compare %2 %1))))

(defn sandbox-defs-dir
  "Directory for persisted Python sandbox helper definitions: the `vis.sandbox.dir`
   system property, else `~/.vis/sandbox`. Its own subdir (not `~/.vis`) for the
   same reason as `logs-dir`: nothing here needs to sit beside the session DB or
   the gateway token. The `:test` alias points it at `target/`."
  ^String []
  (or (not-empty (System/getProperty "vis.sandbox.dir")) (str (vis-home) "/sandbox")))

(defn sandbox-defs-file
  "File holding ONE session's persisted sandbox helper definitions —
   `~/.vis/sandbox/<session-id>.py`. The sandbox dies with the process, so this
   is what re-creates a session's own `def`s in a fresh one. The id is reduced
   to a safe file name; every other character becomes `_`."
  ^String [session-id]
  (str (sandbox-defs-dir) "/" (.replaceAll (str session-id) "[^A-Za-z0-9_.-]" "_") ".py"))

(defn sandbox-spill-dir
  "Directory for ONE session's spilled sandbox values — `~/.vis/sandbox/<session-id>.spill`.
   It holds large text and bytes values that the snapshot budget left out, beside
   [[sandbox-defs-file]]. The id is reduced to a safe file name like there."
  ^String [session-id]
  (str (sandbox-defs-dir) "/" (.replaceAll (str session-id) "[^A-Za-z0-9_.-]" "_") ".spill"))

(defn sandbox-turns-dir
  "Directory for ONE session's sandbox state at the end of each turn —
   `~/.vis/sandbox/<session-id>.turns`. It holds `<turn-id>.py` and `<turn-id>.spill`
   with the layout of [[sandbox-defs-file]] and [[sandbox-spill-dir]], so a fork at a
   turn starts from the state of that turn. The id is reduced to a safe file name."
  ^String [session-id]
  (str (sandbox-defs-dir) "/" (.replaceAll (str session-id) "[^A-Za-z0-9_.-]" "_") ".turns"))

(defn- existing-parent
  ^Path [^Path path]
  (let [opts (make-array LinkOption 0)]
    (loop [dir (.toAbsolutePath path)]
      (if (or (nil? (.getParent dir)) (Files/exists dir opts)) dir (recur (.getParent dir))))))

(defn- owner-acl
  [^Path path directory?]
  (let [user
        (.lookupPrincipalByName (.getUserPrincipalLookupService (.getFileSystem path))
                                (System/getProperty "user.name"))

        entry
        (-> (AclEntry/newBuilder)
            (.setType AclEntryType/ALLOW)
            (.setPrincipal user)
            (.setPermissions ^Set (EnumSet/allOf AclEntryPermission)))]

    (when directory?
      (let [^Set flags #{AclEntryFlag/FILE_INHERIT AclEntryFlag/DIRECTORY_INHERIT}]
        (.setFlags entry flags)))
    (reify
      FileAttribute
        (name [_] "acl:acl")
        (value [_] [(.build entry)]))))

(defn- private-attributes
  [^Path path directory?]
  (let [store (Files/getFileStore (existing-parent path))]
    (into-array FileAttribute
                [(cond (.supportsFileAttributeView store "posix")
                       (PosixFilePermissions/asFileAttribute
                         (PosixFilePermissions/fromString (if directory? "rwx------" "rw-------")))
                       (.supportsFileAttributeView store AclFileAttributeView)
                       (owner-acl path directory?)
                       :else (throw (ex-info "The file system does not support private paths."
                                             {:type :vis/private-attributes-unavailable
                                              :path (str path)})))])))

(defn create-private-dirs!
  "Create `dir` and its missing parents for the owner only. Do not change existing directories."
  ^Path [dir]
  (let [^Path path (if (instance? Path dir) dir (.toPath (File. (str dir))))]
    (Files/createDirectories path (private-attributes path true))))

(defn open-private-lock!
  "Open a lock file for writing. If it does not exist, create it for the owner only."
  ^FileChannel [^Path path]
  (FileChannel/open path
                    ^Set #{StandardOpenOption/CREATE StandardOpenOption/WRITE}
                    (private-attributes (.getParent (.toAbsolutePath path)) false)))

(defn spit-private!
  "Write `content`, a string or a byte array, to `path` atomically in an owner-only
   file. A failure keeps the previous file and leaves no temporary file. A symbolic link path writes its
   target. Missing parent directories are created owner-only. A filesystem without
   atomic moves gets a plain replace unless `:atomic?` is true.

   The data goes to the disk before the move, so the file also survives an OS crash
   or a power loss. `:fsync? false` skips that step for a file that changes often:
   the file then survives a killed process, but not always an OS crash."
  [path content & {:keys [fsync? atomic?] :or {fsync? true}}]
  (let [^Path given
        (.toPath (File. (str path)))

        ^Path target
        (if (Files/isSymbolicLink given) (.toRealPath given (make-array LinkOption 0)) given)

        ^Path dir
        (or (.getParent target) (.toPath (File. ".")))

        ^Path tmp
        (.resolve dir (str "." (.getFileName target) ".tmp-" (java.util.UUID/randomUUID)))]

    (create-private-dirs! dir)
    (try
      (Files/createFile tmp (private-attributes dir false))
      (with-open [ch (FileChannel/open tmp (into-array OpenOption [StandardOpenOption/WRITE]))]
        (let [buf (ByteBuffer/wrap (if (bytes? content)
                                     ^bytes content
                                     (.getBytes ^String content StandardCharsets/UTF_8)))]
          (while (.hasRemaining buf) (.write ch buf)))
        (when fsync? (.force ch true)))
      (try (Files/move tmp target (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE]))
           (catch AtomicMoveNotSupportedException e
             (when atomic? (throw e))
             (tel/log!
               {:level :debug :id ::atomic-move-unsupported :data {:dir (str dir)} :error e})
             (Files/move tmp target (into-array CopyOption [StandardCopyOption/REPLACE_EXISTING]))))
      nil
      (finally (try (Files/deleteIfExists tmp)
                    (catch Throwable e
                      (tel/log!
                        {:level :warn :id ::temp-file-left :data {:path (str tmp)} :error e})))))))

(defn delete-private!
  "Delete the secret file at `path`, the counterpart of [[spit-private!]]. An absent
   file is not an error. Throws when the file stays, so a sign-out never reports
   success while the credential is still on disk."
  [path]
  (try (Files/deleteIfExists (.toPath (File. (str path))))
       nil
       (catch IOException e
         (throw (ex-info (str "Could not delete " path ".")
                         {:type :vis/private-file-delete-failed :path (str path)}
                         e)))))

(defn process-id
  "This JVM's OS process id. Read fresh so native-image never bakes the builder's
   pid into the installed binary."
  ^long []
  (.pid (java.lang.ProcessHandle/current)))

(defonce ^:private lock-holders
  ;; Files whose OS locks this process depends on, by owner: `{owner #{path}}`,
  ;; canonical path strings. See `held-file?` for why they are off limits.
  (atom {}))

(defn canonical-file
  "Canonical form of `f`. When the file system cannot canonicalize it, log that and
   return its absolute form."
  ^File [^File f]
  (try (.getCanonicalFile f)
       (catch IOException e
         (tel/log! {:level :debug :id ::canonical-path-failed :data {:path (.getPath f)} :error e})
         (.getAbsoluteFile f))))

(defn- canonical-path
  "Canonical path string of `f` (a `File`, `Path` or string), as [[canonical-file]] finds it."
  ^String [f]
  (.getPath (canonical-file (if (instance? File f) ^File f (File. (str f))))))

(defn hold-files!
  "Record that `owner` holds OS locks on `files` (they need not exist yet), so the
   rest of this process leaves them alone (see `held-file?`). Replaces what
   `owner` held before. Answers nil."
  [owner files]
  (swap! lock-holders assoc owner (into #{} (map canonical-path) files))
  nil)

(defn release-held-files!
  "Forget `owner`'s files once it holds no more locks on them. Answers nil."
  [owner]
  (swap! lock-holders dissoc owner)
  nil)

(defn held-files
  "Canonical path strings of every file this process holds OS locks on."
  []
  (into #{} cat (vals @lock-holders)))

(defn held-file?
  "True when `f` names a file this process holds OS locks on, such as a live SQLite
   database with its `-wal` and `-shm` companions. POSIX record locks belong to the
   PROCESS, not to a descriptor: closing ANY descriptor of the file drops every
   lock the process holds on it. One read of a live `store.db-shm` by a file tool
   therefore releases SQLite's wal-index locks; the next process to open the
   database then truncates the `-shm` this process still has mapped, and its next
   write dies with SIGBUS. Code that opens user-chosen files must refuse or skip
   held ones."
  [f]
  (let [held (held-files)]
    (and (boolean (seq held)) (contains? held (canonical-path f)))))

(defonce ^:private held-claims
  ;; Claims THIS process holds, by absolute path: `{path [channel lock]}`. The
  ;; channel stays open deliberately — the OS drops its lock when the process
  ;; dies, including a kill that runs no shutdown hook, and that is what makes a
  ;; claim a liveness signal instead of one more stale marker file.
  (atom {}))

(def ^:private claim-file-name
  "Lock token inside a claimed directory. It carries no content: holding the lock
   is the whole signal."
  ".vis-live")

(defn- claim-file ^File [^File dir] (File. dir ^String claim-file-name))

(defonce ^:private claim-lock
  ;; ONE monitor for the claim decisions of this process. See `with-claim-lock`.
  (Object.))

(def ^:private store-lock-name
  "Lock file in a store root. Its OS lock keeps the claim decisions of all processes apart."
  ".vis-claims.lock")

(defn with-claim-lock
  "Call `f` while this process holds its claim lock, and answer what `f` answers.
   A sweep holds the lock while it judges and deletes a directory. A publisher
   holds it while it creates and claims a directory, before it fills it. So a
   sweep deletes a directory before the claim or not at all.

   With `root`, also hold an exclusive OS lock on the store lock file in `root`.
   This keeps a sweep and a publisher in two processes apart as well. Without
   `root`, a sweep in another process can judge a directory free before the claim."
  ([f] (locking claim-lock (f)))
  ([^File root f]
   (locking claim-lock
     (.mkdirs root)
     (with-open [channel
                 (FileChannel/open (.toPath (File. root ^String store-lock-name))
                                   (into-array OpenOption
                                               [StandardOpenOption/CREATE StandardOpenOption/READ
                                                StandardOpenOption/WRITE]))

                 _lock
                 (.lock channel)]

       (f)))))

(defn claim-dir-required!
  "Take a process-lifetime claim or throw. The caller holds the store claim lock."
  ^File [^File dir]
  (let [path (.getAbsolutePath dir)]
    (when-not (contains? @held-claims path)
      (let [file (claim-file dir)
            failure #(ex-info "Could not claim the artifact directory"
                              {:type :vis/claim-unavailable :path path} %)]
        (try
          (let [channel (FileChannel/open (.toPath file)
                                         (into-array OpenOption
                                                     [StandardOpenOption/CREATE
                                                      StandardOpenOption/READ
                                                      StandardOpenOption/WRITE]))]
            (try
              (if-let [^FileLock lock (.tryLock channel 0 Long/MAX_VALUE true)]
                (do (hold-files! [::claim path] [file])
                    (swap! held-claims assoc path [channel lock]))
                (throw (failure nil)))
              (catch Throwable t (.close channel) (throw t))))
          (catch java.io.IOException e (throw (failure e))))))
    dir))

(defn claim-dir!
  "Best-effort process-lifetime claim for stores that can fall back to age."
  ^File [^File dir]
  (locking claim-lock
    (try (claim-dir-required! dir) (catch Throwable _ dir))))

(defn claim-state
  "How `dir`'s in-use claim stands right now: `:held` while some process still
   serves it, `:free` once every claimant is gone, and `:none` for a directory
   that carries no claim at all — one written before claims existed, or one
   nobody ever used. Never throws; a claim that cannot be tested reads as
   `:held`, because being wrong about a live directory deletes work in use."
  [^File dir]
  (let [file (claim-file dir)]
    (cond (contains? @held-claims (.getAbsolutePath dir)) :held
          (not (.isFile file)) :none
          :else (try (with-open [channel (FileChannel/open (.toPath file)
                                                           (into-array OpenOption
                                                                       [StandardOpenOption/READ
                                                                        StandardOpenOption/WRITE]))]
                       (if-let [^FileLock lock (.tryLock channel 0 Long/MAX_VALUE false)]
                         (do (.release lock) :free)
                         :held))
                     (catch Throwable _ :held)))))

(defn scratch-root
  "The store of temporary files that Vis owns for sessions."
  ^File []
  (let [^String root (or (not-empty (System/getProperty "vis.scratch.dir"))
                         (str (vis-home) "/scratch"))]
    (File. root)))

(defn scratch-directory
  "The claim directory of a canonical session ID, or nil for any other name."
  ^File [session-id]
  (when (re-matches #"[a-f0-9]{8}(?:-[a-f0-9]{4}){3}-[a-f0-9]{12}" (str session-id))
    (File. (scratch-root) (str session-id))))

(defn- real-directory?
  [^File dir]
  (Files/isDirectory (.toPath dir) (into-array LinkOption [LinkOption/NOFOLLOW_LINKS])))

(defn release-dir-claim!
  "Release this process's claim after the directory's users stop.
   The caller holds the store claim lock. Other processes can still hold claims."
  [^File dir]
  (let [path (.getAbsolutePath dir)]
    (when-let [[^FileChannel channel ^FileLock lock] (get @held-claims path)]
      (.release lock)
      (.close channel)
      (swap! held-claims dissoc path)
      (release-held-files! [::claim path]))))

(defonce ^:private scratch-users (atom {}))

(defn- retain-scratch-dir!
  "Return one user's idempotent release function. The caller holds the claim lock."
  [^File dir open?]
  (let [path (.getAbsolutePath dir)
        users (long (get @scratch-users path 0))
        released? (atom false)]
    (when (zero? users)
      (when-not open?
        (throw (IOException. (str "The session no longer owns scratch " dir))))
      (claim-dir! dir)
      (when-not (contains? @held-claims path)
        (throw (IOException. (str "Cannot claim the scratch directory " dir)))))
    (swap! scratch-users assoc path (inc users))
    (fn []
      (with-claim-lock
        (fn []
          (when (compare-and-set! released? false true)
            (if (= 1 (get @scratch-users path))
              (do (release-dir-claim! dir) (swap! scratch-users dissoc path))
              (swap! scratch-users update path dec))))))))

(defn claim-session-scratch!
  "Create session scratch and return `{:path :release!}`. The lock is outside `tmp`.
   `db-file` identifies the store that can judge whether the session still exists."
  [session-id db-file]
  (when-let [dir (scratch-directory session-id)]
    (let [root (scratch-root)
          tmp (File. dir "tmp")]
      (create-private-dirs! root)
      (when-not (real-directory? root)
        (throw (IOException. (str "Cannot create the scratch directory " root))))
      (with-claim-lock root
        (fn []
          (create-private-dirs! dir)
          (when-not (real-directory? dir)
            (throw (IOException. (str "Cannot create the scratch directory " dir))))
          (when db-file
            (let [store (File. dir ".vis-db")]
              (when-not (.exists store)
                (spit-private! store db-file :fsync? false))))
          (create-private-dirs! tmp)
          (when-not (real-directory? tmp)
            (throw (IOException. (str "Cannot create the scratch directory " tmp))))
          {:path (.getCanonicalPath tmp)
           :release! (retain-scratch-dir! dir true)})))))

(defn retain-session-scratch!
  "Keep an open session's scratch in use for a managed child process."
  [scratch]
  (when scratch
    (let [^File parent (.getParentFile (File. ^String scratch))
          ^File dir (when parent (scratch-directory (.getName parent)))]
      (when-not (and dir (= scratch (.getCanonicalPath (File. dir "tmp"))))
        (throw (IOException. (str "Invalid session scratch directory " scratch))))
      (with-claim-lock #(retain-scratch-dir! dir false)))))

(defn scratch-env
  "The environment variables that name a session's writable scratch directory."
  [dir]
  (when dir {"TMPDIR" dir "VIS_SESSION_TMPDIR" dir}))

(def ^:private process-roles
  "What a vis PROCESS may call itself: the TUI, the gateway daemon, or the
   short-lived CLI."
  #{"gateway" "tui" "vis"})

(def ^:private log-roles "Every vis writer whose diagnostics land in `~/.vis/logs`." process-roles)

(def ^:private process-start-time
  ;; Delay the clock read so native-image does not bake in its builder's date.
  (delay (Instant/now)))

(defn set-log-role!
  "Set this process's diagnostic role before its first log path is opened.
   Accepted roles are `tui`, `gateway`, and `vis` (short-lived CLI work)."
  [role]
  (let [role (name role)]
    (when-not (contains? process-roles role)
      (throw (ex-info (str "unknown log role: " role) {:role role :allowed process-roles})))
    (System/setProperty "vis.log.role" role)
    role))

(defn process-role
  "This process's role: `gateway`, `tui` or `vis` (short-lived CLI work, the default)."
  ^String []
  (let [role (System/getProperty "vis.log.role")]
    (if (contains? process-roles role) role "vis")))

(defn log-file
  "Diagnostic log file for this process. The name carries its role, UTC start
   time, and pid: `~/.vis/logs/YYYY-MM-DD/<role>-<yyyyMMddTHHmmssZ>-pid<pid>.log`.

   TUI and gateway are separate writers because Telemere rotates by renaming its
   file; sharing a path lets the non-rotating process keep writing to an orphaned
   descriptor. Embedded Python belongs to the gateway stream rather than a third
   file. The active `.log` remains tail-able and Telemere gzip-compresses rotated
   parts; housekeeping removes stale generations by age."
  (^String [] (log-file (process-role)))
  (^String [role]
   (let [role (name role)]
     (when-not (contains? log-roles role)
       (throw (ex-info (str "unknown log role: " role) {:role role :allowed log-roles})))
     (let [instant @process-start-time
           stamp (.format (.withZone (DateTimeFormatter/ofPattern "yyyyMMdd'T'HHmmss'Z'"
                                                                  Locale/ROOT)
                                     ZoneOffset/UTC)
                          instant)]

       (str (ensure-log-date-dir! instant) "/" role "-" stamp "-pid" (process-id) ".log")))))

(defn entry-project-path
  "The project of one extension entry inside `root` (#399): the nearest ancestor
   directory that holds a `.vis` directory, relative to `root`. Returns \"\" for
   `root` itself and nil for an entry outside `root`."
  [entry root]
  (when root
    (let [^java.nio.file.Path root
          (.toPath (.getCanonicalFile (io/file root)))

          ^java.nio.file.Path entry
          (.toPath (.getCanonicalFile (io/file entry)))]

      (when (and (.startsWith entry root) (not= entry root))
        (let [project (nearest-ancestor (fn [^java.nio.file.Path dir]
                                          (or (= dir root)
                                              (.isDirectory (io/file (.toFile dir) ".vis"))))
                                        (.getParent entry))]
          (if (or (nil? project) (= project root))
            ""
            (str (.relativize root ^java.nio.file.Path project))))))))
