(ns com.blockether.vis.internal.runtime.packages
  "Verified runtime package descriptors and confined package tools."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.gateway :as gateway]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.config.sources :as config-sources]
            [com.blockether.vis.internal.config.validation :as validation]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.sandbox.egress-proxy :as egress]
            [com.blockether.vis.internal.sandbox.gateway :as sandbox]
            [com.blockether.vis.internal.sandbox.jail :as jail]
            [com.blockether.vis.internal.sandbox.package-process :as package-process]
            [com.blockether.vis.internal.util :as util]
            [taoensso.telemere :as tel])
  (:import (com.fasterxml.jackson.core JsonFactory
                                       JsonParser
                                       JsonParser$Feature
                                       JsonToken
                                       StreamReadConstraints)
           (java.io Closeable DataOutputStream IOException InputStream OutputStream)
           (java.nio ByteBuffer)
           (java.nio.charset StandardCharsets)
           (java.nio.file CopyOption
                          Files
                          FileVisitResult
                          InvalidPathException
                          LinkOption
                          OpenOption
                          Path
                          SimpleFileVisitor
                          StandardCopyOption)
           (java.nio.file.attribute BasicFileAttributes FileAttribute FileTime PosixFilePermissions)
           (java.security DigestOutputStream MessageDigest)
           (java.util Locale UUID)
           (java.util.concurrent CompletableFuture ExecutionException TimeUnit TimeoutException)))

(set! *warn-on-reflection* true)

(def ^:private ^"[Ljava.nio.file.LinkOption;" no-follow
  (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))

(def ^:private ^"[Ljava.nio.file.LinkOption;" follow-links (make-array LinkOption 0))

(def ^:private ^"[Ljava.nio.file.OpenOption;" open-no-follow
  (into-array OpenOption [LinkOption/NOFOLLOW_LINKS]))

(def ^:private ^String descriptor-name "vis-runtime.json")

(def ^:private ^:const descriptor-limit (* 512 1024))

(def ^:private placeholder-pattern #"\$\{([^}]*)(?:\}|$)")

(defn- refuse!
  ([message] (refuse! message nil))
  ([message data] (throw (ex-info message (assoc data :vis/user-error true)))))

(def ^:private ^JsonFactory json-factory
  (doto (JsonFactory.)
    (.enable JsonParser$Feature/STRICT_DUPLICATE_DETECTION)
    (.setStreamReadConstraints (-> (StreamReadConstraints/builder)
                                   (.maxNestingDepth 128)
                                   .build))))

(defn- json-value
  [^JsonParser parser]
  (condp identical? (.currentToken parser)
    JsonToken/START_OBJECT (loop [object (transient {})]
                             (if (= JsonToken/END_OBJECT (.nextToken parser))
                               (persistent! object)
                               (let [field (.currentName parser)]
                                 (.nextToken parser)
                                 (recur (assoc! object field (json-value parser))))))
    JsonToken/START_ARRAY (loop [items (transient [])]
                            (if (= JsonToken/END_ARRAY (.nextToken parser))
                              (persistent! items)
                              (recur (conj! items (json-value parser)))))
    JsonToken/VALUE_STRING (.getText parser)
    JsonToken/VALUE_NUMBER_INT (.getNumberValue parser)
    JsonToken/VALUE_NUMBER_FLOAT (.getDecimalValue parser)
    JsonToken/VALUE_TRUE true
    JsonToken/VALUE_FALSE false
    JsonToken/VALUE_NULL nil))

(defn read-object!
  "Read one UTF-8 JSON object. The caller must bound the bytes before it reads them."
  [^bytes bytes message]
  (or (try (let [text (str (.decode (.newDecoder StandardCharsets/UTF_8) (ByteBuffer/wrap bytes)))]
             (with-open [^JsonParser parser (.createParser json-factory text)]
               (when (= JsonToken/START_OBJECT (.nextToken parser))
                 (let [object (json-value parser)]
                   (when (nil? (.nextToken parser)) object)))))
           (catch Exception _ nil))
      (refuse! message)))

(defn- path ^Path [value] (if (instance? Path value) value (.toPath (io/file value))))

(defn- directory!
  ^Path [dir]
  (when-not (or (string? dir) (instance? Path dir) (instance? java.io.File dir))
    (refuse! "Select an explicit runtime package directory."))
  (try (let [root (.toAbsolutePath (path dir))]
         (when-not (Files/isDirectory root no-follow)
           (refuse! "Select an existing runtime package directory, not a link."))
         (.toRealPath root follow-links))
       (catch InvalidPathException _ (refuse! "Select a valid runtime package directory path."))
       (catch IOException _ (refuse! "Select a readable runtime package directory."))))

(defn- platform-token
  []
  (let [os
        (str/lower-case (System/getProperty "os.name"))

        arch
        (str/lower-case (System/getProperty "os.arch"))]

    (str (cond (or (str/starts-with? os "mac") (= os "darwin")) "darwin"
               (str/starts-with? os "windows") "windows"
               (str/starts-with? os "linux") "linux"
               :else os)
         "-"
         (case arch
           ("aarch64" "arm64")
           "arm64"

           ("amd64" "x86_64")
           "x64"

           arch))))

(defn- role-name [role] (if (keyword? role) (name role) role))

(defn- expand-argument
  [argument placeholders]
  (str/replace argument
               placeholder-pattern
               (fn [[match placeholder]]
                 (when-not (str/ends-with? match "}")
                   (refuse! (str "Close the command placeholder in " descriptor-name ".")))
                 (when-not (contains? #{"runtime_dir" "control_socket" "scratch_dir" "package_dir"}
                                      placeholder)
                   (refuse! (str "Remove the unknown command placeholder ${"
                                 placeholder
                                 "} from "
                                 descriptor-name
                                 ".")))
                 (if-let [value (get placeholders (keyword placeholder))]
                   (str value)
                   (refuse!
                     (str "Supply a value for the command placeholder ${" placeholder "}."))))))

(defn- executable!
  ^Path [^Path root argument]
  (let [^Path exe (try (.normalize (.resolve root ^String argument))
                       (catch InvalidPathException _ nil))]
    (when-not (and exe
                   (.startsWith exe root)
                   (not= root exe)
                   (not-any? #(Files/isSymbolicLink ^Path %)
                             (reductions (fn [^Path dir ^Path part]
                                           (.resolve dir part))
                                         root
                                         (.relativize root exe)))
                   (Files/isRegularFile exe no-follow))
      (refuse! (str "Set each command executable in "
                    descriptor-name
                    " to a regular file inside the runtime package, without links.")))
    exe))

(defn- operation-name
  [command]
  (let [name (role-name command)]
    (if (= "package" name) "tool" name)))

(defn operation-unavailable?
  "Return true if the descriptor disables this command on the current platform."
  [descriptor command]
  (boolean (some #{(operation-name command)}
                 (get-in descriptor ["platforms" (platform-token) "unavailable"]))))

(defn require-operation!
  "Refuse a command that the descriptor disables on the current platform."
  [descriptor command]
  (when (operation-unavailable? descriptor command)
    (let [id
          (get descriptor "id")

          operation
          (operation-name command)

          platform
          (platform-token)]

      (refuse! (str "Runtime " id " does not support " operation " on " platform ".")
               {:status 409
                :type :runtime-unsupported-platform
                :runtime-id id
                :operation operation
                :platform platform}))))

(defn selection-error?
  "Return true for a typed package selection error."
  [type]
  (contains? #{:runtime-package-unavailable :runtime-unsupported-platform :runtime-state-migration} type))

(defn expand-command
  "Return the argv for `role`. Use keyword keys for placeholder values. The package root always supplies :runtime_dir."
  [{:keys [runtime-dir] :as descriptor} role placeholders]
  (require-operation! descriptor role)
  (let [args (get-in descriptor ["commands" (role-name role)])]
    (when-not (seq args)
      (refuse! (str "Add the " (role-name role) " command to " descriptor-name ".")))
    (let [argv (mapv #(expand-argument % (assoc placeholders :runtime_dir runtime-dir)) args)]
      (assoc argv 0 (str (executable! runtime-dir (first argv)))))))

(defn- descriptor-bytes!
  [^Path root]
  (let [file (.resolve root descriptor-name)]
    (when-not (Files/isRegularFile file no-follow)
      (refuse! (str "Add " descriptor-name " as a regular file at " root ", not a link.")))
    (try (with-open [input (Files/newInputStream file open-no-follow)]
           (let [bytes (.readNBytes input (inc descriptor-limit))]
             (when (> (alength bytes) descriptor-limit)
               (refuse! (str "Reduce " descriptor-name " to 512 KiB or less.")))
             bytes))
         (catch IOException _ (refuse! (str "Make " file " readable."))))))

(defn read-descriptor!
  "Read and verify a package directory. Return a descriptor with the active commands and a host-owned :runtime-dir Path."
  [dir]
  (let [root
        (directory! dir)

        value
        (read-object! (descriptor-bytes! root)
                      (str "Write one UTF-8 JSON object in " descriptor-name "."))]

    (when-let [problems (document/explain "runtime-package" value)]
      (refuse! (str "Correct " descriptor-name ": " (document/explain-text problems value))))
    (let [commands (into {} (remove (fn [[command _]] (operation-unavailable? value command)))
                         (merge (get value "commands")
                                (get-in value ["platforms" (platform-token) "commands"])))]
      (doseq [[_ [exe & args]] commands]
        (executable! root (expand-argument exe {:runtime_dir root}))
        ;; Check placeholder names now. The host supplies these values at launch.
        (doseq [arg args]
          (expand-argument arg
                           {:runtime_dir root :control_socket "" :scratch_dir "" :package_dir ""})))
      (assoc value
        "commands" commands
        :runtime-dir root))))

(def ^:private package-entry-limit 65536)

(def ^:private package-byte-limit (* 8 1024 1024 1024))

(defn migration-sources
  "Return the old archive digests accepted by an available session package."
  [descriptor]
  (when (and (some #{"session"} (get descriptor "roles"))
             (not (operation-unavailable? descriptor :session)))
    (get-in descriptor ["session" "state" "migrates_from"])))

(defn- package-entries!
  [^Path root]
  (let [paths
        (java.util.ArrayList.)

        add!
        (fn [^Path entry ^BasicFileAttributes attrs]
          (when-not (and (not (.isOther attrs))
                         (or (.isRegularFile attrs) (.isDirectory attrs))
                         (= entry (.toRealPath entry follow-links)))
            (refuse! "Use only regular files and directories in a runtime package, without links."))
          (when (>= (.size paths) package-entry-limit)
            (refuse! "Remove extra entries from the runtime package."))
          (.add paths entry)
          FileVisitResult/CONTINUE)]

    (Files/walkFileTree root
                        (proxy [SimpleFileVisitor] []
                          (preVisitDirectory [dir attrs] (add! dir attrs))
                          (visitFile [file attrs] (add! file attrs))))
    (vec paths)))

(defn- relative-name [^Path root ^Path entry] (str/join "/" (map str (.relativize root entry))))

(defn- mode
  [^Path entry]
  (let [views (.supportedFileAttributeViews (.getFileSystem entry))]
    (cond (contains? views "unix") (str (Files/getAttribute entry "unix:mode" no-follow))
          (contains? views "dos") (str (Files/getAttribute entry "dos:readonly" no-follow))
          :else (str (Files/isReadable entry)
                     ":" (Files/isWritable entry)
                     ":" (Files/isExecutable entry)))))

(defn- hash-file!
  [^DataOutputStream out ^Path entry ^bytes chunk size]
  (with-open [input (Files/newInputStream entry open-no-follow)]
    (loop [left (long size)]
      (let [n (.read input chunk)]
        (cond (and (neg? n) (zero? left)) nil
              (or (neg? n) (> n left)) (refuse! "Do not change a runtime package during review.")
              :else (do (.write out chunk 0 n) (recur (- left n))))))))

(defn- digest!
  [^Path root]
  (let [^MessageDigest digest
        (util/sha256-digest)

        chunk
        (byte-array 65536)]

    (try (when-not (= root (directory! root))
           (refuse! "Do not replace a runtime package directory with a link."))
         (with-open [out (DataOutputStream. (DigestOutputStream. (OutputStream/nullOutputStream)
                                                                 digest))]
           (reduce
             (fn [total ^Path entry]
               (let [^BasicFileAttributes attrs
                     (Files/readAttributes entry BasicFileAttributes no-follow)
                     file? (.isRegularFile attrs)
                     size (if file? (.size attrs) 0)]

                 (when-not (and (not (.isOther attrs))
                                (or file? (.isDirectory attrs))
                                (= entry (.toRealPath entry follow-links)))
                   (refuse!
                     "Use only regular files and directories in a runtime package, without links."))
                 (when (> size (- package-byte-limit total))
                   (refuse! "Reduce the runtime package to 8 GiB or less."))
                 (.writeUTF out (relative-name root entry))
                 (.writeUTF out (mode entry))
                 (.writeBoolean out file?)
                 (.writeLong out size)
                 (when file? (hash-file! out entry chunk size))
                 (+ total size)))
             0
             (sort-by #(relative-name root %) (package-entries! root))))
         (util/bytes->hex (.digest digest))
         (catch IOException _ (refuse! "Make all runtime package entries readable.")))))

(def ^:dynamic ^:private *registry* (atom {}))

(defn with-isolated-registry
  "Call f with an empty registry. Do not change the process registry."
  [f]
  (binding [*registry* (atom {})] (f)))

(defn- add-descriptor
  [registry {:strs [id version] :as verified}]
  (if-let [existing (get-in registry [id version])]
    (if (= existing verified)
      registry
      (refuse! (str "Runtime "
                    id
                    " version "
                    version
                    " is already registered with different bytes or location.")))
    (assoc-in registry [id version] verified)))

(defn- path-name [^Path path] (str (.getFileName path)))

(defn- directories
  [^Path root limit]
  (try (with-open [entries (Files/newDirectoryStream root)]
         (let [dirs (into []
                          (comp (filter #(Files/isDirectory ^Path % no-follow)) (take (inc limit)))
                          entries)]
           (when (> (count dirs) limit)
             (refuse! (str "Remove extra entries from the runtime package directory " root ".")))
           dirs))
       (catch IOException _ (refuse! (str "Make " root " readable.")))))

(defn- newer? [a b] (try (gateway/newer-release? a b) (catch NumberFormatException _ false)))

(defn- latest
  [versions]
  (reduce (fn [latest next]
            (if (and latest (newer? (get latest "version") (get next "version"))) latest next))
          nil
          (map val (sort-by key versions))))

(defn descriptor
  "Return the newest registered release for `id`, or the exact release with `version` and `digest`."
  ([id] (latest (get @*registry* id)))
  ([id version digest]
   (let [value (get-in @*registry* [id version])]
     (when (= digest (:digest value)) value))))

(defn descriptors
  "Return the newest registered release per ID, in ID order."
  []
  (mapv (comp latest val) (sort-by key @*registry*)))

(defn- marker
  ^Path [^Path store ^Path version-dir suffix]
  (let [key
        (relative-name store version-dir)

        digest
        (util/sha256-hex (.getBytes ^String key StandardCharsets/UTF_8))]

    (.resolve store (str ".release-" digest suffix))))

(defn- record-review!
  [^Path store ^Path review digest]
  (let [stage (Files/createTempFile store ".review-" ".tmp" (make-array FileAttribute 0))]
    (try (paths/spit-private! (.toFile stage) digest)
         (Files/move stage review (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE]))
         (finally (Files/deleteIfExists stage)))))

(defn- match-review?
  [^Path review digest]
  (and (Files/isRegularFile review no-follow)
       (with-open [in (Files/newInputStream review open-no-follow)]
         (= digest (String. (.readNBytes in 65) StandardCharsets/UTF_8)))))

(defn- package-stamp
  "Check the identity and change time of each entry on a local Unix filesystem.
   Unsupported filesystems must use the full content check."
  [^Path root]
  (try
    (when (and (= root (directory! root))
               (contains? #{"apfs" "ext4" "xfs" "btrfs"} (.type (Files/getFileStore root))))
      (let [stamp (java.util.HashMap.)
            device (Files/getAttribute root "unix:dev" no-follow)
            ;; A write in the same filesystem clock tick can leave ctime unchanged.
            ;; Do not reuse a digest until each entry predates this scan by one second.
            cutoff (- (System/currentTimeMillis) 1000)
            reusable? (volatile! true)
            add! (fn [^Path entry ^BasicFileAttributes attrs]
                   (when (or (not (or (.isDirectory attrs) (.isRegularFile attrs)))
                             (>= (.size stamp) (long package-entry-limit)))
                     (refuse! "Use only regular files and directories in a runtime package, without links."))
                   (let [attrs (Files/readAttributes entry
                                                     "unix:dev,ino,mode,size,ctime"
                                                     ^"[Ljava.nio.file.LinkOption;" no-follow)]
                     (if (and (= device (get attrs "dev"))
                              (<= (.toMillis ^FileTime (get attrs "ctime")) cutoff))
                       (do (.put stamp entry attrs) FileVisitResult/CONTINUE)
                       (do (vreset! reusable? false) FileVisitResult/TERMINATE))))]
        (Files/walkFileTree root
                            (proxy [SimpleFileVisitor] []
                              (preVisitDirectory [dir attrs] (add! dir attrs))
                              (visitFile [file attrs] (add! file attrs))))
        (when @reusable? stamp)))
    (catch IOException _ nil)
    (catch UnsupportedOperationException _ nil)))

(defn- verify-descriptor!
  [dir]
  (let [runtime-dir (directory! dir)
        before (package-stamp runtime-dir)
        value (read-descriptor! runtime-dir)
        digest (digest! runtime-dir)]
    (with-meta (assoc value :digest digest)
      {::verified-stamp (atom (when (and before (= before (package-stamp runtime-dir)))
                               before))})))

(defn- store-descriptor!
  [root ^Path id-dir ^Path version-dir]
  (let [review
        (marker root version-dir ".sha256")

        reviewed?
        (Files/exists review no-follow)

        value
        (try (when-not (= version-dir (directory! version-dir))
               (refuse! "Keep each runtime package inside its store, without links."))
             (verify-descriptor! version-dir)
             (catch clojure.lang.ExceptionInfo e (when-not reviewed? (throw e))))]

    (if (and reviewed? (not (and value (match-review? review (:digest value)))))
      (do
        (tel/log!
          {:level :warn
           :id ::package-changed
           :data {:runtime-id (path-name id-dir) :version (path-name version-dir)}}
          "A reviewed runtime package has changed. Install the original bytes to use this version.")
        nil)
      (let [{:strs [id version] :keys [digest]} value]
        (when-not (and (= id (path-name id-dir)) (= version (path-name version-dir)))
          (refuse! (str "Match the id and version in "
                        descriptor-name
                        " to the directory names at "
                        version-dir
                        ".")))
        (when-not reviewed? (record-review! root review digest))
        (assoc value :store-root root)))))

(defn- register-descriptor! [value] (swap! *registry* add-descriptor value) value)

(defn register!
  "Verify and register one explicit package directory. Do not replace an existing release."
  [dir]
  (let [root
        (directory! dir)

        store
        (some-> root
                .getParent
                .getParent)

        installed
        (io/file (paths/vis-home) "runtimes")]

    (if (and (.isDirectory installed) (= store (directory! installed)))
      (paths/with-claim-lock (.toFile ^Path store)
                             #(register-descriptor!
                                (or (store-descriptor! store (.getParent root) root)
                                    (refuse! "The reviewed runtime package has changed."))))
      (register-descriptor! (verify-descriptor! root)))))

(defn- refresh-store
  [registry root releases]
  (let [kept (reduce-kv (fn [result id versions]
                          (let [remaining (into {}
                                                (remove (fn [[_ value]]
                                                          (= root (:store-root value))))
                                                versions)]
                            (if (seq remaining) (assoc result id remaining) result)))
                        {}
                        registry)]
    (reduce add-descriptor kept releases)))

(defn discover!
  "Register all verified releases under `root/<id>/<version>`. Return the newest release per ID."
  [root]
  (let [root (directory! root)]
    (paths/with-claim-lock
      (.toFile root)
      (fn []
        (let [verified (into []
                             (comp (mapcat #(directories % 256))
                                   (filter #(Files/exists (.resolve ^Path % descriptor-name)
                                                          no-follow))
                                   (keep #(store-descriptor! root (.getParent ^Path %) %)))
                             (directories root 64))]
          (swap! *registry* refresh-store root verified)
          (mapv (comp latest val) (sort-by key (reduce add-descriptor {} verified))))))))

(defn discover-installed!
  "Register verified runtime packages from the local store."
  []
  (let [root (io/file (paths/vis-home) "runtimes")]
    (when (.exists root) (discover! root))))

(defn unavailable!
  "Refuse a missing or changed package without selecting another runtime."
  [id digest]
  (throw (ex-info (str "Install runtime " id " with digest " digest " to use this session.")
                  {:status 409 :type :runtime-package-unavailable :runtime-id id :digest digest})))

(defn verify!
  "Verify that a registered package still has the reviewed bytes."
  [{:strs [id] :keys [digest runtime-dir] :as value}]
  (let [cache (::verified-stamp (meta value))]
    (try
      (let [before (when cache (package-stamp runtime-dir))]
        (when-not (and digest
                       (or (and before (= before @cache))
                           (= digest (digest! runtime-dir))))
          (unavailable! id digest))
        (when (and before (not= before @cache) (= before (package-stamp runtime-dir)))
          (reset! cache before)))
      (catch clojure.lang.ExceptionInfo _ (unavailable! id digest))))
  value)

(defn cli-grants-approved?
  "True when the user approved CLI grants for this digest. Verify the package before use."
  [{:keys [^Path store-root ^Path runtime-dir digest] :as descriptor}]
  (boolean (and store-root
                digest
                (seq (get-in descriptor ["cli" "grants"]))
                (match-review? (marker store-root runtime-dir ".cli-grants") digest))))

(defn- check-cli-platform!
  [{:strs [cwd shared_dirs network]}]
  (when (and (str/starts-with? (System/getProperty "os.name") "Windows")
             (or (#{"read" "read_write"} cwd) (seq shared_dirs) (#{"proxy" "direct"} network)))
    (refuse! "Windows does not support host directories or network grants for runtime commands.")))

(defn approve-cli-grants!
  "Approve the displayed CLI grant request after checking its digest."
  [{:keys [^Path store-root ^Path runtime-dir digest] :as descriptor} displayed-digest]
  (when-not (and store-root (seq (get-in descriptor ["cli" "grants"])))
    (refuse! "Install a runtime that requests command-line grants first."))
  (when-not (= digest displayed-digest)
    (refuse! "Review the command-line grants for the installed package again."))
  (paths/with-claim-lock (.toFile store-root)
                         (fn []
                           (verify! descriptor)
                           (check-cli-platform! (get-in descriptor ["cli" "grants"]))
                           (let [approval (marker store-root runtime-dir ".cli-grants")]
                             (when-not (match-review? approval digest)
                               (record-review! store-root approval digest)))))
  true)

(defn pin!
  "Retain a reviewed release before publishing a stored session. Keep the marker for offline stores."
  [{:keys [^Path store-root ^Path runtime-dir] :as value}]
  (if store-root
    (paths/with-claim-lock (.toFile store-root)
                           (fn []
                             (verify! value)
                             (let [pin (marker store-root runtime-dir ".pin")]
                               (when-not (Files/exists pin no-follow)
                                 (record-review! store-root pin (:digest value))))))
    (verify! value)))

(defn prune!
  "Remove unpinned older releases from `root`. Keep the review records. Return the number removed."
  [root]
  (let [root (directory! root)]
    (paths/with-claim-lock
      (.toFile root)
      (fn []
        (reduce (fn [removed {:strs [id version] :keys [store-root ^Path runtime-dir digest]}]
                  (if (and (= root store-root)
                           (Files/isDirectory runtime-dir no-follow)
                           (not (Files/exists (marker store-root runtime-dir ".pin") no-follow))
                           (match-review? (marker store-root runtime-dir ".sha256") digest))
                    (let [entries (package-entries! runtime-dir)
                          trash (Files/createTempDirectory (.getParent runtime-dir)
                                                           ".prune-"
                                                           (make-array FileAttribute 0))
                          moved (.resolve trash "release")]

                      (try (Files/move runtime-dir
                                       moved
                                       (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE]))
                           (swap! *registry* (fn [registry]
                                               (let [remaining (dissoc (get registry id) version)]
                                                 (if (seq remaining)
                                                   (assoc registry id remaining)
                                                   (dissoc registry id)))))
                           (doseq [^Path entry (rseq entries)]
                             (Files/delete (.resolve moved (.relativize runtime-dir entry))))
                           (inc removed)
                           (finally (Files/deleteIfExists trash))))
                    removed))
                0
                (mapcat (fn [versions]
                          (remove #{(latest versions)} (vals versions)))
                        (vals @*registry*)))))))

(defn- positive-limit
  [value bound option]
  (when-not (and (integer? value) (<= 1 value bound))
    (refuse! (str "Set " option " to a positive integer no greater than " bound ".")))
  (int value))

(defn- read-output!
  [^InputStream stream limit]
  (let [bytes (.readNBytes stream (inc (int limit)))]
    (when (> (alength bytes) limit) (refuse! "Reduce the package tool reply to the output limit."))
    bytes))

(defn- read-diagnostics!
  [^InputStream stream id operation sensitive]
  (let [prefix (.readNBytes stream 8192)]
    (when (pos? (alength prefix))
      (tel/log! {:level :debug
                 :id ::tool-stderr
                 :data {:runtime-id id
                        :operation operation
                        :stderr (util/redact-secret-text (String. prefix StandardCharsets/UTF_8)
                                                         sensitive)}}))
    (.transferTo stream (OutputStream/nullOutputStream))))

(defn- pipe!
  ^CompletableFuture [^CompletableFuture done f]
  (let [result (CompletableFuture.)]
    ;; Native pipe reads can block. Use a separate thread for each stream.
    (-> (Thread/ofPlatform)
        (.daemon)
        (.start (fn []
                  (try (.complete result (f))
                       (catch Throwable t
                         (.completeExceptionally done t)
                         (.completeExceptionally result t))))))
    result))

(defn- close-pipe! [^Closeable stream] (try (.close stream) (catch IOException _ nil)))

(defn- run-tool!
  [argv {:keys [policy] :as prepared} environment ^bytes request timeout limit id operation]
  (let [started
        (System/nanoTime)

        ^Process process
        (package-process/spawn! prepared argv {:extra-environment environment})

        done
        (CompletableFuture.)

        stdin
        (.getOutputStream process)

        stdout
        (.getInputStream process)

        stderr
        (.getErrorStream process)]

    (try
      (let [out
            (pipe! done #(read-output! stdout limit))

            err
            (pipe! done
                   #(read-diagnostics! stderr
                                       id
                                       operation
                                       (keep policy [:proxy-token :java-trust-store-password])))

            in
            (pipe! done #(with-open [stream stdin] (.write stream request)))

            all
            (CompletableFuture/allOf (into-array CompletableFuture [out err in (.onExit process)]))]

        (.whenComplete all
                       (reify
                         java.util.function.BiConsumer
                           (accept [_ _ error]
                             (if error (.completeExceptionally done error) (.complete done nil)))))
        (.get done
              (max 0 (- (* 1000000 (long timeout)) (- (System/nanoTime) started)))
              TimeUnit/NANOSECONDS)
        {:stdout (.join out) :exit (.exitValue process)})
      (catch TimeoutException _
        (refuse! "The package tool timed out. Check the command or increase the deadline."))
      (catch ExecutionException e
        (let [cause (.getCause e)]
          (if (:vis/user-error (ex-data cause))
            (throw cause)
            (throw
              (ex-info
                "Could not exchange JSON with the package tool. Check its standard input and output."
                {:vis/user-error true}
                cause)))))
      (finally (when (.isAlive process) (.destroyForcibly process))
               (doseq [stream [stdin stdout stderr]]
                 (close-pipe! stream))
               (.waitFor process)))))

(defn- grant-path [value] (str (.normalize (.toAbsolutePath (path value)))))

(defn- host-env [name] (System/getenv ^String name))

(defn- resolved-path
  "Resolve links, including links in the parent of a path that does not exist yet."
  ^Path [^Path location]
  (try (.toRealPath location follow-links)
       (catch java.nio.file.NoSuchFileException e
         (if-let [parent (.getParent location)]
           (.normalize (.resolve (resolved-path parent) (.getFileName location)))
           (throw e)))))

(defn- requested-read-directory
  [value]
  (try (let [location (path value)]
         (when (.isAbsolute location)
           (let [root (.toRealPath location follow-links)
                 home (resolved-path (path (System/getProperty "user.home")))
                 vis-home (resolved-path (path (paths/vis-home)))]

             (when (and (some? (.getParent root))
                        (Files/isDirectory root no-follow)
                        (not (.startsWith home root))
                        (not (.startsWith vis-home root))
                        (not (.startsWith root vis-home)))
               (str root)))))
       (catch InvalidPathException _ nil)
       (catch IOException _ nil)
       (catch SecurityException _ nil)))

(defn- requested-environment
  [descriptor]
  (let [requests (reduce (fn [by-name {:strs [name read]}]
                           (update by-name name #(or % (true? read))))
                         {}
                         (get-in descriptor ["sandbox" "environment"]))]
    (reduce-kv (fn [grants name read?]
                 (let [value (when (jail/requestable-host-env-name? name) (host-env name))
                       directory (when (and read? (some? value)) (requested-read-directory value))]

                   (if (and (some? value) (or (not read?) directory))
                     (cond-> (assoc-in grants [:environment name] (or directory value))
                       directory
                       (update :read conj directory))
                     (do (tel/log! {:level :debug
                                    :id ::environment-request-refused
                                    :data {:runtime-id (get descriptor "id") :name name}})
                         (update grants :remove conj name)))))
               {:read [] :remove #{} :environment {}}
               requests)))

(defn- install-policy
  []
  ;; A project or a session must not change the host install policy.
  (let [network (binding [config-sources/*config-sources* #{"global"}]
                  (validation/network-config (or (config/load-config-raw) {})))]
    (some-> (egress/compile-policy network)
            (assoc :mitm? (boolean (seq (:rules network)))))))

(defn- with-network-policy
  [mode session-token run]
  (case mode
    :none
    (run {})

    :open
    (run {:net-enabled? true})

    (:proxy :policy)
    (let [policy-fn
          (if (= mode :proxy)
            (constantly (install-policy))
            (do (when-not (sandbox/registered? session-token)
                  (refuse! "The package tool needs a live session network policy."))
                #(sandbox/resolve-policy session-token)))

          port
          (sandbox/ensure-proxy!)

          ca
          (sandbox/ensure-ca!)

          token
          (str (UUID/randomUUID))

          trust
          (sandbox/ensure-java-trust!)

          policy
          (assoc trust
            :proxy-port port
            :proxy-token token
            :ca-file ca
            :java-trust? true
            :all-proxy-http? true
            :allow-read [ca (:java-trust-store trust)])]

      (sandbox/register-session! token policy-fn)
      (try (run policy) (finally (sandbox/unregister-session! token))))

    (refuse! "Select a valid package tool network mode.")))

(defn- with-prepared-tool
  [{:keys [runtime-dir] :as descriptor} args policy grants network session-token placeholders run]
  (with-network-policy network
                       session-token
                       (fn [network-policy]
                         (let [proxy-vars
                               (jail/proxy-env network-policy)

                               policy
                               (-> (merge policy (dissoc network-policy :allow-read))
                                   (update :allow-read into (:allow-read network-policy))
                                   (assoc :env-removals (remove proxy-vars (:remove grants))))

                               {:keys [root scratch-dir close!] :as prepared}
                               (package-process/prepare! runtime-dir {:policy policy})]

                           (try (run (into (expand-command (assoc descriptor :runtime-dir root)
                                                           :package
                                                           (merge {:package_dir root
                                                                   :scratch_dir scratch-dir}
                                                                  placeholders))
                                           args)
                                     prepared
                                     (apply dissoc (:environment grants) (keys proxy-vars)))
                                (finally (close!)))))))

(defn- cli-directory
  [cwd]
  (let [root
        (.toRealPath (path cwd) follow-links)

        private-root
        (resolved-path (path (paths/vis-home)))]

    (when (or (not (Files/isDirectory root no-follow))
              (nil? (.getParent root))
              (.startsWith root private-root)
              (.startsWith private-root root))
      (refuse! "Run the command from a directory outside the Vis home directory and its parents."))
    (str root)))

(defn- cli-shared-dirs!
  [{:keys [^Path store-root] :strs [id]} names]
  (when (seq names)
    (let [^Path base
          (.getParent store-root)

          directory
          (fn ^Path [^Path parent ^String name]
            (let [dir (.resolve parent name)]
              (try (Files/createDirectory dir
                                          (into-array [(PosixFilePermissions/asFileAttribute
                                                         (PosixFilePermissions/fromString
                                                           "rwx------"))]))
                   (catch java.nio.file.FileAlreadyExistsException _ nil))
              (when-not (= dir (directory! dir))
                (refuse!
                  "Keep shared CLI directories in the runtime's private store, without links."))
              dir))

          shared
          (-> base
              (directory "runtime-cli-data")
              (directory id))]

      (into {}
            (map (fn [name]
                   [(str "VIS_CLI_SHARED_"
                         (str/replace (.toUpperCase ^String name Locale/ROOT) "-" "_"))
                    (str (directory shared name))]))
            names))))

(defn- cli-host-environment
  [names]
  (into {}
        (keep (fn [name]
                (let [upper (.toUpperCase ^String name Locale/ROOT)]
                  (when (and (jail/requestable-host-env-name? upper)
                             (not (str/starts-with? upper "VIS_"))
                             (not (contains? #{"PATH" "HOME" "TMPDIR" "TEMP" "TMP"} upper)))
                    (when-let [value (host-env name)]
                      [name value])))))
        names))

(defn- cli-transfer!
  [^Process process ^InputStream stdin ^OutputStream stdout ^OutputStream stderr approved?]
  (let [done
        (CompletableFuture.)

        in
        (.getOutputStream process)

        out
        (.getInputStream process)

        err
        (.getErrorStream process)]

    (try (if stdin
           (pipe! done
                  #(try (with-open [stream in]
                          (.transferTo stdin stream))
                        (catch IOException _ nil)))
           (.close in))
         (let [copies (CompletableFuture/allOf (into-array CompletableFuture
                                                           [(pipe! done #(.transferTo out stdout))
                                                            (pipe! done #(.transferTo err stderr))
                                                            (.onExit process)]))
               ready (CompletableFuture/anyOf (into-array CompletableFuture [done copies]))]
           (if approved? (.get ready) (.get ready 120000 TimeUnit/MILLISECONDS))
           (.flush stdout)
           (.flush stderr)
           (.exitValue process))
         (catch TimeoutException _ (refuse! "The runtime command timed out."))
         (finally (when (.isAlive process) (.destroyForcibly process))
                  (doseq [stream [in out err]]
                    (close-pipe! stream))
                  (.waitFor process)))))

(defn cli!
  "Run a CLI operation in the package jail. Preserve raw args, output streams and status.
   A PTY combines output streams. :cwd, :stdin and :terminal (rows and columns) come from the CLI."
  ([descriptor args stdout stderr] (cli! descriptor args stdout stderr {}))
  ([descriptor args stdout stderr {:keys [cwd stdin terminal]}]
   (let [verified
         (verify! descriptor)

         {:strs [operation grants]}
         (or (get verified "cli") (refuse! "This runtime has no command-line tool."))

         approved
         (when (cli-grants-approved? verified) grants)

         _
         (check-cli-platform! approved)

         {stdin? "stdin" access "cwd" names "env" network "network" shared-dirs "shared_dirs"}
         approved

         directory
         (when (and cwd (#{"read" "read_write"} access)) (cli-directory cwd))

         shared
         (cli-shared-dirs! verified shared-dirs)

         policy
         (cond-> {:allow-read-write (vec (vals shared))}
           (and directory (= "read" access))
           (assoc :allow-read
             [directory] :deny-write
             [directory])

           (and directory (= "read_write" access))
           (update :allow-read-write conj directory))]

     (with-prepared-tool verified
                         (into [operation] args)
                         policy
                         {:environment (merge (cli-host-environment names) shared)}
                         (case network
                           "direct"
                           :open

                           "proxy"
                           :proxy

                           :none)
                         nil
                         nil
                         (fn [argv {:keys [scratch-dir policy] :as prepared} environment]
                           (let [tty
                                 (when (and stdin? stdin) terminal)

                                 process
                                 (package-process/spawn!
                                   prepared
                                   argv
                                   (merge tty
                                          {:pty? (boolean tty)
                                           :directory directory
                                           :work? true
                                           :environment (merge environment
                                                               (jail/proxy-env policy)
                                                               {"HOME" (str scratch-dir)})}))]

                             (cli-transfer! process (when stdin? stdin) stdout stderr (some? approved))))))))

(defn tool!
  "Run `operation` with a JSON request map. Options: :read, :write, :placeholders,
   :trusted? (allow approved environment and network requests), :timeout-ms (120000), and
   :max-output-bytes (1048576). For trusted calls, :network is :none (default), :proxy
   (host install policy), :policy (requires a live :session-token), or :open (host tests only).
   Return the reply with string keys."
  [id operation request
   {:keys [read write network session-token placeholders trusted? timeout-ms max-output-bytes]}]
  (let [verified
        (let [descriptor (or (descriptor id) (refuse! (str "Register runtime " id " first.")))]
          (require-operation! descriptor :package)
          (verify! descriptor))

        operation
        (role-name operation)

        timeout
        (positive-limit (or timeout-ms 120000) Integer/MAX_VALUE ":timeout-ms")

        limit
        (positive-limit (or max-output-bytes (* 1024 1024))
                        (dec Integer/MAX_VALUE)
                        ":max-output-bytes")]

    (when-not (and (string? operation) (re-matches #"[a-z][a-z0-9_-]*" operation))
      (refuse! "Use a package tool operation name, not a flag or command."))
    (when-not (map? request) (refuse! "Send one JSON object to the package tool."))
    (let [grants
          (when (true? trusted?) (requested-environment verified))

          read-only
          (into (vec (:read grants)) (map grant-path) read)

          policy
          {:allow-read read-only :deny-write read-only :allow-read-write (mapv grant-path write)}

          bytes
          (.getBytes (str (wire/json-str request) "\n") StandardCharsets/UTF_8)

          {:keys [stdout exit]}
          (with-prepared-tool verified [operation] policy grants
                              (if (true? trusted?) (or network :none) :none)
                              session-token placeholders
                              #(run-tool! %1 %2 %3 bytes timeout limit id operation))

          reply
          (read-object! stdout
                        "Make the package tool print one UTF-8 JSON object on standard output.")]

      (case (get reply "ok")
        true
        (if (zero? exit)
          reply
          (refuse! "Make the package tool exit with status zero on success." {:exit exit}))

        false
        (let [error
              (get reply "error")

              message
              (get error "message")]

          (refuse! (if (and (string? message) (not (str/blank? message)))
                     message
                     "The package tool refused the operation. Check its error reply.")
                   {:error error}))

        (refuse! "Set ok to true or false in the package tool reply.")))))
