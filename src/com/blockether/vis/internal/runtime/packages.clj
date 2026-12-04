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
           (java.io Closeable IOException InputStream OutputStream)
           (java.nio ByteBuffer)
           (java.nio.charset StandardCharsets)
           (java.nio.file Files InvalidPathException LinkOption OpenOption Path)
           (java.util UUID)
           (java.util.concurrent CompletableFuture ExecutionException TimeUnit TimeoutException)))

(set! *warn-on-reflection* true)

(def ^:private no-follow (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))

(def ^:private follow-links (make-array LinkOption 0))

(def ^:private open-no-follow (into-array OpenOption [LinkOption/NOFOLLOW_LINKS]))

(def ^:private ^String descriptor-name "vis-runtime.json")

(def ^:private descriptor-limit (* 64 1024))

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

(defn expand-command
  "Return the argv for `role`. Use keyword keys for placeholder values. The package root always supplies :runtime_dir."
  [{:keys [runtime-dir] :as descriptor} role placeholders]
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
               (refuse! (str "Reduce " descriptor-name " to 64 KiB or less.")))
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
    (let [commands (merge (get value "commands")
                          (get-in value ["platforms" (platform-token) "commands"]))]
      (doseq [[_ [exe & args]] commands]
        (executable! root (expand-argument exe {:runtime_dir root}))
        ;; Check placeholder names now. The host supplies these values at launch.
        (doseq [arg args]
          (expand-argument arg
                           {:runtime_dir root :control_socket "" :scratch_dir "" :package_dir ""})))
      (assoc value
        "commands" commands
        :runtime-dir root))))

(def ^:dynamic ^:private *registry* (atom {}))

(defn- add-descriptor!
  [registry {:strs [id] :as verified}]
  (if-let [existing (get registry id)]
    (if (= existing verified)
      registry
      (refuse!
        (str "Runtime " id " is already registered. Restart Vis to select a different package.")))
    (assoc registry id verified)))

(defn register!
  "Verify and register one explicit package directory. Do not replace an existing binding."
  [dir]
  (let [verified (read-descriptor! dir)]
    (swap! *registry* add-descriptor! verified)
    verified))

(defn descriptor "Return the registered descriptor for `id`, or nil." [id] (get @*registry* id))

(defn descriptors
  "Return registered descriptors in order by ID."
  []
  (mapv val (sort-by key @*registry*)))

(defn- directories
  [^Path root limit]
  (try (with-open [entries (Files/newDirectoryStream root)]
         (let [paths (into [] (take 257) entries)
               dirs (filterv #(Files/isDirectory ^Path % no-follow) paths)]

           (when (or (> (count paths) 256) (> (count dirs) limit))
             (refuse! (str "Remove extra entries from the runtime package directory " root ".")))
           dirs))
       (catch IOException _ (refuse! (str "Make " root " readable.")))))

(defn- path-name [^Path path] (str (.getFileName path)))

(defn- newer? [a b] (try (gateway/newer-release? a b) (catch NumberFormatException _ false)))

(defn- latest-directory
  [id-dir]
  (->> (directories id-dir 256)
       (filter #(Files/exists (.resolve ^Path % descriptor-name) no-follow))
       (sort-by path-name)
       (reduce (fn [latest next]
                 (if (and latest (newer? (path-name latest) (path-name next))) latest next))
               nil)))

(defn discover!
  "Register the newest package per ID under `root/<id>/<version>`. Return the verified descriptors."
  [root]
  (let [verified (into []
                       (keep (fn [id-dir]
                               (when-let [version-dir (latest-directory id-dir)]
                                 (let [{:strs [id version] :as value} (read-descriptor!
                                                                        version-dir)]
                                   (when-not (and (= id (path-name id-dir))
                                                  (= version (path-name version-dir)))
                                     (refuse! (str "Match the id and version in "
                                                   descriptor-name
                                                   " to the directory names at "
                                                   version-dir
                                                   ".")))
                                   value))))
                       (sort-by path-name (directories (directory! root) 64)))]
    (swap! *registry* #(reduce add-descriptor! % verified))
    verified))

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

(defn tool!
  "Run `operation` with a JSON request map. Options: :read, :write, :placeholders,
   :trusted? (allow approved environment and network requests), :timeout-ms (120000), and
   :max-output-bytes (1048576). For trusted calls, :network is :none (default), :proxy
   (host install policy), :policy (requires a live :session-token), or :open (host tests only).
   Return the reply with string keys."
  [id operation request
   {:keys [read write network session-token placeholders trusted? timeout-ms max-output-bytes]}]
  (let [{:keys [runtime-dir] :as verified}
        (or (descriptor id) (refuse! (str "Register runtime " id " first.")))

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
          (with-network-policy
            (if (true? trusted?) (or network :none) :none)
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

                (try (let [argv (conj (expand-command (assoc verified :runtime-dir root)
                                                      :package
                                                      (merge {:package_dir root
                                                              :scratch_dir scratch-dir}
                                                             placeholders))
                                      operation)]
                       (run-tool! argv
                                  prepared
                                  (apply dissoc (:environment grants) (keys proxy-vars))
                                  bytes
                                  timeout
                                  limit
                                  id
                                  operation))
                     (finally (close!))))))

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
