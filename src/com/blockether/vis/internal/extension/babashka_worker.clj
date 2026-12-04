(ns com.blockether.vis.internal.extension.babashka-worker
  "Load a contract into a trusted worker owned by one extension scope."
  (:require [charred.api :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [com.blockether.skjema.core :as skjema]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.extension-declaration :as declaration]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.bus :as bus]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.config.runtime-settings :as settings]
            [com.blockether.vis.internal.config.toggles :as toggles]
            [com.blockether.vis.internal.context.loop :as loop]
            [com.blockether.vis.internal.extension.babashka-callbacks :as bb-callbacks]
            [com.blockether.vis.internal.extension.callbacks :as callbacks]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.extension.declaration :as registration]
            [com.blockether.vis.internal.extension.implementation :as implementation]
            [com.blockether.vis.internal.foundation.mpl-capture :as capture]
            [com.blockether.vis.internal.foundation.shell :as shell]
            [com.blockether.vis.internal.foundation.shim-attach :as attach]
            [com.blockether.vis.internal.gateway.client :as gateway-client]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.persistance.core :as db]
            [com.blockether.vis.internal.python.extensions :as python-extensions]
            [com.blockether.vis.internal.python.runtime :as python-runtime]
            [com.blockether.vis.internal.runtime.guest-ui :as guest-ui]
            [com.blockether.vis.internal.sandbox.policy :as security-policy]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.task :as task]
            [com.blockether.vis.internal.view.core :as view]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [com.blockether.vis.internal.workspace.read-gate :as read-gate]
            [taoensso.telemere :as tel])
  (:import [java.io BufferedInputStream BufferedReader File Writer]
           [java.lang ProcessBuilder$Redirect]
           [java.net URLEncoder]
           [java.nio.charset StandardCharsets]
           [java.nio.file FileVisitOption Files]
           [java.nio.file.attribute FileAttribute]
           [java.security MessageDigest]
           [java.util Base64 HexFormat UUID]
           [java.util.concurrent CancellationException RejectedExecutionException ThreadPoolExecutor
            TimeUnit]
           [java.util.concurrent.locks ReentrantLock]))

(set! *warn-on-reflection* true)

(defn installed-executable
  "Get the binary for the session's pinned Babashka adapter. Do not search PATH."
  [environment]
  (let [adapter (runtime/adapter environment)]
    (when-not (and adapter
                   (= "babashka" (:id (runtime/descriptor adapter)))
                   (:available (runtime/descriptor adapter)))
      (throw (ex-info "Babashka is not installed for this session." {:type ::not-installed})))
    ;; install! on the installed Babashka variant returns its verified directory.
    (io/file (runtime/install! adapter nil)
             (if (str/starts-with? (System/getProperty "os.name") "Windows") "bb.exe" "bb"))))

(defn- package-path
  ^File [^File root path]
  (let [file (.getCanonicalFile (io/file root path))]
    (when-not (.startsWith (.toPath file) (.toPath root))
      (throw (ex-info "A Babashka extension path leaves its package." {:path path})))
    file))

(defn- prepared-classpath
  [^File root]
  (let [file (package-path root "classpath.json")]
    (when (.exists file)
      (let [paths (json/read-json (slurp file :encoding "UTF-8"))]
        (when-not (and (vector? paths) (every? #(and (string? %) (.isAbsolute (io/file %))) paths))
          (throw (ex-info "Expected absolute paths in the Babashka extension classpath.json file."
                          {:type ::contract})))
        ;; Old installs can omit the default source path from their classpath export.
        ;; If the package config has been removed, the prepared list is sufficient.
        (let [config (package-path root "babashka/bb.edn")
              default-src (package-path root "babashka/src")]

          (if (and (.isDirectory default-src)
                   (not (some #{(.getPath default-src)} paths))
                   (.isFile config)
                   (nil? (:paths (edn/read-string (slurp config :encoding "UTF-8")))))
            (conj paths (.getPath default-src))
            paths))))))

(defn- raw-classpath
  [^File root]
  (let [config
        (edn/read-string (slurp (package-path root "babashka/bb.edn") :encoding "UTF-8"))

        paths
        (or (:paths config) ["src"])]

    (when-not (and (map? config) (sequential? paths) (every? string? paths))
      (throw (ex-info "Invalid Babashka extension paths in bb.edn." {:type ::registration})))
    (when (or (seq (:deps config)) (seq (:pods config)))
      (throw (ex-info "Prepare the Babashka extension dependencies before loading the package."
                      {:type ::registration})))
    (mapv #(str (io/file "babashka" %)) paths)))

(defn- package-classpath
  [^File root entries]
  (->> entries
       (map (fn [path]
              (let [f
                    (io/file path)

                    file
                    (package-path root
                                  (if (.isAbsolute f)
                                    (str (.relativize (.toPath root)
                                                      (.toPath (.getCanonicalFile f))))
                                    path))]

                (when (or (not (.exists file)) (str/includes? (.getPath file) File/pathSeparator))
                  (throw (ex-info "Invalid Babashka extension classpath entry." {:path path})))
                (.getPath file))))
       distinct
       (str/join File/pathSeparator)))

;; `sdk.bb` is the guest namespace `vis.extension`. The suffix keeps JVM AOT, which compiles
;; each `.clj` namespace under resources, away from this Babashka-only file.
(def ^:private assets
  {"sdk.clj" ["vis-guest/babashka-extension/sdk.bb"
              "com/blockether/vis/contract/extension_declaration.clj"]
   "worker.clj" ["vis-guest/babashka-extension/worker.clj"]})

(def ^:private ui-source
  (delay
    (str
      "(ns vis (:require [vis.extension :as extension] [cheshire.core]))
"
      "(defn call [surface op opts] (if (= surface \"guest_media\" ) (extension/ui-media! op opts) (throw (ex-info \"Unknown UI operation.\" {}))))
"
      (guest-ui/clojure-source))))

(defn- remove-assets!
  [dir]
  (doseq [name (conj (keys assets) "bb.edn" "ui.clj")]
    (.delete (io/file dir name)))
  (.delete (io/file dir)))

(defn- start-process!
  [{:keys [executable ^File root classpath path-env]}]
  (let [dir
        (.toFile (Files/createTempDirectory "vis-bb-extension-" (make-array FileAttribute 0)))

        file
        #(str (io/file dir %))]

    (try (doseq [[name resources] assets]
           (with-open [out (io/writer (io/file dir name) :encoding "UTF-8")]
             (doseq [resource resources]
               (with-open [src (io/reader (io/resource resource) :encoding "UTF-8")]
                 (io/copy src out))
               (.write out "\n"))))
         (spit (file "ui.clj") @ui-source :encoding "UTF-8")
         ;; Do not run package config, tasks, preloads, or dependency resolution at boot.
         (spit (file "bb.edn") "{}" :encoding "UTF-8")
         (let [argv
               [(str executable) "--config" (file "bb.edn") "--classpath" classpath "--init"
                (file "sdk.clj") (file "worker.clj")]

               builder
               (doto (ProcessBuilder. ^java.util.List argv)
                 (.directory root)
                 (.redirectError ProcessBuilder$Redirect/DISCARD))

               env
               (.environment builder)

               windows-root
               (get env "SystemRoot")]

           (.clear env)
           (when windows-root (.put env "SystemRoot" windows-root))
           (.put env "PATH" (or path-env (System/getenv "PATH") ""))
           (let [process (.start builder)]
             {:process process
              :active (atom nil)
              :subscriptions (atom {})
              :inputs (atom {})
              :dir dir
              :in (io/reader (.getInputStream process) :encoding "UTF-8")
              :out (io/writer (.getOutputStream process) :encoding "UTF-8")}))
         (catch Throwable t (remove-assets! dir) (throw t)))))

(defn- stop-process!
  [{:keys [process active dir in out subscriptions inputs]}]
  (when process
    (locking active
      (when-let [job (first (reset-vals! active ::closed))]
        (when-not (= job ::closed) (future-cancel job))))
    (shell/kill-tree! process)
    (doseq [stream [in out]]
      (try (.close ^java.io.Closeable stream) (catch java.io.IOException _ nil)))
    (locking subscriptions
      (doseq [[id {:keys [owner]}] (first (reset-vals! subscriptions {}))]
        (bus/unsubscribe! owner id)))
    (locking inputs
      (doseq [receipt (vals (first (reset-vals! inputs {})))]
        (view/stop-input! receipt)))
    (remove-assets! dir)))

;; A base64 message can carry the full 32 MiB inline attachment limit.
(def ^:private ^:const line-limit (* 48 1024 1024))

(defn- read-line!
  [^BufferedReader input]
  (let [buffer (StringBuilder.)]
    (loop []

      (let [ch (.read input)]
        (cond (= -1 ch) (throw (ex-info "The Babashka extension worker exited."
                                        {:type ::worker-exit}))
              (= 10 ch) (json/read-json (.toString buffer))
              (>= (.length buffer) (long line-limit))
              (throw (ex-info "The Babashka extension reply is too large." {:type ::protocol}))
              :else (do (.append buffer (char ch)) (recur)))))))

(defn- write-line!
  [^Writer out value]
  (let [text (wire/json-str value)]
    (when (> (count text) line-limit)
      (throw (ex-info "The Babashka extension request is too large." {:type ::protocol})))
    (.write out ^String text)
    (.write out (int 10))
    (.flush out)))

(def ^:private host-document "extension-host")

(def ^:private service-table
  (delay (get (document/schema-document host-document) "x-vis-services")))

(defn- check-service-data!
  [op spec phase data]
  (let [definition (subs (get-in spec [phase "$ref"]) (count "#/$defs/"))]
    (when-not (document/valid? host-document definition data)
      (throw (ex-info (str "Invalid " phase " for Vis extension service " op ".") {})))))

(defn- service-reply
  [service op payload]
  (try (let [spec (get @service-table op)]
         (when-not (true? (get-in spec ["runtime" "babashka"]))
           (throw (ex-info "Unknown Vis extension service." {})))
         (check-service-data! op spec "payload" payload)
         (let [result (service op payload)]
           (check-service-data! op spec "result" result)
           {:value result}))
       (catch InterruptedException t (throw t))
       (catch Exception t
         (when (#{::worker-exit ::protocol} (:type (ex-data t))) (throw t))
         (cond-> {:error (or (ex-message t) "The Vis extension service failed.")}
           (= :vis/unsupported (:type (ex-data t)))
           (assoc :error-type "unsupported")))))

(defn- exchange-lines!
  [{:keys [in out]} request service]
  (when-not (document/valid? host-document
                             (case (:op request)
                               "load"
                               "load_request"

                               "callback"
                               "callback_request"

                               "call_request")
                             request)
    (throw (ex-info "Invalid Babashka extension request." {:type ::protocol})))
  (write-line! out request)
  (loop []

    (let [reply (read-line! in)]
      (cond (and service (document/valid? host-document "service_request" reply))
            (do (write-line! out
                             (service-reply service (get reply "service") (get reply "payload")))
                (recur))
            (document/valid? host-document (if (= "load" (:op request)) "load_reply" "reply") reply)
            {:value (get reply "value")}
            (document/valid? host-document "error" reply) {:error (get reply "error")
                                                           :error-type (get reply "error_type")}
            :else (throw (ex-info "Invalid Babashka extension reply." {:type ::protocol}))))))

(def ^:private ^:dynamic *exchange-thread*
  "The only host thread that can send a nested request on paused worker connections."
  nil)

(defn- exchange!
  [{:keys [active] :as process} request service timeout-ms]
  (let [job (locking active
              (when (= ::closed @active)
                (throw (ex-info "The Babashka extension is closed." {:type ::closed})))
              (reset! active
                      (future
                        (binding [*exchange-thread* (Thread/currentThread)]
                          (try (exchange-lines! process request service)
                               (catch Exception t t))))))]
    (try (let [reply (if timeout-ms (deref job timeout-ms ::timeout) @job)]
           (cond (= ::timeout reply) (throw (ex-info "The Babashka extension worker timed out."
                                                     {:type ::timeout}))
                 (instance? Exception reply) (throw reply)
                 :else reply))
         (catch CancellationException _
           (throw (ex-info "The Babashka extension is closed." {:type ::closed})))
         (finally (future-cancel job) (compare-and-set! active job nil)))))

(defn- kebab [id] (str/replace id "_" "-"))

(defn- schema-documents
  [schema]
  (letfn [(refs [doc]
            (into #{}
                  (keep (fn [node]
                          (when (and (map-entry? node) (#{"$ref" "$dynamicRef"} (key node)))
                            (let [ref (str (val node))]
                              (document/ref-document
                                (if (str/includes? ref "#") ref (str ref "#")))))))
                  (tree-seq coll? seq doc)))]
    (loop [pending
           (seq (refs schema))

           registry
           {}]

      (if-let [name (first pending)]
        (if (contains? registry name)
          (recur (next pending) registry)
          (let [doc (document/schema-document name)]
            (recur (into (vec (rest pending)) (refs doc)) (assoc registry name doc))))
        (into {} (map (juxt #(get % "$id") identity)) (vals registry))))))

(defn- compile-tool
  [{:strs [parameters result] :as tool}]
  (let [required
        (filterv #(get % "required") parameters)

        optional
        (filterv #(not (get % "required")) parameters)]

    {:tool tool
     :required required
     :optional optional
     :validator (skjema/compile-schema result
                                       {:base (get (document/schema-document "extension") "$id")
                                        :registry (schema-documents result)
                                        :format-assertion true})}))

(defn- resolve-options
  [id parameters options]
  (let [options
        (wire/->wire options)

        pairs
        (mapcat (fn [{:strs [name aliases]}]
                  (map #(vector % name) (cons name aliases)))
                parameters)

        names
        (into {} pairs)

        parsed
        (reduce-kv (fn [m k v]
                     (let [canonical (get names k)]
                       (cond (nil? canonical) (throw (ex-info
                                                       (str "Unknown option " k " for " id ".")
                                                       {:type ::arguments}))
                             (contains? m canonical)
                             (throw (ex-info (str "Duplicate option " canonical " for " id ".")
                                             {:type ::arguments}))
                             :else (assoc m canonical v))))
                   {}
                   options)]

    (into {}
          (keep (fn [{:strs [name default] :as param}]
                  (cond (contains? parsed name) [name (get parsed name)]
                        (contains? param "default") [name default])))
          parameters)))

(defn- call-request
  [{:keys [required optional]} id args]
  (let [n
        (count required)

        args
        (vec args)

        options
        (get args n)]

    (when-not (or (= n (count args)) (and (seq optional) (= (inc n) (count args)) (map? options)))
      (throw (ex-info (str "Invalid arguments for "
                           id
                           ": give "
                           n
                           " positional arguments"
                           (when (seq optional) " and an optional map")
                           ".")
                      {:type ::arguments})))
    (walk/postwalk (fn [value]
                     (if (bytes? value)
                       {"__vis_bytes__" (.encodeToString (Base64/getEncoder) ^bytes value)}
                       value))
                   (cond-> {:op "call" :id id :args (subvec args 0 n)}
                     (seq optional)
                     (assoc :options (resolve-options id optional (or options {})))))))

(defn- state-directory
  [scope name]
  (let [digest
        (MessageDigest/getInstance "SHA-256")

        hash
        (.formatHex (HexFormat/of) (.digest digest (.getBytes (wire/json-str scope) "UTF-8")))]

    (io/file (paths/vis-home) "extension-state" "babashka" hash name)))

(defn- attach-options
  [environment payload]
  (if-let [path (get payload "path")]
    (let [{:keys [^File file refusal]}
          (read-gate/readable-file environment (read-gate/env-root environment) path)
          limit (long capture/*attachment-limit-bytes*)]

      (when refusal (throw (ex-info (:message refusal) (dissoc refusal :message))))
      (if (> (.length file) limit)
        payload
        (with-open [in (BufferedInputStream. (io/input-stream file))]
          (let [data (.readNBytes in (int (inc limit)))]
            (if (> (alength data) limit)
              payload
              (-> payload
                  (dissoc "path")
                  (update "filename" #(or % (.getName file)))
                  (assoc "base64" (.encodeToString (Base64/getEncoder) data))))))))
    payload))

(defn- attachment-service
  [op payload]
  (let [doors (attach/extension-host-doors)]
    (if (= "attachment-list" op)
      (wire/parse-json ((doors "__vis_host_list_attachments__") payload))
      (let [[target version] payload]
        (case op
          "attachment-get"
          (-> ((doors "__vis_host_get_attachment__") target version)
              wire/parse-json
              wire/->engine
              wire/->wire)

          "attachment-read"
          ((doors "__vis_host_read_attachment__") target version)

          "attachment-show"
          (vec ((doors "__vis_host_show_attachment__") target version)))))))

(defn- caller-info
  [{:keys [session-id db-info] :as environment}]
  (when-not session-id (throw (ex-info "No session called this tool." {})))
  {:session-id (str session-id)
   :turn (or (:turn-position (loop/read-turn-state environment)) 1)
   :is-child (boolean (when db-info (:parent_id (db/db-agent-info db-info session-id))))})

(defn- ask!
  [session-id {:strs [prompt title is_masked is_confirmation timeout_ms]} secrets]
  (when-not (and session-id
                 (string? prompt)
                 (not (str/blank? prompt))
                 (or (nil? title) (string? title))
                 (or (nil? is_masked) (boolean? is_masked))
                 (or (nil? is_confirmation) (boolean? is_confirmation))
                 (not (and is_masked is_confirmation))
                 (or (nil? timeout_ms) (nat-int? timeout_ms)))
    (throw (ex-info "Give a prompt and valid options in a session to ask for input." {})))
  (let [answer
        (view/request! (cond-> {:session-id (str session-id)
                                :title (or (not-empty title)
                                           (if is_confirmation "Confirmation" "Input"))
                                :nodes (if is_confirmation
                                         [{:id "prompt" :type :paragraph :text prompt}]
                                         [{:id "value"
                                           :label prompt
                                           :type (if is_masked :password :plaintext)
                                           :is-required true}])}
                         is_confirmation
                         (assoc :submit-label
                           "Continue" :cancel-label
                           "Stop")

                         (some? timeout_ms)
                         (assoc :timeout-ms timeout_ms)))

        value
        (get-in answer [:values "value"])]

    (if (:is-submitted answer)
      (if is_masked
        (try (if-let [secret (view/reveal-secret value)]
               (do (swap! secrets conj secret) {:status "answered" :value secret})
               {:status "cancelled"})
             (finally (view/forget-secret! value)))
        {:status "answered" :value (if is_confirmation true value)})
      {:status "cancelled"})))

(defn- check-secret!
  [secrets data]
  (when (and (seq @secrets)
             (some (fn [value]
                     (and (string? value) (some #(and (seq %) (str/includes? value %)) @secrets)))
                   (tree-seq coll? seq data)))
    (throw (ex-info "A masked answer cannot leave the extension." {}))))

(defn- temp-dir!
  [{:keys [session/scratch jail-policy-fn]} dir]
  (when-not (and scratch jail-policy-fn)
    (throw (ex-info "This session has no writable scratch directory." {:type :vis/unsupported})))
  (locking dir
    (when (= ::closed @dir) (throw (ex-info "The tool call has ended." {})))
    (or @dir
        (reset! dir (Files/createTempDirectory (.toPath (.getCanonicalFile (io/file scratch)))
                                               "extension-"
                                               (make-array FileAttribute 0))))))

(defn- delete-temp!
  [dir]
  (when dir
    ;; Do not follow links made by the tool inside this directory.
    (with-open [tree (Files/walk dir (make-array FileVisitOption 0))]
      (doseq [path (reverse (iterator-seq (.iterator tree)))]
        (Files/deleteIfExists path)))))

(defn- wait-millis
  [seconds]
  (when-not (and (number? seconds) (not (neg? (double seconds))) (Double/isFinite (double seconds)))
    (throw (ex-info "Give a finite, nonnegative shell wait in seconds." {})))
  (long (Math/ceil (* 1000.0 (double seconds)))))

(defn- wait-shell
  [capability ^long timeout-ms]
  (let [started (System/nanoTime)]
    (loop [left timeout-ms]
      (let [{:strs [state value snapshot]}
            (shell/sdk-task-op capability "await" {"timeout_ms" left})
            remaining (- timeout-ms (quot (- (System/nanoTime) started) 1000000))]

        (cond (= "missing" state) (throw (ex-info "This shell is no longer available." {}))
              (and (= "running" state) (pos? remaining)) (recur remaining)
              :else (or value snapshot (shell/sdk-task-op capability "snapshot" {})))))))

(defn- cancel-shells!
  [entry pred]
  (let [[before after] (swap-vals! (:shells entry)
                                   (fn [rows]
                                     (into {} (remove (comp pred val)) rows)))]
    (doseq [[key capability] before
            :when (not (contains? after key))]

      (shell/sdk-task-op capability "cancel" {}))))

(defn- owned-shell [entry environment id] (get @(:shells entry) [(:session-id environment) id]))

(defn- absolute-paths?
  [paths]
  (or (nil? paths)
      (and (vector? paths) (every? #(and (string? %) (.isAbsolute (io/file %))) paths))))

(defn- shell-grants
  [environment extension-name paths]
  (if (or (seq paths) (seq (extension/current-extension-grants)))
    (let [protected
          {:home (System/getProperty "user.home") :vis-home (config/config-dir)}

          declared
          (concat (:shell/extension-grants environment) (extension/current-extension-grants))]

      (assoc environment
        :shell/extension-grants
        (into (vec declared)
              (map #(security-policy/extension-grant
                      extension-name
                      {"path" % "mode" "read" "reason" "Run the extension toolchain."}
                      protected))
              paths)))
    environment))

(defn- start-shell!
  [{:keys [shell-origin shells closed? contract] :as entry} environment call [command opts]]
  (let [session
        (:session-id environment)

        timeout-ms
        (wait-millis (get opts "timeout_secs" 0))

        read-write
        (get opts "read_write")

        read-only
        (get opts "read_only")]

    (when-not (and session (:jail-policy-fn environment))
      (throw (ex-info "This session has no shell jail policy." {:type :vis/unsupported})))
    (when-not
      (and (string? command) (map? opts) (absolute-paths? read-write) (absolute-paths? read-only))
      (throw (ex-info "Give a shell command and absolute paths for shell grants." {})))
    (let [env
          (shell-grants (assoc environment :shell-origin shell-origin)
                        (get contract "name")
                        read-only)

          result
          (-> (shell/jailed-shell env
                                  (cond-> (assoc (select-keys opts ["cwd" "env" "stdin" "timeout"])
                                            "command" command)
                                    (some? (get opts "shell_id"))
                                    (assoc "id" (get opts "shell_id"))

                                    (seq read-write)
                                    (assoc "allow_read_write" read-write)))
              shell/task-result)

          {:strs [id token snapshot]}
          (get-in result [:result "__vis_shell_task__"])

          shell-id
          (get snapshot "id")

          key
          [session shell-id]

          capability
          {:session session :task-id id :token token :origin shell-origin :id shell-id :call call}]

      (when-not (and (:success? result) id token shell-id)
        (throw (ex-info (or (get-in result [:error :message]) "Cannot start the jailed shell.")
                        {})))
      (swap! shells update
        key
        (fn [prior]
          (if (= token (:token prior)) prior capability)))
      (when (or @closed? (cancellation/cancelled? (:cancel-token environment)) (not @call))
        (cancel-shells! entry #(identical? call (:call %)))
        (throw (InterruptedException. "The Babashka extension call ended.")))
      (if (pos? timeout-ms) (wait-shell capability timeout-ms) snapshot))))

(defn- shell-service
  [entry environment call op payload]
  (case op
    "shell"
    (start-shell! entry environment call payload)

    "shell-attach"
    (when-let [capability (owned-shell entry environment payload)]
      (let [row (wait-shell capability 0)]
        (when (= "running" (get row "status")) row)))

    "shell-wait"
    (let [[id seconds] payload]
      (if-let [capability (owned-shell entry environment id)]
        (wait-shell capability (wait-millis seconds))
        (throw (ex-info "This extension does not own that shell." {}))))

    "shell-list"
    (into []
          (comp (filter (fn [[[sid _] _]]
                          (= sid (:session-id environment))))
                (keep (fn [[_ capability]]
                        (try (shell/sdk-task-op capability "snapshot" {})
                             (catch clojure.lang.ExceptionInfo e
                               (when-not (= :bash-not-found (:sdk-error (ex-data e)))
                                 (throw e)))))))
          (sort-by (comp second key) @(:shells entry)))

    ("shell-logs" "shell-send")
    (let [[id opts] payload]
      (if-let [capability (owned-shell entry environment id)]
        (shell/sdk-task-op capability (if (= "shell-logs" op) "logs" "send") opts)
        (throw (ex-info "This extension does not own that shell." {}))))

    "shell-cancel"
    (if-let [capability (owned-shell entry environment payload)]
      (shell/sdk-task-op capability "cancel" {})
      false)))

(defn- run-process!
  [environment [argv opts]]
  (when-not (:jail-policy-fn environment)
    (throw (ex-info "This session has no shell jail policy." {:type :vis/unsupported})))
  (when-not (and (vector? argv) (seq argv) (every? string? argv) (map? opts))
    (throw (ex-info "Give a command argument vector and an options map." {})))
  (shell/run-argv environment argv (select-keys opts ["dir" "timeout_secs" "env"])))

(defn- speech-query
  [params]
  (when-let [parts (seq (keep (fn [[k v]]
                                (when (some? v)
                                  (str k "=" (URLEncoder/encode (str v) StandardCharsets/UTF_8))))
                              params))]
    (str "?" (str/join "&" parts))))

(defn- upload-attachment!
  [{:keys [session-id]} {:strs [base64 filename media_type]}]
  (when-not session-id (throw (ex-info "Upload an attachment in a session." {})))
  (let [path
        (str "/v1/sessions/" session-id
             "/attachments" (speech-query {"filename" filename "media_type" media_type}))

        data
        (.decode (Base64/getDecoder) ^String base64)

        {:keys [status body]}
        (gateway-client/request! :post path {:body data :as :string :raw-body? true})

        result
        (wire/parse-json body)]

    (when-not (= 201 status)
      (throw (ex-info (or (get-in result ["error" "message"]) "Cannot upload the attachment.") {})))
    result))

(defn- speech-id
  [id]
  (when-not (and (string? id) (not (str/blank? id)) (not (#{"." ".."} id)))
    (throw (ex-info "Give a speech or voice ID." {})))
  (str/replace (URLEncoder/encode ^String id StandardCharsets/UTF_8) "+" "%20"))

(defn- gateway-json-body
  [{:keys [status body]}]
  (let [data (wire/parse-json (if (bytes? body) (String. ^bytes body StandardCharsets/UTF_8) body))]
    (when-not (<= 200 status 299)
      (throw (ex-info (or (get-in data ["error" "message"]) (str "Vis gateway HTTP " status))
                      {:http-status status})))
    data))

(defn- speech-upload
  [{:strs [base64]}]
  (when-not (and (string? base64) (not (empty? base64)))
    (throw (ex-info "Give audio as a base64 string." {})))
  {:body (.decode (Base64/getDecoder) ^String base64)
   :raw-body? true
   :headers {"Content-Type" "audio/wav"}})

(defn- speech-audio
  [{:keys [status body] :as response}]
  (when-not (= 200 status) (gateway-json-body response))
  {:base64 (.encodeToString (Base64/getEncoder) ^bytes body)})

(defn- speech-requester
  [seconds]
  (let [timeout-ms
        (long (wait-millis seconds))

        started
        (System/nanoTime)]

    (fn [method path opts]
      (let [remaining (- timeout-ms (quot (- (System/nanoTime) started) 1000000))]
        (when (not (pos? remaining)) (throw (ex-info "The speech request timed out." {})))
        (gateway-client/request! method path (assoc opts :timeout-ms remaining))))))

(defn- prepare-speech!
  [request path]
  (loop [method :post]
    (let [model (gateway-json-body (request method path {}))]
      (case (get model "status")
        "ready"
        nil

        "failed"
        (throw (ex-info (or (get model "error") "Speech model preparation failed.") {}))

        (do (Thread/sleep 250) (recur :get))))))

(defn- speech-job!
  [request path speak?]
  (try (loop []

         (let [{:strs [error is_done text]} (gateway-json-body (request :get path {}))]
           (cond error (throw (ex-info error {}))
                 (not is_done) (do (Thread/sleep 250) (recur))
                 speak? (speech-audio (request :get (str path "/audio") {:as :bytes}))
                 :else {:text text})))
       (finally (try (gateway-client/request! :delete path {:timeout-ms 1000})
                     (catch Exception _ nil)))))

(defn- speak-or-transcribe!
  [request op {:strs [text voice engine seed] :as payload}]
  (let [speak?
        (= "speak" op)

        base
        (if speak? "/v1/speech" "/v1/voice")

        query
        (speech-query {"engine" engine})

        opts
        (if speak?
          {:as :bytes
           :body (cond-> {:text text}
                   voice
                   (assoc :voice voice)

                   (some? seed)
                   (assoc :seed seed))}
          (speech-upload payload))]

    (prepare-speech! request (str base "/model" (speech-query {"engine" engine "voice_id" voice})))
    (let [response (request :post (str base query) opts)]
      (if (and speak? (= 200 (:status response)))
        (speech-audio response)
        (speech-job! request
                     (str base "/jobs/" (speech-id (get (gateway-json-body response) "id")))
                     speak?)))))

(defn- speech-service
  [[op {:strs [voice_id engine name language transcript timeout] :as payload}]]
  (when-not (map? payload) (throw (ex-info "Give speech options as a map." {})))
  (let [request
        (speech-requester (or timeout 600))

        base
        "/v1/speech/voices"

        query
        (speech-query {"engine" engine})

        voice-path
        #(str base "/" (speech-id voice_id) query)]

    (case op
      ("speak" "transcribe")
      (speak-or-transcribe! request op payload)

      "voices"
      (get (gateway-json-body (request :get (str base query) {})) "voices")

      "add-voice"
      (get (gateway-json-body (request
                          :post
                          (str base
                               (speech-query
                                 {"engine" engine "name" name "lang" language "text" transcript}))
                          (speech-upload payload)))
           "voice")

      "update-voice"
      (let [changes (cond-> (select-keys payload ["name" "language"])
                      (contains? payload "transcript")
                      (assoc "text" transcript))]
        (get (gateway-json-body (request :patch (voice-path) {:body changes})) "voice"))

      "remove-voice"
      (let [response (request :delete (voice-path) {})]
        (and (not= 404 (:status response)) (true? (get (gateway-json-body response) "is_forgotten"))))

      (throw (ex-info "Unknown speech operation." {})))))

(defn- effective-config
  [key]
  (case key
    "python.environment"
    (if (python-runtime/shared-environment?) "shared" "project")

    "python.dependency_sync"
    (python-runtime/dependency-sync)

    (throw (ex-info "This Vis config key is not available to the extension SDK." {}))))

(defn- bus-stream!
  [owner session {:keys [subscriptions active]} {:strs [op pattern scope id wait_ms]}]
  (case op
    "open"
    (locking subscriptions
      (when (= ::closed @active) (throw (InterruptedException.)))
      (when (>= (count @subscriptions) 64)
        (throw (ex-info "Close a subscription before opening another." {})))
      (let [stream (python-extensions/sdk-bus-stream! {:owner owner :session session :scope scope}
                                                      pattern)]
        (swap! subscriptions assoc (:id stream) (assoc stream :session session))
        {:id (:id stream)}))

    ("poll" "close")
    (let [stream (get @subscriptions id)]
      (when-not (and stream (= session (:session stream)))
        (throw (ex-info "This worker does not own that subscription in this session." {})))
      (if (= "poll" op)
        {:signal (python-extensions/sdk-bus-poll! stream (or wait_ms 0))}
        (do (swap! subscriptions dissoc id) {:is-closed (bus/unsubscribe! owner id)})))))

(defn- input-service!
  [{:keys [inputs active]} sid {:strs [op id request wait_ms]}]
  (when-not sid (throw (ex-info "Ask for input in a session." {})))
  (case op
    "open"
    (locking inputs
      (when (= ::closed @active) (throw (InterruptedException.)))
      (when (>= (count @inputs) 64)
        (throw (ex-info "Read a finished input request before opening another." {})))
      (let [receipt (view/start-input! (assoc request "session_id" (str sid)))]
        (swap! inputs assoc (:id receipt) (assoc receipt :session sid))
        {:id (:id receipt)}))

    ("poll" "cancel")
    (let [receipt (get @inputs id)]
      (when-not (and receipt (= sid (:session receipt)))
        (throw (ex-info "This worker does not own that input request in this session." {})))
      (if (= "cancel" op)
        {:is-cancelled (boolean (view/cancel-input! receipt))}
        (when-let [answer (deref (:promise receipt) (long (or wait_ms 0)) nil)]
          (swap! inputs dissoc id)
          (view/answer->wire answer))))))

(defn- sdk-route!
  [owner environment method route query]
  (python-extensions/sdk-request! owner
                                  environment
                                  (cond-> {"method" method "route" route}
                                    query
                                    (assoc "query" (subs query 1)))))

(defn- sdk-response
  [{:keys [status headers content]}]
  {:status status :headers headers :body (.decode (Base64/getDecoder) ^String content)})

(defn- speech-sdk!
  [owner environment op {:strs [job_id engine prepare voice_id]}]
  (let [[method path]
        (case op
          "speech-events"
          ["GET" (str "/v1/speech/jobs/" (speech-id job_id))]

          "speech-transcription-events"
          ["GET" (str "/v1/voice/jobs/" (speech-id job_id))]

          "speech-model"
          [(if prepare "POST" "GET") "/v1/speech/model"]

          "voice-sample"
          ["GET" (str "/v1/speech/voices/" (speech-id voice_id) "/sample")])

        response
        (sdk-response (sdk-route! owner environment method path (speech-query {"engine" engine})))]

    (if (= "voice-sample" op) (speech-audio response) (gateway-json-body response))))

(defn- list-models!
  [owner environment {:strs [provider is_available]}]
  (let [response
        (sdk-response (sdk-route! owner environment "GET" "/v1/models" nil))

        models
        (get (gateway-json-body response) "models")]

    (when-not (document/valid? "provider" "models" models)
      (throw (ex-info "The gateway returned an invalid model catalog." {})))
    (filterv (fn [model]
               (and (or (nil? provider) (= provider (get model "provider")))
                    (or (nil? is_available) (= is_available (get model "is_available")))))
      models)))

(declare invoke-callback!)

(defn- live-service!
  [{:keys [contract worker closed?]} environment process invoke payload]
  (let [{:strs [on_event hooks view op]}
        payload

        owner
        (get contract "name")

        sid
        (some-> (:session-id environment)
                str)]

    (when (and on_event
               (not (and (= "open" op)
                         (some #(= on_event (get % "id")) (get contract "app_actions")))))
      (throw (ex-info "Use an app action ID declared by this extension." {})))
    (when (and hooks (not= (get hooks "reload") (declaration/callback-id "apps" (get view "key"))))
      (throw (ex-info "The reload hook must be the app's declared open callback." {})))
    (when (and (= "open" op) (contains? view "session_id") (not= sid (get view "session_id")))
      (throw (ex-info "An extension can open views only in its own session." {})))
    (when (or @closed? (not (identical? process @worker)))
      (throw (ex-info "The Babashka view owner is no longer active." {})))
    (try
      (wire/parse-json (view/live-json!
                         (wire/json-str (dissoc payload "on_event"))
                         {:extension owner
                          :context process
                          :listener-factory
                          (when on_event
                            (fn [view-id]
                              (fn [event event-sid]
                                (when (or @closed? (not (identical? process @worker)))
                                  (throw (ex-info "The Babashka view owner is no longer active." {})))
                                (invoke (-> environment
                                            (dissoc :cancel-token)
                                            (assoc :session-id event-sid))
                                        (declaration/callback-id "app_actions" on_event)
                                        {"event" (wire/->wire (assoc event
                                                                :view-id view-id))}))))}))
      (finally
        (when (or @closed? (not (identical? process @worker)))
          (view/close-owned-by! process))))))

(defn- run-service
  [{:keys [contract state-dir] :as entry} environment call dir secrets op payload]
  (check-secret! secrets payload)
  (extension/with-context
    {:env environment :ext (:spec entry)}
    (case op
      "setting"
      (let [id (if (map? payload) (get payload "id") payload)]
        (when-let [setting (some #(when (= id (get % "id")) %) (get contract "settings"))]
          (let [root (python-extensions/extension-setting-root (:setting-home-root entry))
                spec (some #(when (= id (:id %)) %) (:ext/toggles (:spec entry)))
                fallback (if (and (:read-fn spec) (map? payload))
                           (:value (toggles/spec-value spec (get payload "default"))
                                   (:default spec))
                           (get setting "default"))]

            (python-extensions/resolve-extension-setting root
                                                         (:ext/project-path (:spec entry))
                                                         (get contract "name")
                                                         environment
                                                         id
                                                         fallback))))

      "setting-root"
      (let [root (python-extensions/extension-setting-root (:setting-home-root entry))]
        (python-extensions/project-root-in root (:ext/project-path (:spec entry))))

      "live"
      (live-service! entry environment (:view-owner entry) (partial invoke-callback! entry) payload)

      "provider-auth-print"
      (if-let [printer bb-callbacks/*provider-printer*]
        (do (printer payload) nil)
        (throw (ex-info "Provider output is only available during sign-in." {})))

      "ui-media"
      (apply guest-ui/media-reply payload)

      "env"
      (when (some #{payload} (get contract "env")) (config/extension-env-value payload))

      "host-env"
      (do (when-not (some #{payload} (get contract "env"))
            (throw (ex-info "Declare the environment name in the extension contract." {})))
          (config/*extension-getenv* payload))

      "config"
      (effective-config payload)

      "hook-env"
      (or (python-extensions/sdk-call-env environment) {})

      ("state-get"
       "state-set"
       "state-delete"
       "state-keys"
       "state-items"
       "state-pop"
       "state-clear"
       "state-update")
      (python-extensions/sdk-state! op payload)

      "state-dir"
      (let [dir (.getCanonicalFile (io/file state-dir))]
        (when-not (or (.isDirectory dir) (.mkdirs dir))
          (throw (ex-info "Cannot make the extension state directory." {})))
        (.getPath dir))

      ("attachment-list" "attachment-get" "attachment-read" "attachment-show")
      (attachment-service op payload)

      "attachment-upload"
      (upload-attachment! environment payload)

      "attach"
      (get (attach/attach-print-reply (attach-options environment payload)) "value")

      "caller"
      (caller-info environment)

      "workspace-root"
      (workspace/workspace-root environment)

      "workspace-files"
      (some-> (workspace/workspace-root environment)
              workspace/workspace-files)

      "project-root"
      (some-> (workspace/workspace-root environment)
              (python-extensions/project-root-in (:ext/project-path (:spec entry))))

      "python-runtime"
      (python-runtime/locations)

      "temp-dir"
      (str (temp-dir! environment dir))

      "ask"
      (ask! (:session-id environment) payload secrets)

      "ask-form"
      (let [sid (:session-id environment)]
        (when-not sid (throw (ex-info "Ask for input in a session." {})))
        (wire/parse-json (view/request-json! (wire/json-str (assoc payload
                                                              "session_id" (str sid))))))

      "secret-reveal"
      (when-let [secret (view/reveal-secret payload)]
        (swap! secrets conj secret)
        secret)

      "secret-forget"
      (view/forget-secret! payload)

      "tool-call"
      (let [[tool args kwargs] payload]
        (when (= "bash" tool) (throw (ex-info "Use vis.extension/shell! to start a shell." {})))
        (python-extensions/sdk-call-tool! (:calls entry) tool args kwargs))

      ("shell" "shell-wait" "shell-attach" "shell-cancel" "shell-list" "shell-logs" "shell-send")
      (shell-service entry environment call op payload)

      "process"
      (run-process! environment payload)

      "speech"
      (speech-service payload)

      "activity-publish"
      (extension/publish-activity! payload)

      "context-provider"
      extension/*tool-call-provider*

      "context-detached"
      (task/detached?)

      "bus-publish"
      {:delivered (bus/publish-json! {:owner (get contract "name")
                                      :session (:session-id environment)}
                                     (get payload "topic")
                                     (wire/json-str (get payload "data"))
                                     (get payload "scope"))}

      "bus-subscribe"
      (bus-stream! (get contract "name") (:session-id environment) entry payload)

      "input-cancel"
      (input-service! entry (:session-id environment) payload)

      "gateway-request"
      (python-extensions/sdk-request! (get contract "name") environment payload)

      ("speech-events" "speech-transcription-events" "speech-model" "voice-sample")
      (speech-sdk! (get contract "name") environment op payload)

      "model-list"
      (list-models! (get contract "name") environment payload)

      "notify"
      (python-extensions/sdk-notify! (get contract "name")
                                     (:session-id environment)
                                     (wire/->wire payload))

      (throw (ex-info "Unknown Vis extension service." {})))))

(def ^:private ^:dynamic *active-workers*
  "Processes paused in synchronous host services, indexed by worker atom."
  {})

(def ^:private ^:dynamic *call-depth* 0)

(defn- stop-entry!
  [{:keys [worker closed? hook-worker] :as entry}]
  (when-let [process (locking worker (reset! closed? true) (first (reset-vals! worker nil)))]
    (stop-process! process)
    (view/close-owned-by! process))
  (.shutdownNow ^ThreadPoolExecutor hook-worker)
  (cancel-shells! entry (constantly true)))

(defn- discard-worker!
  [{:keys [worker]} process]
  (when (locking worker (compare-and-set! worker process nil))
    (stop-process! process)
    (view/close-owned-by! process)))

(defn- ensure-worker!
  [{:keys [worker closed? contract startup-timeout-ms] :as entry}]
  (let [process (locking worker
                  (when @closed?
                    (throw (ex-info "The Babashka extension is closed." {:type ::closed})))
                  (if (when-let [^Process p (:process @worker)]
                        (.isAlive p))
                    nil
                    (do (when-let [old (first (reset-vals! worker nil))]
                          (stop-process! old)
                          (view/close-owned-by! old))
                        (reset! worker (start-process! entry)))))]
    (if-not process
      (or @worker (throw (ex-info "The Babashka extension is closed." {:type ::closed})))
      (try (let [{:keys [value error]}
                 (exchange! process
                            (if (= 2 (get contract "contract_version"))
                              {:op "load" :entry declaration/entry :contract contract}
                              {:op "load"
                               :namespace (get-in contract ["implementations" "babashka" "ns"])
                               :ids (mapv #(get % "id") (get contract "tools"))})
                            nil
                            startup-timeout-ms)]
             (when-not (true? value)
               (throw (ex-info (str "Cannot load Babashka extension " (get contract "name")
                                    ": " error)
                               {:type ::registration})))
             process)
           (catch Throwable t (discard-worker! entry process) (throw t))))))

(defn- invoke-worker!
  [{:keys [^ReentrantLock calls timeout-ms worker] :as entry} environment request dir secrets]
  (when (>= (long *call-depth*) 16)
    (throw (ex-info "The Babashka extension call depth limit was reached." {})))
  (let [paused (get *active-workers* worker)
        active (when (identical? *exchange-thread* (Thread/currentThread)) paused)]
    (when (and paused (not active))
      (throw (ex-info "A nested worker call must run on its exchange thread." {})))
    (when-not active
      (cond (or extension/*nested-tool-call?* (seq *active-workers*))
            (when-not (.tryLock calls)
              (throw (ex-info "The Babashka extension is busy; the nested tool call cannot wait."
                              {})))
            (and timeout-ms (= "callback" (:op request)))
            (when-not (.tryLock calls (long timeout-ms) TimeUnit/MILLISECONDS)
              (throw (ex-info "The Babashka extension callback timed out waiting for the worker."
                              {:type ::timeout})))
            :else (.lockInterruptibly calls)))
    (try (let [token (:cancel-token environment)]
           (when (cancellation/cancelled? token) (throw (InterruptedException.)))
           (let [process (or active (ensure-worker! entry))
                 call (atom true)
                 stop! (fn []
                         (reset! call false)
                         (try (discard-worker! entry process)
                              (finally (cancel-shells! entry #(identical? call (:call %))))))
                 dispose! (cancellation/on-cancel! token stop!)
                 service (partial run-service
                                  (assoc (merge entry
                                                (select-keys process [:subscriptions :inputs :active]))
                                    :view-owner process)
                                  environment
                                  call
                                  dir
                                  secrets)]

             (try (let [reply (binding [*active-workers* (assoc *active-workers* worker process)
                                        *call-depth* (inc *call-depth*)]

                                ;; The guest is waiting for this host service. It can dispatch
                                ;; another call on the same connection before taking its reply.
                                (if active
                                  (exchange-lines! process request service)
                                  (exchange! process request service timeout-ms)))]
                    (when (cancellation/cancelled? token) (throw (InterruptedException.)))
                    reply)
                  (catch Throwable t
                    (if active
                      (cancel-shells! entry #(identical? call (:call %)))
                      (stop!))
                    (if (cancellation/cancelled? token) (throw (InterruptedException.)) (throw t)))
                  (finally (reset! call false) (when dispose! (dispose!))))))
         (finally (when-not active (.unlock calls))))))

(defn invoke!
  "Call a registered tool. A dead worker starts again for the next call. A call
   that loses its worker is never tried again."
  [{:keys [tools] :as entry} environment id args]
  (let [{:keys [validator] :as tool} (get tools id)]
    (when-not tool (throw (ex-info (str "Unknown Babashka tool " id ".") {:type ::unknown-tool})))
    (let [request (call-request tool id args)
          dir (atom nil)
          secrets (atom [])]

      (try (let [{:keys [error error-type value] :as reply}
                 (invoke-worker! entry environment request dir secrets)]
             (check-secret! secrets reply)
             (when error
               (throw (ex-info error
                               {:type
                                (if (= "unsupported" error-type) :vis/unsupported ::tool-error)
                                :tool id})))
             (when-let [explanation (skjema/explain validator value)]
               (throw (ex-info (str "Babashka tool " id
                                    " returned a value outside its result schema: "
                                    (document/explain-text explanation value))
                               {:type ::invalid-result :tool id})))
             value)
           (finally (locking dir (delete-temp! (first (reset-vals! dir ::closed)))))))))

(defn setting-spec
  "Build a setting row for the host catalog or session from one declaration."
  [invoke {:strs [type] :as setting}]
  (let [fields {"is_secret" :secret?
                "is_settings" :settings?
                "is_persist" :persist?
                "is_experimental" :experimental?}]
    (merge (-> (dissoc setting "read" "write" "on_change")
               (update-keys #(get fields % (wire/engine-key %)))
               (assoc :type (keyword (or type "boolean")))
               (update :persist? #(if (nil? %) true %)))
           (bb-callbacks/setting-callbacks invoke setting))))

(defn- invoke-callback!
  [entry environment id payload]
  (let [dir
        (atom nil)

        secrets
        (atom [])

        request
        {:op "callback" :version 1 :id id :payload payload}]

    (try (let [{:keys [error value] :as reply}
               (invoke-worker! (-> entry
                                   (assoc :spec @(:callback-spec entry))
                                   (update :timeout-ms #(or % settings/*eval-timeout-ms*)))
                               environment
                               request
                               dir
                               secrets)]
           (check-secret! secrets reply)
           (when error (throw (ex-info error {:type ::callback-error :callback id})))
           value)
         (finally (locking dir (delete-temp! (first (reset-vals! dir ::closed))))))))

(defn dispatch-callback!
  "Call a declared handler from a host contribution, with its callback context."
  [entry environment id payload]
  (invoke-callback! entry environment id payload))

(defn- enqueue-hook!
  [{:keys [worker closed? contract hook-worker]} run]
  (when-not (or @closed? (contains? *active-workers* worker))
    (try (.execute ^ThreadPoolExecutor hook-worker ^Runnable run)
         (catch RejectedExecutionException _
           (when-not @closed?
             (tel/log!
               {:level :warn :id ::hook-dropped :data {:extension (get contract "name")}}))))))

(defn- registry-spec
  [{:keys [contract] :as entry}]
  (let [{:strs [name alias category settings]}
        contract

        alias
        (kebab (or alias name))

        grouped?
        (seq (get contract "groups"))]

    (registration/registry-spec
      contract
      {:source-ns 'com.blockether.vis.internal.extension.babashka-worker
       :alias (symbol alias)
       :kind category}
      (merge
        {:ext/toggles (mapv (partial setting-spec (partial invoke-callback! entry)) settings)
         :ext/engine {:ext.engine/exact-symbol-names? (boolean grouped?)
                      :ext.engine/symbols
                      (mapv
                        (fn [[group {:strs [id doc result activity tag] :as tool}]]
                          (let [rpc-id
                                (declaration/tool-id group id)

                                {:keys [required optional]}
                                (get-in entry [:tools rpc-id])

                                argv
                                (into ['env] (map #(symbol (kebab (get % "name")))) required)

                                sym
                                (if grouped?
                                  (symbol (if group (kebab group) alias) (kebab id))
                                  (symbol (kebab id)))]

                            (assoc (extension/symbol-entry
                                     {:symbol sym
                                      :doc doc
                                      :arglists [(cond-> argv
                                                   (seq optional)
                                                   (conj 'options))]
                                      :fn (fn [environment & args]
                                            (extension/success
                                              {:result (invoke! entry environment rpc-id args)}))}
                                     (cond-> {:inject-env? true
                                              :tag (keyword (or tag "observation"))
                                              :description doc
                                              :result
                                              "Data that satisfies the declared result schema."
                                              :on-error-fn extension/tool-failure-on-error}
                                       activity
                                       (assoc :presenter
                                         (keyword (get activity "presenter")) :activity
                                         (cond-> {:show-start (get activity "show_start" true)}
                                           (get activity "label")
                                           (assoc :headline (get activity "label"))))

                                       (seq optional)
                                       (assoc :params
                                         (mapv (fn [{:strs [name doc]}]
                                                 (cond-> {:name name}
                                                   (seq doc)
                                                   (assoc :note doc)))
                                               optional))))
                              :extension/result-schema result
                              :extension/tool-contract tool)))
                        (declaration/tools contract))}}
        (bb-callbacks/contributions contract
                                    (partial invoke-callback! entry)
                                    (partial enqueue-hook! entry))))))

(defn pool "Make the gateway-owned pool. Close it before gateway shutdown." [] (atom {}))

(defn register!
  "Load and check an installed package before publishing its registry spec.

   :scope is the pool owner key. :package-root is the installed snapshot directory.
   :classpath overrides the prepared package-local paths from classpath.json. Either pass the
   session :environment (for its pinned binary) or an absolute :executable.
   The same immutable package and executable reuse one worker within the scope.
   Pass :state-scope when different worker owners share durable extension state."
  [pool
   {:keys [scope package-root classpath executable environment state-dir state-scope path-env
           startup-timeout-ms timeout-ms]
    :or {startup-timeout-ms 5000}}]
  (let [root
        (.getCanonicalFile (io/file package-root))

        contract
        (implementation/validate! (implementation/read-manifest! root))

        name
        (get contract "name")

        executable
        (io/file (or executable (installed-executable environment)))]

    (when-not (and (some? scope)
                   (.isAbsolute executable)
                   (.canExecute executable)
                   (or (nil? timeout-ms) (pos-int? timeout-ms))
                   (pos-int? startup-timeout-ms))
      (throw (ex-info "Give an owner scope, an absolute Babashka binary, and positive time limits."
                      {})))
    (when (= 2 (get contract "contract_version"))
      (implementation/regular-file! root
                                    declaration/entry
                                    "The installed Babashka entry is missing."))
    (let [classpath
          (package-classpath root (or classpath (prepared-classpath root) (raw-classpath root)))

          key
          [scope name]

          setting-home-root
          (python-extensions/extension-setting-home-root environment)

          install
          [root contract executable classpath setting-home-root]]

      (locking pool
        (when (nil? @pool)
          (throw (ex-info "The Babashka extension pool is closed." {:type ::closed})))
        (let [current (get @pool key)]
          (if (= install (:install current))
            current
            (let [entry {:contract contract
                         :install install
                         :root root
                         :classpath classpath
                         :executable executable
                         :path-env path-env
                         :setting-home-root setting-home-root
                         :state-dir (or state-dir (state-directory (or state-scope scope) name))
                         :worker (atom nil)
                         :callback-spec (volatile! nil)
                         :closed? (atom false)
                         :calls (ReentrantLock.)
                         :hook-worker (callbacks/hook-worker name (constantly nil))
                         :shell-origin (str "babashka-extension:" (UUID/randomUUID))
                         :shells (atom {})
                         :startup-timeout-ms startup-timeout-ms
                         :timeout-ms timeout-ms
                         :tools (into {}
                                      (map (fn [[group tool]]
                                             [(declaration/tool-id group (get tool "id"))
                                              (compile-tool tool)]))
                                      (declaration/tools contract))}
                  entry (assoc entry :spec (extension/build-extension (registry-spec entry)))]

              (vreset! (:callback-spec entry) (:spec entry))
              (ensure-worker! entry)
              (swap! pool assoc key entry)
              (when current (stop-entry! current))
              entry)))))))

(defn prune-scope!
  "Stop and forget the workers in `scope` whose package names are not in `keep-names`."
  [pool scope keep-names]
  (locking pool
    (doseq [[[owner name :as key] entry]
            @pool

            :when (and (= owner scope) (not (contains? keep-names name)))]

      (swap! pool dissoc key)
      (stop-entry! entry)))
  nil)

(defn stop-scope!
  "Stop and forget all workers owned by this scope. Call before session retirement."
  [pool scope]
  (prune-scope! pool scope #{}))

(defn close!
  "Stop all owned workers and refuse more registrations."
  [pool]
  (locking pool
    (doseq [entry (vals (first (reset-vals! pool nil)))]
      (stop-entry! entry)))
  nil)
