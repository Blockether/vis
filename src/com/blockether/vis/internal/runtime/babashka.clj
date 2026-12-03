(ns com.blockether.vis.internal.runtime.babashka
  "Babashka guest, using the session worker jail and host-owned checkpoints."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.config.runtime-settings :as settings]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.foundation.introspection :as introspection]
            [com.blockether.vis.internal.foundation.mpl-capture :as mpl-capture]
            [com.blockether.vis.internal.foundation.shell :as shell]
            [com.blockether.vis.internal.foundation.shim-attach :as shim-attach]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.python.host :as host]
            [com.blockether.vis.internal.python.worker :as worker]
            [com.blockether.vis.internal.python.worker-peer :as peer]
            [com.blockether.vis.internal.runtime.babashka-legacy :as legacy]
            [com.blockether.vis.internal.runtime.guest :as guest]
            [com.blockether.vis.internal.runtime.guest-pages :as pages]
            [com.blockether.vis.internal.runtime.guest-ui :as guest-ui]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.task :as task]
            [com.blockether.vis.internal.util :as util]
            [com.blockether.vis.internal.view.core :as view]
            [com.blockether.vis.internal.workspace.core :as workspace])
  (:import [java.io ByteArrayOutputStream File]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util Base64]
           [java.util.zip GZIPInputStream]
           [org.apache.commons.compress.archivers.tar TarArchiveEntry TarArchiveInputStream]))

(set! *warn-on-reflection* true)

(def version "1.12.214")

(def ^:private state-format
  {"runtime_id" "babashka" "format_id" "vis-babashka-json" "format_version" 1})

(def ^:private legacy-state-format
  {"runtime_id" "babashka" "format_id" "vis-babashka-edn" "format_version" 1})

(def ^:private source-file "helpers.clj")

(defn- executable-name
  []
  (if (str/starts-with? (System/getProperty "os.name") "Windows") "bb.exe" "bb"))

(defn- unpack!
  [archive]
  (let [exe
        (executable-name)

        wanted
        {exe (* 128 1024 1024) "worker.clj" 65536 "vis.clj" 65536 "bb.edn" 4096 "LICENSE" 65536}

        dir
        (.toFile (Files/createTempDirectory "vis-babashka-" (make-array FileAttribute 0)))]

    (try (with-open [in (TarArchiveInputStream. (GZIPInputStream. (io/input-stream archive)))]
           (loop [seen #{}]
             (if-let [^TarArchiveEntry entry (.getNextEntry in)]
               (let [name (.getName entry)
                     cap (get wanted name)]

                 (when-not (and cap
                                (not (seen name))
                                (.isFile entry)
                                (not (.isSparse entry))
                                (<= 1 (.getSize entry) (long cap)))
                   (throw (ex-info "Invalid file in the Babashka package." {:entry name})))
                 (with-open [out (io/output-stream (io/file dir name))]
                   (.transferTo in out))
                 (recur (conj seen name)))
               (when-not (= seen (set (keys wanted)))
                 (throw (ex-info "The Babashka package is incomplete." {}))))))
         (when-not (.setExecutable (io/file dir exe) true true)
           (throw (ex-info "Cannot make Babashka executable." {})))
         (.deleteOnExit dir)
         (doseq [name (keys wanted)]
           (.deleteOnExit (io/file dir name)))
         dir
         (catch Throwable t (checkpoint/delete-tree! dir) (throw t)))))

(defn- request!
  [{:keys [peer session lock features]} op code timeout & [call deadline block-context]]
  (locking lock
    (peer/request! peer
                   (cond-> {"op" (legacy/wire-name (if (map? features) features @features) op)
                            "session" session "code" code}
                     call
                     (assoc "call" call "stream_stdout" true)
                     block-context
                     (assoc "context" block-context)
                     deadline
                     (with-meta {:await-reply! #(settings/await-wall %1 deadline %2)}))
                   timeout)))

(def ^:private stdout-limit (* 64 1024))

(defn- receive-output!
  [{:keys [session output features]} {:strs [event call data] caller "session"}]
  (when (and (= (legacy/wire-name @features "block_stdout") event) (= session caller) (string? data) (<= (count data) 8192))
    (when-let [^ByteArrayOutputStream out (get @output call)]
      (when-let [^bytes chunk (try (.decode (Base64/getDecoder) ^String data)
                                   (catch IllegalArgumentException _ nil))]
        (locking out
          (.write out chunk 0 (min (alength chunk) (- stdout-limit (.size out)))))))))

(defn- sdk-service
  [{:keys [session active environment features] :as context} message]
  (let [{:strs [call op tool payload] caller "session"} message
        environment (or (some-> environment :extension-sync deref :env) environment)]
    {"value"
     (wire/json-str
       (try (if-let [invoke (and (= (legacy/wire-name @features "host_call") op) (= session caller) (get @active call))]
              (if-let [handler ((if (= 1 (get @features "protocol")) legacy/sdk-handler guest/handler)
                                (assoc context :environment environment :call call
                                               :cancel-token (:cancel-token (meta invoke))) tool)]
                (let [{:strs [args kwargs]} (json/read-json payload)]
                  (when-not (and (vector? args) (or (nil? kwargs) (map? kwargs)))
                    (throw (ex-info "Invalid guest tool arguments." {})))
                  {"value" (wire/->wire (invoke handler (host/call-args args kwargs)))})
                {"error" "The tool is not bound to this block."})
              {"error" "The tool is not bound to this block."})
            (catch Throwable t (host/failure-reply t))))}))

(defn- serve!
  [context connection message]
  (let [reply (if (= 2 (get @(:features context) "sdk"))
                (sdk-service context message)
                (legacy/service context message))
        id (get message "id")]
    (when (peer/claim-reply! connection id) (peer/send-line! connection (assoc reply "id" id)))))

(defn- close-context!
  [context]
  (when (and context (compare-and-set! (:closed? context) false true))
    (reset! (:active context) {})
    (reset! (:tools context) {})
    ((:close! context))))

(defn- capture-hang!
  "Save hang.json before the host stops a worker that did not answer. A guest
   error and Stop are planned stops and save nothing."
  [{:keys [peer ^Process process session]} reason]
  (worker/capture-hang-evidence!
    (str "babashka:" session)
    (.pid process)
    #(let [rpc (peer/rpc-snapshot peer)
           dir (doto (io/file (paths/ensure-log-date-dir!) (str "babashka-" (.pid process) "-" (util/now-ms)))
                 (.mkdirs))]
       (worker/write-hang-report! dir {:worker (str "babashka:" session)
                                       :runtime "babashka"
                                       :pid (.pid process)
                                       :reason reason
                                       :rpc rpc}))))

(defn- tool-name [sym] (extension/sym->py-name sym))

(defn- bind-tools!
  [{:keys [tools features catalog-rows environment] :as context} bindings removals]
  (if (= 2 (get @features "sdk"))
    (let [bound (into {} (keep (fn [{:keys [sym val] :as row}]
                                 (when (fn? val) [(tool-name sym) row]))) bindings)
          removed (map tool-name removals)
          current (swap! tools #(merge (apply dissoc % removed) bound))
          facts (guest/catalog (assoc context :environment (or (some-> environment :extension-sync deref :env)
                                                                environment))
                               :clojure current)
          facts (if (= 1 (get @features "protocol")) (mapv legacy/sdk-binding facts) facts)
          by-id (into {} (map (juxt #(get % "id") identity)) facts)
          before (into {} (map (juxt #(get % "id") identity)) @catalog-rows)
          stale (keep (fn [[id row]] (when (not= (get row "name") (get-in by-id [id "name"])) id)) before)
          changed (filterv #(not= % (get before (get % "id"))) facts)]
      (when (or (seq changed) (seq stale))
        (request! context "bind_tools" {"tools" changed "remove" (vec stale)} 5000))
      (reset! catalog-rows facts))
    (legacy/bind-tools! request! (assoc context :features @features) bindings removals)))

(defn- worker-features!
  [context]
  (try (request! context "install_runtime" nil 5000)
       (catch clojure.lang.ExceptionInfo e
         (when-not (= "Unknown worker operation." (ex-message e)) (throw e))
         ;; A session can keep its exact runtime package from before protocol 2.
         (let [{metadata "tool-metadata" :as features} (request! context "install-runtime" nil 5000)]
           (when-not (= 1 (get features "protocol")) (throw e))
           (cond-> (dissoc features "tool-metadata") metadata (assoc "tool_metadata" metadata))))))

(defn- start!
  [^File dir {:keys [environment bindings]}]
  (let [file
        #(.getCanonicalPath (io/file dir %))

        context
        {:session (str (:session-id environment))
         :environment environment
         :closed? (atom false)
         :active (atom {})
         :output (atom {})
         :tools (atom {})
         :language :clojure
         :features (atom nil)
         :mcp-bindings (atom {})
         :page-store (pages/new-store)
         :catalog-rows (atom nil)
         :lock (Object.)}

        policy
        (some-> (:jail-policy-fn environment)
                (apply []))

        exec
        (file (executable-name))

        entry
        (file "worker.clj")

        config
        (file "bb.edn")

        root
        (.getCanonicalPath dir)

        context
        (merge context
               (worker/start-runtime-peer! (some-> policy
                                                   (update :deny-write (fnil conj []) root))
                                           (workspace/workspace-root environment)
                                           [root]
                                           (fn [socket]
                                             [exec "--config" config "--classpath" root entry socket
                                              (:session context)])
                                           {"BABASHKA_CLASSPATH" ""}
                                           (with-meta (partial serve! context)
                                              {:receive-event! (partial receive-output! context)})))]

    (try (let [features (worker-features! context)
               bindings (map (fn [[sym val]] {:sym sym :val val}) bindings)]
           (when-not (and (string? (get features "version"))
                          (or (= 1 (get features "protocol"))
                              (= [2 2 "json"] (mapv features ["protocol" "sdk" "capture_codec"]))))
             (throw (ex-info "Babashka worker protocol does not match." {})))
           (reset! (:features context) features)
           (if (= 2 (get features "sdk"))
             (do (request! context "install_sdk" {"source" (guest-ui/clojure-source)} 5000)
                 (bind-tools! context bindings []))
             (legacy/install! request! (assoc context :features features) bindings))
           context)
         (catch Throwable t (close-context! context) (throw t)))))

(defn- eval-block!
  [environment source {:keys [timeout-ms tool-event-fn] admitted :runtime/context}]
  (let [{:keys [active output] :as context} (or admitted (runtime/context environment))
        sid (:session-id environment)
        token (:cancel-token environment)
        call (task/call-id)
        started (util/now-ms)
        limit (settings/clamp-eval-timeout-ms (or timeout-ms settings/*eval-timeout-ms*))
        {:keys [deadline park hold]} (settings/parkable-wall started limit)
        out (ByteArrayOutputStream.)
        stdout #(locking out (.toString out StandardCharsets/UTF_8))
        origin (assoc (select-keys extension/*op-hook-context* [:turn :iteration]) :block call)
        attachments (atom [])
        reinspections (atom [])
        invoke (binding [extension/*tool-event-sink* tool-event-fn
                         host/*task-origin* origin
                         host/*caller* [(str sid) call]
                         mpl-capture/*attachment-reader* (shim-attach/session-reader environment)
                         mpl-capture/*attachment-sink* attachments
                         mpl-capture/*attachment-reinspection-sink* reinspections
                         view/*task-view-home* (:task-view-home environment)
                         settings/*blocking-wall-park* park
                         settings/*blocking-wall-hold* hold]
                 (bound-fn [handler args]
                           (when (cancellation/cancelled? token)
                             (throw (ex-info "The Babashka block was cancelled." {})))
                           (apply handler args)))
        result #(hash-map :lru {} :duration-ms (- (util/now-ms) started)
                          :attachments (mpl-capture/drain attachments)
                          :reinspect-attachments (mpl-capture/drain-reinspections reinspections))]
    (swap! output assoc call out)
    (swap! active assoc call (with-meta invoke {:cancel-token token}))
    (try (let [block-context (when (= "json" (get @(:features context) "capture_codec"))
                                (guest/block-context (assoc context :environment environment)))
               reply (request! context "run_block" source limit call deadline block-context)]
           (cond-> (assoc (result) :stdout (get reply "stdout" (stdout)))
             (get reply "error") (assoc :error {:message (get-in reply ["error" "message"])})))
         (catch Exception e
           (let [timeout? (= :vis/python-worker-timeout (:type (ex-data e)))
                 awaited (task/awaited-ids sid call)]
             ;; A closed context is a planned stop: Stop or a replaced worker.
             (when-not @(:closed? context)
               (capture-hang! context (if timeout?
                                        "the block did not finish before its deadline"
                                        "its control plane stopped answering")))
             (close-context! context)
             (doseq [id awaited] (task/cancel! sid id :turn :interrupt))
             (cond-> (assoc (result) :stdout (stdout)
                            :error {:message (if timeout? "The Babashka block timed out."
                                                 (or (ex-message e) "The Babashka worker stopped."))})
               timeout? (assoc :timeout? true))))
         (finally (swap! active dissoc call)
                  (swap! output dissoc call)
                  (task/leave-block! sid call)
                  (task/take-detach-notices! sid call)))))

(defn- make-adapter
  []
  (let [installed (atom nil)
        format (atom state-format)]
    (reify
      runtime/ArtifactVariants
      (new-variant [_ _] (make-adapter))
      runtime/SessionRuntime
      (descriptor [_]
        {:id "babashka"
         :display-name "Babashka"
         :language "clojure"
         :version version
         :guest-protocol 2
         :tool-name "bb"
         :persistence "persistent"
         :available (some? @installed)})
      (install! [_ {:keys [archive]}]
        (locking installed
          (or @installed
              (let [dir (unpack! archive)]
                ;; Only the pinned protocol 1 worker uses the old checkpoint codec.
                (when-not (str/includes? (slurp (io/file dir "worker.clj")) "\"capture_codec\"")
                  (reset! format legacy-state-format))
                (reset! installed dir)))))
      (start! [_ request]
        (start! (or @installed (throw (ex-info "Babashka is not installed." {}))) request))
      (probe [_ environment]
        (if-let [{:keys [closed? process]} (runtime/context-if-built environment)]
          (and (not @closed?) (.isAlive ^Process process))
          (some? @installed)))
      (close! [adapter environment]
        (when-let [retired (:runtime/retired? environment)] (reset! retired true))
        (runtime/replace-worker! adapter environment))
      (bind-tools! [_ context bindings removals] (bind-tools! context bindings removals))
      (bind-data! [_ context name value]
        (request! context "bind_data" {"name" (str name) "value" (wire/->wire value)} 5000))
      (eval-block! [_ environment source options] (eval-block! environment source options))
      (cancel! [_ {:keys [session active] :as context} stop-awaited?]
        (let [awaited (when stop-awaited? (into #{} (mapcat #(task/awaited-ids session %)) (keys @active)))]
          (close-context! context)
          (doseq [id awaited] (task/cancel! session id :turn :interrupt))))
      (check-source [_ _ source]
        ;; Parsing and evaluation share a reader: a form can add an alias for the next form.
        (when (str/blank? source) "Give the Babashka block some source."))
      (format-source [_ source] source)
      (snapshot [_] @format)
      (capture [_ context]
        (let [{:strs [source values inventory omissions]} (request! context "capture" nil 5000)
              json? (= "json" (get @(:features context) "capture_codec"))]
          {:source source
           :source-file source-file
           :inventory inventory
           :omissions (if json? omissions (update-vals omissions #(if (= % "not-readable-edn") "not_serializable" %)))
           :values (update-vals values #(util/utf8 (if json? (wire/json-str %) %)))}))
      (restore! [_ context sid]
        (when-let [{:keys [source values]} (checkpoint/read-state sid @format source-file)]
          (let [json? (= "json" (get @(:features context) "capture_codec"))]
            (request! context
                      "restore"
                      {"source" source
                       "values" (update-vals values (fn [value]
                                                       (let [text (String. ^bytes value StandardCharsets/UTF_8)]
                                                         (if json? (json/read-json text) text))))}
                      5000))))
      (core-section [_ interactive?]
        (str "`bb`, your only tool, runs Babashka in a sandbox. Print the result with `println`. "
             "Define helpers with `defn` and data with `def`. Keep secrets out of output and files. "
             "For analysis or a preview, do not change files. For a bug, reproduce it first. "
             "After the last edit, run the affected tests and name the checks you could not run."
             (when interactive? "\nFor a long step, give the user a short progress note.")))
      (prompt-section [_ environment _]
        (extension/with-context {:env environment}
          (str "Use `(vis/tools)` to list tools and `(vis/apropos pattern)` to find them. "
               "Use `(vis/doc 'vis/grep)` for help or `(vis/contract 'vis/grep)` for the structured contract. "
               "Pass options in a keyword map, for example `(vis/show \"file.txt\" {:limit 3})`. "
               "`vis/session` and `vis/roots` give the current session and project paths. "
               "Use `vis/grep`, `vis/show` and `vis/ls` with `vis/next-page`, `vis/pages` and `vis/all`. "
               "`vis/edit` returns a preview of the lines it changed. "
               "Use `(vis/defs)` to list session helpers and `(vis/doc name)` for tool help, manual pages or skills. "
               "Files and images: `vis/attach`, `vis/attachments`, `vis/attachment`, `vis/read-attachment`, `vis/show-attachment`. "
               "Open an app with `(vis/attach (vis.ui/app title (vis.ui/button id label)))`. "
               "Wait for `vis.ui/changed`, then read `vis.ui/events`. Use `vis.ui/state`, `vis.ui/patch` and `vis.ui/close` to control it. "
               (when (shell/shell-enabled? environment)
                 "Use `vis/bash` to start commands, `vis/logs` to read output and `vis/send` to send input. ")
               "Use `vis/wait`, `vis/result`, `vis/snapshot` and `vis/cancel` with Task handles. "
               "Time limits are in milliseconds. `vis/wait-first` returns `:done` and `:pending` handles without stopping any. "
               (when (some #(= "foundation-mcp" (:ext/name %)) (some-> environment :active-extensions deref))
                 "MCP: `vis/mcp!`, `vis/mcp-call`, `vis/mcp-prompts` and `vis/mcp-prompt`. ")
               "Use `(vis/gather #(tool-one) #(tool-two))` for independent calls. "
               "When the user asks or a hint tells you to fold, use `(vis/fold_session scope gist)`. "
               (when (introspection/read-session-active? environment)
                 "Use `vis/read_session` to read session history. ")
               "Use built-in libraries. Do not fetch dependencies.")))
      (provider-tool [_]
        {:name "bb"
         :source-param "code"
         :description "Run a Clojure block in the Babashka session."
         :schema {:type "object"
                  :properties {"code" {:type "string" :description "Babashka source."}}
                  :required ["code"]
                  :additionalProperties false}}))))

(def adapter (make-adapter))
