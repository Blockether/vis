(ns com.blockether.vis.internal.runtime.babashka
  "Babashka guest, using the session worker jail and host-owned checkpoints."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.config.runtime-settings :as settings]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.foundation.editing.core :as editing]
            [com.blockether.vis.internal.foundation.shell :as shell]
            [com.blockether.vis.internal.python.worker :as worker]
            [com.blockether.vis.internal.python.worker-peer :as peer]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.task :as task]
            [com.blockether.vis.internal.util :as util]
            [com.blockether.vis.internal.workspace.core :as workspace])
  (:import [java.io File]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util.zip GZIPInputStream]
           [org.apache.commons.compress.archivers.tar TarArchiveEntry TarArchiveInputStream]))

(set! *warn-on-reflection* true)

(def version "1.12.214")

(def ^:private state-format
  {"runtime_id" "babashka" "format_id" "vis-babashka-edn" "format_version" 1})

(def ^:private source-file "helpers.clj")

(def ^:private installed (atom nil))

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
  [{:keys [peer session lock]} op code timeout & [call]]
  (locking lock
    (peer/request! peer
                   (cond-> {"op" op "session" session "code" code}
                     call
                     (assoc "call" call))
                   timeout)))

(defn- service
  [context message]
  (let [{:keys [session active tools]}
        context

        {:strs [call op tool payload] caller "session"}
        message

        handler
        (get @tools tool)]

    {"value"
     (wire/json-str
       (try (if-let [invoke (and (= "host-call" op) (= session caller) handler (get @active call))]
              (let [args (get (json/read-json payload) "args")]
                (when-not (vector? args) (throw (ex-info "Invalid guest tool arguments." {})))
                {"value" (wire/->wire (invoke handler args))})
              {"error" "The tool is not bound to this block."})
            (catch Throwable t {"error" (or (ex-message t) "The Vis tool failed.")})))}))

(defn- serve!
  [context connection message]
  (let [reply
        (service context message)

        id
        (get message "id")]

    (when (peer/claim-reply! connection id) (peer/send-line! connection (assoc reply "id" id)))))

(defn- close-context!
  [context]
  (when (and context (compare-and-set! (:closed? context) false true))
    (reset! (:active context) {})
    (reset! (:tools context) {})
    ((:close! context))))

(defn- run-shell
  [environment tools command opts]
  (let [start
        (get @tools "shell")

        _
        (when-not start (throw (ex-info "The shell tool is not available." {})))

        result
        (start command opts)

        {id "id" token "token"}
        (get result "__vis_shell_task__")

        sid
        (:session-id environment)]

    (if (and id token (task/owns-generation? sid id token))
      (loop []

        (let [{:keys [state value error snapshot]} (task/await! sid id {:timeout-ms 250})]
          (case state
            :running
            (recur)

            :done
            value

            :failed
            (throw (ex-info (str error) {}))

            :cancelled
            snapshot

            (throw (ex-info "The shell process stopped." {})))))
      result)))

(defn- shell-op
  [environment tools handle operation opts]
  (when-not (get @tools "shell") (throw (ex-info "The shell tool is not available." {})))
  (let [sid
        (:session-id environment)

        id
        (get-in handle ["__vis_shell_task__" "id"])

        token
        (get-in handle ["__vis_shell_task__" "token"])

        cap
        (when id (task/shell-capability sid id "tool"))]

    (when-not (and cap (= token (:token cap)))
      (throw (ex-info "The shell handle does not belong to this session." {})))
    (shell/sdk-task-op cap operation opts)))

(defn- tool-name [sym] (extension/sym->py-name sym))

(defn- bind-tools!
  [{:keys [tools] :as context} bindings removals]
  (let [bound
        (into {}
              (keep (fn [{:keys [sym val]}]
                      (when (fn? val) [(tool-name sym) val])))
              bindings)

        removed
        (vec (remove #(contains? bound %) (map tool-name removals)))]

    (swap! tools #(into (apply dissoc % removed) bound))
    (request! context "bind-tools" {"tools" (vec (keys bound)) "remove" removed} 5000)))

(defn- start!
  [{:keys [environment bindings]}]
  (let [^File dir
        (or @installed (throw (ex-info "Babashka is not installed." {})))

        file
        #(.getCanonicalPath (io/file dir %))

        context
        {:session (str (:session-id environment))
         :closed? (atom false)
         :active (atom {})
         :tools (atom {})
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
                                           (partial serve! context)))]

    (try (when-not (= {"protocol" 1 "version" version} (request! context "install-runtime" nil 5000))
           (throw (ex-info "Babashka worker protocol does not match." {})))
         (bind-tools! context
                      (map (fn [[sym val]]
                             {:sym sym :val val})
                           bindings)
                      [])
         (swap! (:tools context) assoc
           "ls" #(editing/list-directories environment {"paths" %})
           "run" #(run-shell environment (:tools context) %1 %2)
           "shell_op" #(shell-op environment (:tools context) %1 %2 %3))
         context
         (catch Throwable t (close-context! context) (throw t)))))

(defn- eval-block!
  [environment source {:keys [timeout-ms tool-event-fn]}]
  (let [{:keys [active] :as context}
        (runtime/context environment)

        call
        (task/call-id)

        started
        (util/now-ms)

        limit
        (settings/clamp-eval-timeout-ms (or timeout-ms settings/*eval-timeout-ms*))

        invoke
        (binding [extension/*tool-event-sink* tool-event-fn]
          (bound-fn [handler args]
                    (when (cancellation/cancelled? (:cancel-token environment))
                      (throw (ex-info "The Babashka block was cancelled." {})))
                    (apply handler args)))]

    (swap! active assoc call invoke)
    (try (let [reply (request! context "run-block" source limit call)]
           (cond-> {:stdout (get reply "stdout" "") :duration-ms (- (util/now-ms) started) :lru {}}
             (get reply "error")
             (assoc :error {:message (get-in reply ["error" "message"])})))
         (catch clojure.lang.ExceptionInfo e
           (if (= :vis/python-worker-timeout (:type (ex-data e)))
             (do (close-context! context)
                 {:timeout? true
                  :error {:message "The Babashka block timed out."}
                  :stdout ""
                  :duration-ms (- (util/now-ms) started)
                  :lru {}})
             (throw e)))
         (finally (swap! active dissoc call)))))

(def adapter
  (reify
    runtime/SessionRuntime
      (descriptor [_]
        {:id "babashka"
         :display-name "Babashka"
         :language "clojure"
         :version version
         :guest-protocol 1
         :tool-name "bb"
         :persistence "persistent"
         :available (some? @installed)})
      (install! [_ {:keys [archive]}] (reset! installed (unpack! archive)))
      (start! [_ request] (start! request))
      (probe [_ environment]
        (if-let [{:keys [closed? process]} (runtime/context-if-built environment)]
          (and (not @closed?) (.isAlive ^Process process))
          (some? @installed)))
      (close! [_ environment] (close-context! (runtime/context-if-built environment)))
      (bind-tools! [_ context bindings removals] (bind-tools! context bindings removals))
      (bind-data! [_ context name value]
        (request! context "bind-data" {"name" (str name) "value" (wire/->wire value)} 5000))
      (eval-block! [_ environment source options] (eval-block! environment source options))
      (cancel! [_ context _] (close-context! context))
      (check-source [_ _ source]
        ;; Parsing and evaluation share a reader: a form can add an alias for the next form.
        (when (str/blank? source) "Give the Babashka block some source."))
      (format-source [_ source] source)
      (snapshot [_] state-format)
      (capture [_ context]
        (let [{:strs [source values inventory omissions]} (request! context "capture" nil 5000)]
          {:source source
           :source-file source-file
           :inventory inventory
           :omissions omissions
           :values (update-vals values util/utf8)}))
      (restore! [_ context sid]
        (when-let [{:keys [source values]} (checkpoint/read-state sid state-format source-file)]
          (request! context
                    "restore"
                    {"source" source
                     "values" (update-vals values #(String. ^bytes % StandardCharsets/UTF_8))}
                    5000)))
      (core-section [_ interactive?]
        (str "`bb`, your only tool, runs Babashka in a sandbox. Print with `println`. "
             "Define helpers with `defn` and data with `def`. Keep secrets out of output and files."
             (when interactive? "\nFor a long step, give the user a short progress note.")))
      (prompt-section [_ _]
        "Call tools in the `vis` namespace: `(vis/show path)`, `(vis/edit path old new)`, `(vis/ls path)`, `(vis/grep spec)`, `(vis/run command)`. Use `(vis/apropos pattern)` to find tools. Use `council/run` when Council is enabled. Use built-in libraries; do not fetch dependencies.")
      (provider-tool [_]
        {:name "bb"
         :source-param "code"
         :description "Run a Clojure block in the Babashka session."
         :schema {:type "object"
                  :properties {"code" {:type "string" :description "Babashka source."}}
                  :required ["code"]
                  :additionalProperties false}})))
