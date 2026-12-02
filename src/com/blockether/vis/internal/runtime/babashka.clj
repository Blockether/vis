(ns com.blockether.vis.internal.runtime.babashka
  "Babashka guest, using the session worker jail and host-owned checkpoints."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.view :as view-contract]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.config.runtime-settings :as settings]
            [com.blockether.vis.internal.context.loop :as ctx-loop]
            [com.blockether.vis.internal.context.renderer :as renderer]
            [com.blockether.vis.internal.docs.corpus :as corpus]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.foundation.editing.core :as editing]
            [com.blockether.vis.internal.foundation.introspection :as introspection]
            [com.blockether.vis.internal.foundation.mpl-capture :as mpl-capture]
            [com.blockether.vis.internal.foundation.shell :as shell]
            [com.blockether.vis.internal.foundation.shim-attach :as shim-attach]
            [com.blockether.vis.internal.foundation.shim-ls :as shim-ls]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.python.host :as host]
            [com.blockether.vis.internal.python.worker :as worker]
            [com.blockether.vis.internal.python.worker-peer :as peer]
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
  [{:keys [peer session lock]} op code timeout & [call deadline]]
  (locking lock
    (peer/request! peer
                   (cond-> {"op" op "session" session "code" code}
                     call
                     (assoc "call" call "stream_stdout" true)
                     deadline
                     (with-meta {:await-reply! #(settings/await-wall %1 deadline %2)}))
                   timeout)))

(def ^:private stdout-limit (* 64 1024))

(defn- receive-output!
  [{:keys [session output]} {:strs [event call data] caller "session"}]
  (when (and (= "block-stdout" event) (= session caller) (string? data) (<= (count data) 8192))
    (when-let [^ByteArrayOutputStream out (get @output call)]
      (when-let [^bytes chunk (try (.decode (Base64/getDecoder) ^String data)
                                   (catch IllegalArgumentException _ nil))]
        (locking out
          (.write out chunk 0 (min (alength chunk) (- stdout-limit (.size out)))))))))

(declare shell-op wait-first!)

(defn- mcp-names
  [environment servers]
  (when (seq servers)
    (let [mcp (some #(when (= "foundation-mcp" (:ext/name %)) %) (extension/registered-extensions))
          bindings (some-> (first (extension/ext-sandbox-shims mcp)) :shim/bindings)
          catalog! (when bindings (get (bindings) "__vis_mcp_catalog__"))]
      (when catalog!
        (binding [extension/*current-environment* environment]
          (into {}
                (keep (fn [[server row]]
                        (when (= "connected" (get row "status"))
                          (when-let [names (-> (catalog! (wire/json-str [server "tool" "names"]))
                                               json/read-json
                                               (get "names"))]
                            [server names]))))
                servers))))))

(defn- session-context
  [environment tools]
  (let [session (some-> (ctx-loop/session-snapshot environment) renderer/project-ctx)
        workspace (get session "workspace")
        expand (fn [path]
                 (if (or (= path "~") (str/starts-with? path "~/"))
                   (str (System/getProperty "user.home") (subs path 1))
                   path))]
    {"session" session
     "mcp_names" (when (get @tools "__vis_mcp_call__")
                   (mcp-names environment (get-in session ["env" "mcp" "servers"])))
     "roots" (into {"project_root_path" (expand (or (get workspace "root")
                                                    (workspace/workspace-root environment)
                                                    (System/getProperty "user.dir")))}
                   (keep (fn [{:strs [python_name cwd]}]
                           (when (and python_name cwd) [python_name (expand cwd)])))
                   (get workspace "filesystem_roots"))}))

(defn- list-rows
  [environment args]
  (let [shim (first (extension/ext-sandbox-shims shim-ls/vis-extension))
        list! (get ((:shim/bindings shim)) "__vis_list_directories__")]
    (binding [extension/*current-environment* environment]
      (json/read-json (list! (wire/json-str args))))))

(def ^:private artifact-doors
  (select-keys (shim-attach/attach-bridge-bindings)
               ["__vis_attachment_limit__" "__vis_record_attachment__" "__vis_record_attachment_reference__"
                "__vis_list_attachments__"
                "__vis_get_attachment__" "__vis_read_attachment__" "__vis_reinspect_attachment__"
                "__vis_live_app__" "__vis_live_app_changed__"]))

(defn- artifact-handler
  [environment tool]
  (when-let [door (get artifact-doors tool)]
    (fn [& args]
      (extension/with-context {:env environment}
        (if (contains? #{"__vis_live_app__" "__vis_live_app_changed__"} tool)
          (let [[envelope] args
                op (get envelope "op")]
            (when-not (if (= "__vis_live_app_changed__" tool)
                        (= "watch" op)
                        (contains? #{"open" "close" "patch" "events" "state"} op))
              (throw (ex-info "This app operation is not available in a Babashka block." {})))
            (settings/park-blocking-wall
              #(door (wire/json-str (cond-> envelope
                                     (= "open" op)
                                     (update "view" dissoc "session_id" "session-id"))))))
          (apply door args))))))

(defn- service
  [{:keys [session active tools environment]} message]
  (let [{:strs [call op tool payload] caller "session"}
        message

        environment
        (or (some-> environment :extension-sync deref :env) environment)

        handler
        (case tool
          "__bb_context" #(session-context environment tools)
          "__bb_view_rules" (fn [kind]
                              (let [defs (get (document/schema-document "view") "$defs")]
                                (case kind
                                  "picture" (get defs "picture")
                                  "media" (get defs "media")
                                  "component" (get defs "component")
                                  nil)))
          "__bb_picture_size" (fn [picture]
                                (let [{:keys [error] :as result}
                                      (view-contract/read-picture (wire/->engine picture))]
                                  (if error (throw (ex-info error {})) result)))
          "__bb_doc" (fn [target]
                       (extension/with-context {:env environment}
                         (let [wanted (corpus/normalize-name target)]
                           (some (fn [{:keys [kind name] :as entry}]
                                   (when (and (#{"doc" "skill"} kind)
                                              (= wanted (corpus/normalize-name name)))
                                     (corpus/entry-text entry)))
                                 (corpus/entries)))))
          "__bb_mcp_doc" (when (get @tools "__vis_mcp_call__")
                           (fn [target]
                             (binding [extension/*current-environment* environment]
                               (some-> (corpus/resolve-entry target) corpus/entry-text))))
          "__bb_ls" (partial list-rows environment)
          "ls" #(list-rows environment {"paths" %})
          "shell_op" (partial shell-op environment tools call)
          "__bb_wait_first" (partial wait-first! (:session-id environment) tools)
          (or (artifact-handler environment tool) (get @tools tool)))]

    {"value"
     (wire/json-str
       (try (if-let [invoke (and (= "host-call" op) (= session caller) handler (get @active call))]
              (let [{:strs [args kwargs]} (json/read-json payload)]
                (when-not (and (vector? args) (or (nil? kwargs) (map? kwargs)))
                  (throw (ex-info "Invalid guest tool arguments." {})))
                {"value" (wire/->wire (let [args (host/call-args args kwargs)]
                                    (if-let [spec (::task-tool (meta handler))]
                                      (invoke (fn [& args]
                                                {"__vis_host_task__"
                                                 (select-keys (host/start-guest-task! session tool handler args spec nil)
                                                              [:id :name :kind])})
                                              args)
                                      (invoke handler args))))})
              {"error" "The tool is not bound to this block."})
            (catch Throwable t {"error" (or (ex-message t) "The Vis tool failed.")})))}))

(defn- serve!
  [context connection message]
  (let [reply (service context message)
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

(defn- bash-capability!
  [sid tools {:strs [id token]}]
  (let [cap (when (and (string? id) (get @tools "bash")) (task/shell-capability sid id "tool"))]
    (when-not (and cap (= token (:token cap)))
      (throw (ex-info "The bash handle does not belong to this session." {})))
    cap))

(defn- guest-task-id!
  [sid handle]
  (let [id (get handle "id")
        guest (when (string? id) (task/guest-task sid id))]
    (when-not (and guest (not= :bash (:kind guest)))
      (throw (ex-info "The Task does not belong to this session." {})))
    id))

(defn- wait-first!
  [sid tools handles timeout-ms]
  (when-not (and (vector? handles) (or (nil? timeout-ms) (nat-int? timeout-ms)))
    (throw (ex-info "Give a list of Task handles and a time limit in milliseconds or nil." {})))
  (let [ids (mapv (fn [handle]
                    (if-let [bash (get handle "__vis_shell_task__")]
                      (:task-id (bash-capability! sid tools bash))
                      (guest-task-id! sid handle)))
                  handles)]
    (task/await-first! sid ids timeout-ms settings/*blocking-wall-park*)))

(defn- shell-op
  [environment tools call handle operation opts]
  (let [sid (:session-id environment)
        ;; A guest token records ownership but cannot park the wall between calls.
        await #(host/await-guest-task sid call % (assoc opts "read" true)
                                     {:park settings/*blocking-wall-park*})]
    (if-let [bash (get handle "__vis_shell_task__")]
      (let [cap (bash-capability! sid tools bash)]
        (if (= "await" operation)
          (await (:task-id cap))
          (shell/sdk-task-op cap operation opts)))
      (let [id (guest-task-id! sid handle)]
        (case operation
          "await" (await id)
          "snapshot" (let [{:keys [task record value]} (task/status sid id)]
                       (or record (cond-> {"state" (name (or (:state task) :missing))}
                                    value (assoc "value" value))))
          "cancel" (boolean (task/cancel! sid id :agent))
          (throw (ex-info "Unknown Task operation." {})))))))

(defn- tool-name [sym] (extension/sym->py-name sym))

(def ^:private surfaces
  #{"council" "gh" "clj" "py" "js" "music" "uplink" "spel"})

(defn- guest-name
  [sym id]
  (let [[surface member] (str/split id #"_" 2)]
    (cond (namespace sym) (str (namespace sym) "/" (tool-name (symbol (name sym))))
          (str/includes? id ".") (str/replace id #"\.(?=[^.]+$)" "/")
          (and member (surfaces surface)) (str surface "/" member)
          :else (str "vis/" id))))

(defn- builtin-docs
  []
  (into {}
        (for [ext (filter extension/ext-builtin? (extension/registered-extensions))
              entry (extension/ext-symbols ext)
              :let [sym (:ext.symbol/symbol entry)
                    id (tool-name (extension/sandbox-binding ext sym))]
              :when sym]
          [id {:doc (extension/symbol-doc-text entry)
               :signature (extension/symbol-signature entry)
               :contract (extension/symbol-contract entry id)
               :keys (extension/symbol-keys-line entry)
               :result (extension/symbol-result-line entry)}])))

(defn- tool-page
  [id name {:keys [doc signature keys result]}]
  (merge {:name name :text doc :call (when signature (str "(" name " …)"))
          :params keys :result result}
         (case id
           "grep"
           {:call "(vis/grep {:query q :paths [\"src\"] :context 1})"
            :text (str "Find a definition, a reference or a file. Search the whole repository or the named "
                       "files and directories. Use one options map. `:query` takes a string or a vector of "
                       "strings. The default is literal smart-case search with fuzzy file-name matches. "
                       "Set `:is_regex true` to search content only with a regular expression. "
                       "Use `:include` and `:exclude` to filter paths with globs. "
                       "Set `:context 0` for locations only or `:is_files_only true` for match counts by file. "
                       "Set `:limit` to cap a page. Only use `:offset` to continue the same query. "
                       "Set `:is_hidden true` to include hidden paths. Use `:is_ignored true` only for "
                       "ignored paths you need and restrict `:paths` to the relevant directory.")
            :result (str "Returns: A page of numbered hits, grouped by file. Print it with `(println page)`. "
                         "`(vis/next-page page)` gives the next page or nil. `(:next-offset page)` gives its "
                         "offset. Use `(vis/pages page 5)` to read at most five pages or `(vis/all page 5)` "
                         "to join their text.")}

           "bash"
           {:call "(vis/bash command {:cwd dir})"
            :text (str "Start a command and return a handle at once. Use Clojure for file and data work. "
                       "Use `(vis/wait sh 60000)` to wait without stopping a running command. "
                       "Use `(vis/result sh 60000)` for its final result, `(vis/snapshot sh)` for its current state, "
                       "or `(vis/logs sh {:lines 50})` for the last 50 log lines. To give input, use "
                       "`(vis/send sh {:text \"y\" :is_enter true})`. Stop it with `(vis/cancel sh)`.")
            :result "Returns: A shell Task handle. Its final result has string keys, including `exit` and `out`."}

           "fold_session"
           {:call "(vis/fold_session scope gist)"
            :text (str "Fold completed work into a gist. Copy the last completed scope from a tool result. "
                       "Preserve the user's requests, facts, paths, decisions and checks in the gist. "
                       "For example, `(println (vis/fold_session \"-t2/i3\" gist))` folds through turn 2, step 3.")
            :result "Returns: A receipt with the saved gist or a reason why the scope cannot fold."}

           "read_session"
           {:call "(vis/read_session id {:search \"words\"})"
            :text (str "Find a fact in one session. Pass each known word. Add `:view \"blocks\"` to search code "
                       "and output. Use `:turn N` to read one turn. With introspection off, only a child can use "
                       "this tool, and it must pass its parent ID from `(get-in vis/session [\"agent\" \"parent_id\"])`. "
                       "With introspection on, omit the ID to read the current session.")
            :result (str "Returns: A map with string keys `session`, `session_id`, `view` and the selected data. "
                         "Search results include line text and its location. For a block, use `:view \"blocks\"` "
                         "with `:turn`, `:iteration` and `:block`. Positions start at 1. `:offset` and `:limit` "
                         "page search results or text slices. Other `:view` values are \"index\", \"usage\", "
                         "\"diagnosis\", \"council\", \"events\" and \"full\".")}

           "council.run"
           {:call "(council/run [{:task \"Check the affected tests\" :role \"verify\"}])"
            :text (str "Start tasks in input order. Only a leader can start children. Children share the checkout. "
                       "Give each child the facts, paths and completion criteria. The `:role` is \"research\", "
                       "\"implement\" or \"verify\". For an independent check, start a verifier early. Check each "
                       "reported failure. Fix a failed dependency before you retry blocked work.\n\n"
                       "A task is a string or a map with `:task` and optional `:title`, `:role`, `:model`, "
                       "`:provider`, `:iteration_budget`, `:files`, `:after` and `:child`. Set `:model` and "
                       "`:provider` together. In `:after`, use a handle, child ID or session ID. In `:files`, "
                       "`:write`, `:read_only` and `:deny` are lists of paths or globs.\n\n"
                       "Use `(vis/result child)` for the final record and `(vis/snapshot child)` for the current "
                       "record. Answer any open request before waiting again. `status` gives the task state; "
                       "`outcome` gives the verifier's verdict, even when the state is completed. "
                       "Use `(vis/wait-first (conj children watch))` with a `watch` from `(council/changed)` "
                       "to wait for an open request or a child. Use `(vis/cancel child)` to stop that attempt.\n\n"
                       "For follow-up work, use `(council/run [{:child child :task \"Fix X\"}])`. Add `:files` "
                       "only to change the grant for this attempt. If the budget ran out, read the answer and "
                       "use `council/extend` before you start another attempt.")}
           nil)))

(defn- bind-tools!
  [{:keys [tools features] :as context} bindings removals]
  (let [bound (into {} (keep (fn [{:keys [sym val] :as row}]
                               (when (fn? val) [(tool-name sym) row]))) bindings)
        builtins (when (seq bound) (builtin-docs))
        removed (vec (remove #(contains? bound %) (map tool-name removals)))
        facts (mapv (fn [[id {:keys [sym] :as row}]]
                      (let [{:keys [doc signature contract keys result]} (merge (get builtins id) row)
                            name (guest-name sym id)
                            entry (tool-page id name {:doc doc :signature signature :keys keys :result result})]
                          {"id" id "name" name "contract" contract
                           "doc" (when (some identity ((juxt :text :call :params :result) entry))
                                   (corpus/entry-text entry "callable"))
                           "body" (corpus/body-text (:text entry))}))
                    bound)]
    (swap! tools #(into (apply dissoc % removed)
                        (map (fn [[id {:keys [val] :as row}]]
                               ;; bash already returns a process Task, not an extension job.
                               [id (if-let [spec (when-not (= "bash" id) (host/task-tool-spec row))]
                                     (vary-meta val assoc ::task-tool spec)
                                     val)]))
                        bound))
    (request! context "bind-tools"
              {"tools" (if (get features "tool-metadata") facts (mapv first bound))
               "remove" removed}
              5000)))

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

    (try (let [features (request! context "install-runtime" nil 5000)
               context (assoc context :features features)]
           (when-not (and (= 1 (get features "protocol"))
                          (string? (get features "version")))
             (throw (ex-info "Babashka worker protocol does not match." {})))
           (bind-tools! context (map (fn [[sym val]] {:sym sym :val val}) bindings) [])
           (swap! (:tools context) assoc "ls" #(editing/list-directories environment {"paths" %}))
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
    (swap! active assoc call invoke)
    (try (let [reply (request! context "run-block" source limit call deadline)]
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
  (let [installed (atom nil)]
    (reify
      runtime/ArtifactVariants
      (new-variant [_ _] (make-adapter))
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
      (install! [_ {:keys [archive]}]
        (locking installed (or @installed (reset! installed (unpack! archive)))))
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
        (request! context "bind-data" {"name" (str name) "value" (wire/->wire value)} 5000))
      (eval-block! [_ environment source options] (eval-block! environment source options))
      (cancel! [_ {:keys [session active] :as context} stop-awaited?]
        (let [awaited (when stop-awaited? (into #{} (mapcat #(task/awaited-ids session %)) (keys @active)))]
          (close-context! context)
          (doseq [id awaited] (task/cancel! session id :turn :interrupt))))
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
