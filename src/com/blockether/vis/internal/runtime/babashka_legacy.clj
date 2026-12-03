(ns com.blockether.vis.internal.runtime.babashka-legacy
  "Serve the old worker protocol. Remove this namespace when no supported release pins a package without the sdk feature."
  (:require [charred.api :as json]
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
            [com.blockether.vis.internal.foundation.shell :as shell]
            [com.blockether.vis.internal.foundation.shim-attach :as shim-attach]
            [com.blockether.vis.internal.foundation.shim-ls :as shim-ls]
            [com.blockether.vis.internal.python.host :as host]
            [com.blockether.vis.internal.task :as task]
            [com.blockether.vis.internal.workspace.core :as workspace]))

(set! *warn-on-reflection* true)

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

(defn service
  "Serve a call from an old worker."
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

(defn bind-tools!
  "Update the bindings of an old worker."
  [request! {:keys [tools features] :as context} bindings removals]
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


(defn install!
  "Install the initial bindings of an old worker."
  [request! {:keys [tools environment] :as context} bindings]
  (bind-tools! request! context bindings [])
  (swap! tools assoc "ls" #(editing/list-directories environment {"paths" %})))
