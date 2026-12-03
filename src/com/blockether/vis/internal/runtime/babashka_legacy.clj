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
            [com.blockether.vis.internal.foundation.shell :as shell]
            [com.blockether.vis.internal.foundation.shim-attach :as shim-attach]
            [com.blockether.vis.internal.foundation.shim-ls :as shim-ls]
            [com.blockether.vis.internal.python.host :as host]
            [com.blockether.vis.internal.runtime.guest :as guest]
            [com.blockether.vis.internal.runtime.guest-docs :as guest-docs]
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

(defn wire-name
  "Use protocol 1's spelling only for a worker pinned to that protocol."
  [features wire-name]
  (if (= 1 (get features "protocol")) (str/replace wire-name "_" "-") wire-name))

(defn sdk-binding
  "Keep the protocol 1 SDK binding for the wait result."
  [row]
  (cond-> row
    (= "wait-first" (get row "id")) (assoc "local" false "keyword_result" true)))

(defn sdk-handler
  "Adapt startup context and wait for an SDK package pinned to protocol 1."
  [ctx tool]
  (case tool
    "guest.context" (fn [] (guest/block-context ctx))
    "wait-first" (fn [handles & args]
                   (update-vals (apply (guest/handler ctx tool) handles args) #(mapv handles %)))
    (guest/handler (assoc ctx :legacy-sdk? true) tool)))

(defn service
  "Serve a call from an old worker."
  [{:keys [session active tools environment features]} message]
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
       (try (if-let [invoke (and (= (wire-name @features "host_call") op) (= session caller) handler (get @active call))]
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
            (catch Throwable t (host/failure-reply t))))}))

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

(defn bind-tools!
  "Update the bindings of an old worker."
  [request! {:keys [tools features] :as context} bindings removals]
  (let [bound (into {} (keep (fn [{:keys [sym val] :as row}]
                               (when (fn? val) [(tool-name sym) row]))) bindings)
        removed (vec (remove #(contains? bound %) (map tool-name removals)))
        rows (into {} (map (juxt #(get % "id") identity)) (guest/catalog context :clojure bound))
        grep-tail (get-in (guest-docs/descriptor :clojure) ["overlays" "grep" "result_tail"])
        facts (mapv (fn [[id {:keys [sym]}]]
                      (cond-> (assoc (select-keys (get rows id) ["contract" "doc" "body"])
                                "id" id "name" (guest-name sym id))
                        (and (= "grep" id) grep-tail)
                        (update "doc" str/replace grep-tail "Use `(vis/all page 5)` to join their text.")))
                    bound)]
    (swap! tools #(into (apply dissoc % removed)
                        (map (fn [[id {:keys [val] :as row}]]
                               ;; bash already returns a process Task, not an extension job.
                               [id (if-let [spec (when-not (= "bash" id) (host/task-tool-spec row))]
                                     (vary-meta val assoc ::task-tool spec)
                                     val)]))
                        bound))
    (request! context "bind_tools"
              {"tools" (if (get features "tool_metadata") facts (mapv first bound))
               "remove" removed}
              5000)))


(defn install!
  "Install the initial bindings of an old worker."
  [request! context bindings]
  (bind-tools! request! context bindings []))
