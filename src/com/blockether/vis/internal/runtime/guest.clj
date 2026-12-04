(ns com.blockether.vis.internal.runtime.guest
  "The catalog and RPC operations shared by guest languages."
  (:require [charred.api :as json]
            [clojure.set :as set]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.config.runtime-settings :as settings]
            [com.blockether.vis.internal.context.loop :as ctx-loop]
            [com.blockether.vis.internal.context.renderer :as renderer]
            [com.blockether.vis.internal.docs.corpus :as corpus]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.foundation.editing.core :as editing]
            [com.blockether.vis.internal.foundation.mcp.core :as mcp]
            [com.blockether.vis.internal.foundation.shell :as shell]
            [com.blockether.vis.internal.foundation.shim-attach :as attach]
            [com.blockether.vis.internal.foundation.shim-ls :as ls]
            [com.blockether.vis.internal.python.host :as host]
            [com.blockether.vis.internal.runtime.guest-access :as access]
            [com.blockether.vis.internal.runtime.guest-docs :as guest-docs]
            [com.blockether.vis.internal.runtime.guest-file :as guest-file]
            [com.blockether.vis.internal.runtime.guest-pages :as pages]
            [com.blockether.vis.internal.runtime.guest-render :as render]
            [com.blockether.vis.internal.runtime.guest-ui :as ui]
            [com.blockether.vis.internal.runtime.guest-wait :as guest-wait]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.task :as task]
            [com.blockether.vis.internal.workspace.core :as workspace])
  (:import [java.nio.channels Channels SeekableByteChannel]
           [java.util Base64]))

(set! *warn-on-reflection* true)

(defn- fail! [text] (throw (ex-info text {})))

(defn- base64 [^bytes data] (.encodeToString (Base64/getEncoder) data))

(defn- unbase64 ^bytes [^String data] (.decode (Base64/getDecoder) data))

(defn- decode-bytes
  [value]
  (cond (and (map? value) (= 1 (count value)) (string? (get value "__vis_bytes__")))
        (unbase64 (get value "__vis_bytes__"))
        (map? value) (update-vals value decode-bytes)
        (vector? value) (mapv decode-bytes value)
        :else value))

(defn- encode-bytes
  [value]
  (cond (bytes? value) {"__vis_bytes__" (base64 value)}
        (map? value) (update-vals value encode-bytes)
        (sequential? value) (mapv encode-bytes value)
        :else value))

(defn- option-key [k] (if (string? k) (str/replace k "-" "_") k))

(defn- options [opts] (update-keys (or opts {}) option-key))

(defn- expand
  [path]
  (if (and (string? path) (or (= path "~") (str/starts-with? path "~/")))
    (str (System/getProperty "user.home") (subs path 1))
    path))

(defn- bound-row [{:keys [tools]} id] (when tools (get @tools id)))

(defn- bound-call
  [{:keys [session] :as ctx} id args]
  (let [{:keys [val] :as row} (bound-row ctx id)]
    (when-not val (fail! "The tool is not bound to this block."))
    ;; The shell door already returns its process handle.
    (if-let [spec (when-not (= "bash" id) (host/task-tool-spec row))]
      {"__vis_host_task__" (select-keys (host/start-guest-task! session id val args spec nil)
                                        [:id :name :kind])}
      (apply val args))))

(defn- ls-page
  [{:keys [environment]} & [paths opts]]
  (let [reply (ls/ls-reply! environment paths (options opts))]
    (if-let [message (get-in reply ["error" "message"])]
      (fail! message)
      reply)))

(defn- grep-page
  [{:keys [python-tool] :as ctx} spec & [opts]]
  (let [spec (options spec)
        opts (options opts)
        search (if python-tool
                 #(python-tool "grep" [%])
                 #(binding [access/*scoped-search?* true]
                    (extension/with-context {:env (:environment ctx)}
                      (bound-call ctx "grep" [%]))))]
    (if (contains? opts "max_pages")
      (render/grep-window search spec opts)
      (render/grep-reply (search spec) spec))))

(defn- bash-capability!
  [{:keys [session] :as ctx} {:strs [id token]}]
  (let [cap (when (and (string? id) (bound-row ctx "bash"))
              (task/shell-capability session id "tool"))]
    (when-not (and cap (= token (:token cap)))
      (fail! "The bash handle does not belong to this session."))
    cap))

(defn- task-id!
  [{:keys [session] :as ctx} handle]
  (if-let [bash (get handle "__vis_shell_task__")]
    (:task-id (bash-capability! ctx bash))
    (let [ref (get handle "__vis_handle__")
          id (if ref (when (= "task" (get ref "kind")) (get ref "id")) (get handle "id"))
          guest (when (string? id) (task/guest-task session id))]
      (when-not (and guest (not= :bash (:kind guest)))
        (fail! "The Task does not belong to this session."))
      id)))

(defn- task-op
  [{:keys [session] :as ctx} operation handle opts]
  (if-let [bash (get handle "__vis_shell_task__")]
    (shell/sdk-task-op (bash-capability! ctx bash) operation opts)
    (let [id (task-id! ctx handle)]
      (case operation
        "snapshot"
        (let [{:keys [task record value]} (task/status session id)]
          (or record
              (cond-> {"state" (name (or (:state task) :missing))}
                value
                (assoc "value" value))))

        "cancel"
        (task/cancel! session id :agent)

        (fail! "Unknown Task operation.")))))

(defn- log-page
  [result handle opts]
  (assoc-in (render/logs-reply result handle opts)
    ["__vis_page__" "data" "out"] (get result "out")))

(defn- logs
  [{:keys [python-tool] :as ctx} handle & [opts]]
  (let [opts (options opts)]
    (if python-tool
      (let [read-logs #(wire/->wire (python-tool "_bash_logs" [(assoc %2 "id" %1)]))]
        (if (contains? opts "max_pages")
          (render/logs-window read-logs handle opts)
          (log-page (read-logs handle opts) handle opts)))
      (let [result (task-op ctx "logs" handle opts)]
        (if (contains? opts "max_pages") (get result "out") (log-page result handle opts))))))

(defn python-page-result
  "Wrap the first result of a paged Python tool. Other invocation forms keep their result."
  [tool args value]
  (let [[spec] args]
    (if (and (= 1 (count args)) (map? spec))
      (case tool
        "grep" (if (string? value) (render/grep-reply value spec) value)
        "_bash_logs" (let [result (wire/->wire value)]
                       (if (and (map? result) (contains? result "out") (not (contains? spec "max_pages")))
                         (log-page result (get spec "id") (dissoc spec "id"))
                         value))
        value)
      value)))

(defn- validate-timeout!
  [millis]
  (when-not (or (nil? millis) (nat-int? millis))
    (fail! "Give a time limit in milliseconds or nil.")))

(defn- remaining-ms
  [^long started millis]
  (if (some? millis) (max 0 (- (long millis) (quot (- (System/nanoTime) started) 1000000))) 250))

(defn- check-cancel!
  [{:keys [cancel-token closed?]}]
  (when (or (cancellation/cancelled? cancel-token)
            (some-> closed?
                    deref))
    (fail! "The block was cancelled.")))

(defn- wait-task
  [{:keys [session call] :as ctx} handle & [millis]]
  (validate-timeout! millis)
  (let [id
        (task-id! ctx handle)

        started
        (System/nanoTime)

        opts
        {:block call :token [call (Object.)] :park settings/*blocking-wall-park*}]

    ;; Poll on the host. A Stop can end the wait even after the guest disconnects.
    (try (loop []

           (check-cancel! ctx)
           (let [left
                 (remaining-ms started millis)

                 result
                 (task/await! session id (assoc opts :timeout-ms (min 250 left)))]

             (if (and (= :running (:state result)) (pos? left))
               (recur)
               (host/task-reply (or result {:state :missing})))))
         (finally (task/await! session id (assoc opts :leave? true))))))

(defn- task-result
  [ctx handle & [millis]]
  (let [{:strs [state value error]} (wait-task ctx handle millis)]
    (case state
      "done"
      value

      "detached"
      (task-op ctx "snapshot" handle {})

      (fail! (or error (str "Task state: " state))))))

(def ^:private artifact-doors (attach/attach-bridge-bindings))

(defn- artifact-tag [door] (:ext.symbol/tag (meta (get artifact-doors door))))

(defn- artifact
  [{:keys [environment]} tool & args]
  (extension/with-context {:env environment} (apply (get artifact-doors tool) args)))

(defn- attachment-row [row] (options row))

(defn- app-request
  [ctx op request]
  (let [request
        (walk/postwalk #(if (map? %) (options %) %) request)

        request
        (cond-> (assoc request "op" op)
          (= "open" op)
          (update "view" dissoc "session_id"))

        door
        (if (= "watch" op) "__vis_live_app_changed__" "__vis_live_app__")

        result
        (settings/park-blocking-wall #(json/read-json (artifact ctx door (wire/json-str request))))]

    (if (= "watch" op) {"__vis_host_task__" result} result)))

(defn- app-op
  [ctx op app & [opts]]
  (let [id
        (if (map? app) (get app "view_id") app)

        defaults
        (cond-> {}
          (#{"events" "watch"} op)
          (assoc "after" (get app "events_cursor" 0))

          (= "events" op)
          (assoc "public_only" true)

          (= "watch" op)
          (assoc "after_seq" (get-in app ["view" "seq"] 0)))]

    (when-not (and (string? id) (seq id)) (fail! "Give an app handle or view id."))
    (app-request ctx op (assoc (merge defaults (options opts)) "view_id" id))))

(defn- project-root [{:keys [environment]} session]
  (expand (or (get-in session ["workspace" "root"])
              (workspace/workspace-root environment)
              (System/getProperty "user.dir"))))

(defn- show-file
  [{:keys [environment]} source & [start end opts :as args]]
  (let [range-map? (and (= 1 (count args)) (map? start))
        opts (options (if range-map? start opts))
        start (cond range-map? (get opts "start" 1)
                    (seq args) start
                    :else 1)
        end (if range-map? (get opts "end") end)]
    (guest-file/show! environment source start end opts)))

(defn- edit-file
  [{:keys [environment]} source old & [new]]
  (guest-file/edit! environment source old new))

(defn- file-reply [invoke]
  (fn [& args]
    (try (apply invoke args)
         (catch clojure.lang.ExceptionInfo e
           (let [{:keys [file/error-type file/argument-error]} (ex-data e)]
             (cond error-type {"__vis_file_error__" {"kind" error-type "message" (ex-message e)}}
                   argument-error {"__vis_edit_error__" argument-error}
                   :else (throw e)))))))

(defn- attach-source
  [{:keys [environment] :as ctx} source & [opts]]
  (let [opts (attach/validate-attach-options opts (some? source))
        source (or source (get opts "source"))
        opts (dissoc opts "source")
        {:strs [path data] :as source} (cond (bytes? source) {"data" source}
                                            (string? source) {"path" source}
                                            :else source)]
    (cond (or path (bytes? data))
          (extension/with-context
            {:env environment}
            (let [reply (attach/attach-source source opts)]
              (cond-> reply
                (= "model" (get opts "audience")) (assoc "__vis_print__" nil))))
          :else (do (when (seq opts)
                      (fail! "attach: an app takes no filename, kind, media_type, label or audience."))
                    (if-let [id (get (options source) "view_id")]
                      (app-op ctx "state" id)
                      (app-request ctx "open" {"view" source}))))))

(defn- attachments
  [{:keys [environment]} & [filename]]
  (extension/with-context {:env environment}
    (wire/->wire (attach/list-attachment-rows (when filename filename)))))

(defn- artifact-read
  [ctx op target & [version]]
  (let [target (if (map? target) (or (get target "id") (get target "filename") "") target)]
    (case op
      :get
      (attachment-row (json/read-json (artifact ctx "__vis_get_attachment__" target version)))

      :read
      (unbase64 (artifact ctx "__vis_read_attachment__" target version))

      :show
      (zipmap ["id" "filename" "media_type" "size"]
              (artifact ctx "__vis_reinspect_attachment__" target version)))))

(defn- snapshot
  [{:keys [environment]}]
  (some-> (ctx-loop/session-snapshot environment)
          renderer/project-ctx))

(defn- mcp-servers [ctx] (get-in (snapshot ctx) ["env" "mcp" "servers"]))

(defn- mcp-server
  [ctx server]
  (let [servers (mcp-servers ctx)]
    (or (find servers server)
        (some (fn [[id row]]
                (when (= server (get row "python_name")) [id row]))
              servers)
        (fail! "The MCP server is not available."))))

(defn- extensions
  [{:keys [environment]}]
  (or (some-> environment
              :extensions
              deref
              seq)
      (extension/registered-extensions)))

(defn- mcp-rows
  [ctx id alias schemas]
  (when (bound-row ctx "__vis_mcp_call__")
    (extension/with-context
      {:env (:environment ctx)}
      (let [{:strs [naming]} (guest-docs/descriptor (:language ctx))
            schema-by-name (into {} (map (juxt #(get % "name") identity)) schemas)]
        (into {}
              (map (fn [[member exact]]
                     (let [name (guest-docs/qualified-name naming alias member)
                           {:strs [description input_schema]} (get schema-by-name exact)
                           binding-id (str alias "." member)]
                       [binding-id
                        {"id" binding-id
                         "name" name
                         "local" false
                         "body" description
                         "doc" (when description
                                 (str description "\n\nInput schema: " (wire/json-str input_schema)))
                         "contract" input_schema
                         "prefix" ["mcp_call" id exact]}])))
              (get (mcp/guest-catalog id "tool") "attributes"))))))

(defn- bind-reply
  [value tools remove]
  {"__vis_bind__" {"tools" (vec tools) "remove" (vec remove)} "value" value})

(defn- mcp-bind
  [ctx server]
  (let [[id {alias "python_name"}] (mcp-server ctx server)]
    (when-not alias (fail! "The MCP server has no guest namespace."))
    (let [task (bound-call ctx "__vis_mcp_call__" [id])
          tools (get (task-result ctx (wire/->wire (get task "__vis_host_task__"))) "tools")
          rows (mcp-rows ctx id alias tools)]

      (when-let [bindings (:mcp-bindings ctx)]
        (swap! bindings merge rows))
      (bind-reply (mapv #(get % "name") tools) (vals rows) []))))

(defn- mcp-call
  [ctx server tool & [args kwargs :as supplied]]
  (when (or (> (count supplied) 2)
            (and (some? args) (not (map? args)))
            (and (some? kwargs) (not (map? kwargs))))
    (fail! "Give one MCP arguments map and named arguments."))
  (bound-call ctx "__vis_mcp_call__" [(first (mcp-server ctx server)) tool (merge {} args kwargs)]))

(defn- mcp-prompts [ctx server & [opts]] (mcp-call ctx server "prompts/list" opts))

(defn- mcp-prompt
  [ctx server prompt & [args]]
  (mcp-call ctx
            server
            "prompts/get"
            (cond-> {"name" prompt}
              (seq args)
              (assoc "arguments" args))))

(defn block-context
  "Return the facts and binding changes needed to start a block."
  [{:keys [mcp-bindings] :as ctx}]
  (let [session
        (snapshot ctx)

        workspace
        (get session "workspace")

        roots
        (into {"project_root_path" (project-root ctx session)}
              (keep (fn [{:strs [python_name cwd]}]
                      (when (and python_name cwd) [python_name (expand cwd)])))
              (get workspace "filesystem_roots"))

        value
        {"session" session "roots" roots "typed_handles" true}]

    (if mcp-bindings
      (let [rows
            (into {}
                  (mapcat (fn [[server row]]
                            (when (and (= "connected" (get row "status"))
                                       (seq (get row "python_name")))
                              (mcp-rows ctx server (get row "python_name") nil))))
                  (get-in session ["env" "mcp" "servers"]))

            [before after]
            (swap-vals! mcp-bindings
                        (fn [previous]
                          (into {}
                                (map (fn [[id row]]
                                       (let [old (get previous id)]
                                         [id
                                          (if (= (get row "prefix") (get old "prefix")) old row)])))
                                rows)))]

        (bind-reply value
                    (keep (fn [[id row]]
                            (when (not= row (get before id)) row))
                          after)
                    (remove #(contains? after %) (keys before))))
      value)))

(declare list-tools find-tools tool-doc tool-contract page-call)

(def ^:private grep-window-default 10)

(defn- verb
  [id tag call description & {:keys [dispatch-id handler internal local params result options]}]
  (merge {:guest/id id
          :guest/dispatch-id (or dispatch-id id)
          :guest/internal? (boolean internal)
          :guest/local? (boolean local)
          :guest/handler handler
          :ext.symbol/fn (or handler identity)
          :ext.symbol/tag tag
          :ext.symbol/description description
          :ext.symbol/result result
          :ext.symbol/params params}
         (if (vector? call) {:ext.symbol/arglists call} {:ext.symbol/call call})
         options))

(defn- documented-verb [id tag invoke & [options]]
  (merge (guest-docs/shim-verbs id)
         {:guest/handler invoke :ext.symbol/fn invoke :ext.symbol/tag tag}
         options))

(defn- read-media-path!
  [environment path limit probe?]
  (access/with-regular-file
    environment path "file-read"
    (fn [{:keys [^SeekableByteChannel channel verify!]}]
      (let [data (.readNBytes (Channels/newInputStream channel) (int (if probe? limit (inc limit))))]
        (verify!)
        data))))

(def verbs
  "Declarations for the guest operations that are not extension symbols."
  [(verb "guest_media"
         :observation {:pos ["rule" "request"]}
         "Read media fields."
         :internal true
         :handler (fn [{:keys [environment]} rule request]
                    (ui/media-reply rule (options request) (partial read-media-path! environment))))
   (verb "__vis_page_call__"
         :observation {:pos ["request"]}
         "Read the next page, a list of pages, or one text window."
         :internal true
         :handler (file-reply #'page-call))
   (verb "tools"
         :observation {:pos []}
         "List the public tool names."
         :handler #'list-tools)
   (verb "apropos"
         :observation {:opt-pos ["pattern"]}
         "Find tools by name or opening description."
         :handler #'find-tools)
   (verb "doc"
         :observation {:opt-pos ["target"]}
         "Read tool help, a manual page or a skill by name."
         :handler #'tool-doc)
   (verb "contract"
         :observation {:pos ["target"]}
         "Read the tool's callable contract."
         :handler #'tool-contract)
   (documented-verb "show" :observation (file-reply show-file) {:guest/window-default nil})
   (documented-verb "edit" :mutation (file-reply edit-file))
   (verb
     "gather"
     :mutation '[[] [thunk & thunks]]
     "Run independent zero-argument functions at the same time. Return their results in input order."
     :local true)
   (verb "next_page"
         :observation {:pos ["page"]}
         "Read the next page, or return nil."
         :local true)
   (verb "pages"
         :observation {:pos ["page"] :opt-pos ["max_pages"]}
         "Read pages in order."
         :local true)
   (verb "all"
         :observation {:pos ["page"] :opt-pos ["max_pages"]}
         (str "Read one text window from this page. By default, grep reads up to "
              grep-window-default " pages and other tools read to the end. "
              "Give a positive count to set the limit or nil to read to the end.")
         :local true)
   (verb "defs"
         :observation {:opt-pos ["target"]}
         "List the session helpers and values, or read the entry for one name."
         :local true)
   (documented-verb "ls" (:ext.symbol/tag ls/listing-symbol) ls-page {:guest/window-default nil})
   (verb "grep"
         (:ext.symbol/tag editing/grep-symbol) {:pos ["spec"]}
         "Search the workspace with one options map."
         :handler grep-page
         :options {:guest/window-default grep-window-default}
         :result "A page of numbered hits, grouped by file.")
   (verb "snapshot"
         :observation {:pos ["handle"]}
         "Read the current state of a Task."
         :handler #(task-op %1 "snapshot" %2 {}))
   (verb "cancel"
         :mutation {:pos ["handle"]}
         "Request that a Task stop."
         :handler #(task-op %1 "cancel" %2 {}))
   (verb "send"
         :mutation {:pos ["handle" "options"]}
         "Send input to a shell Task."
         :handler #(task-op %1 "send" %2 (options %3)))
   (verb "logs"
         :observation {:pos ["handle"] :opt-pos ["options"]}
         "Read one shell log page."
         :handler logs
         :options {:guest/window-default nil})
   (verb "wait"
         :observation {:pos ["handle"] :opt-pos ["millis"]}
         "Wait for a Task without stopping it."
         :handler wait-task)
   (verb "result"
         :observation {:pos ["handle"] :opt-pos ["millis"]}
         "Wait for a Task and return its value."
         :handler task-result)
   (verb "wait_first"
         :observation {:pos ["handles"] :opt-pos ["millis"]}
         "Wait for any Task to finish. Do not stop pending Tasks."
         :local true
         :handler guest-wait/wait-first
         :result "The done and pending handles.")
   (documented-verb "attach" (artifact-tag "__vis_attach_page__") attach-source)
   (documented-verb "attachments" (artifact-tag "__vis_list_attachments__") attachments)
   (documented-verb "attachment" (artifact-tag "__vis_get_attachment__") #(apply artifact-read %1 :get %&))
   (documented-verb "read_attachment" (artifact-tag "__vis_read_attachment__") #(apply artifact-read %1 :read %&))
   (documented-verb "show_attachment" (artifact-tag "__vis_reinspect_attachment__") #(apply artifact-read %1 :show %&))
   (verb "mcp_bind"
         :mutation {:pos ["server"]}
         "Discover and bind the tools of an MCP server."
         :handler mcp-bind)
   (verb "mcp_call"
         :external {:pos ["server" "tool"] :opt-pos ["args"]}
         "Start an MCP tool call."
         :handler mcp-call)
   (verb "mcp_prompts"
         :observation {:pos ["server"] :opt-pos ["options"]}
         "Start a Task that lists a server's prompts."
         :handler mcp-prompts)
   (verb "mcp_prompt"
         :external {:pos ["server" "prompt"] :opt-pos ["args"]}
         "Start a Task that reads one server prompt."
         :handler mcp-prompt)
   (verb "ui.state"
         :observation {:pos ["app"]}
         "Read the current state of an app."
         :dispatch-id "__vis_ui_state__"
         :handler #(app-op %1 "state" %2))
   (verb "ui.events"
         :observation {:pos ["app"] :opt-pos ["options"]}
         "Read app events. Pass :after to read new events only."
         :dispatch-id "__vis_ui_events__"
         :handler #(apply app-op %1 "events" %&))
   (verb "ui.changed"
         (artifact-tag "__vis_live_app_changed__") {:pos ["app"] :opt-pos ["options"]}
         "Return a Task that is ready when the app changes or closes."
         :dispatch-id "__vis_ui_changed__"
         :handler #(apply app-op %1 "watch" %&))
   (verb "ui.patch"
         (artifact-tag "__vis_live_app__") {:pos ["app" "patch"]}
         "Apply operations from the live view contract."
         :dispatch-id "__vis_ui_patch__"
         :handler #(app-op %1 "patch" %2 {"patch" %3}))
   (verb "ui.close"
         (artifact-tag "__vis_live_app__") {:pos ["app"] :opt-pos ["ending"]}
         "Close an app and return its final result."
         :dispatch-id "__vis_ui_close__"
         :handler (fn [ctx app & [ending]]
                    (app-op ctx "close" app {"ending" (or ending {})})))])

(def ^:private dispatch-aliases
  ;; Older Babashka bindings can still send the dotted ID.
  (into {}
        (keep (fn [{:guest/keys [id dispatch-id]}]
                (when (and dispatch-id (not= id dispatch-id)) [id dispatch-id])))
        verbs))

(def ^:private legacy-dispatch-ids (set/map-invert dispatch-aliases))

(defn- builder-entry
  [{:strs [name doc fields options primary primary_arg]}]
  (let [required
        (into [(symbol (or primary_arg primary "id"))]
              (comp (take-while #(not (get % "optional")))
                    (mapcat #(cond-> [] (get % "rest") (conj '&) true (conj
                                                                        (symbol
                                                                          (or (get % "arg")
                                                                              (get % "field")))))))
              fields)

        optional
        (some->> fields
                 (filter #(get % "optional"))
                 seq
                 (mapv #(symbol (or (get % "arg") (get % "field")))))

        arglists
        (cond-> [required]
          (seq optional)
          (conj (into required optional))

          (and options (not (some #{'&} required)))
          (conj (conj (into required optional) 'opts)))]

    (verb name :observation arglists doc :local true)))

(def ^:private declarations
  (delay (into verbs
               (concat [(verb "vis.ui.node"
                              :observation {:pos ["type" "id"] :opt-pos ["options"]}
                              "Build a node from a type, id and options."
                              :local true)
                        (verb "vis.ui.limit.bound"
                              :observation {:pos ["node_type" "field"]}
                              "Read the bound of a node field."
                              :local true)
                        (verb "vis.ui.limit.fit"
                              :observation {:pos ["items" "node_type" "field"]}
                              "Return the kept items and the number left."
                              :local true)]
                       (map builder-entry (ui/builders))))))

(defn- registry
  [ctx]
  (into {}
        (for [ext
              (extensions ctx)

              entry
              (extension/ext-symbols ext)

              :let [sym
                    (:ext.symbol/symbol entry)

                    binding
                    (extension/sandbox-binding ext sym)]
              :when binding]

          [(extension/sym->py-name binding) {:ext ext :entry entry :binding binding}])))

(defn- wire-member
  [{:strs [id_separator qualified_wire_separator wire_namespace_replacements wire_predicate_prefix]}
   namespace binding id]
  (let [wire-namespace (reduce-kv str/replace namespace (or wire_namespace_replacements {}))
        marker (when (and wire_predicate_prefix (str/ends-with? (name binding) "?")) wire_predicate_prefix)]
    (or (some (fn [separator]
                (let [prefix (str marker wire-namespace separator)]
                  (when (str/starts-with? id prefix)
                    (str marker (subs id (count prefix))))))
              (distinct (remove nil? [qualified_wire_separator id_separator])))
        id)))

(defn- extension-name
  [{:strs [default_namespace] :as naming} binding id {owner-binding :binding :keys [ext]}]
  (let [[namespace-id member] (guest-docs/id-parts naming id)
        qualified (namespace binding)
        alias (extension/ext-alias-symbol ext)]
    (cond qualified (guest-docs/qualified-name naming qualified (wire-member naming qualified binding id))
          namespace-id (guest-docs/qualified-name naming namespace-id member)
          alias (guest-docs/qualified-name naming alias
                                (if-let [owner-namespace (namespace owner-binding)]
                                  (wire-member naming owner-namespace owner-binding id)
                                  id))
          :else (guest-docs/qualified-name naming default_namespace id))))

(defn catalog
  "Return the SDK bindings for LANGUAGE and a map of admitted extension rows by door ID."
  [ctx language bound]
  (let [{:strs [naming bindings overlays extension_binding] :as descriptor}
        (guest-docs/descriptor language)

        registered
        (registry ctx)

        rows
        (keep (fn [{:guest/keys [id dispatch-id internal? local?] :as entry}]
                (when-not internal?
                  (let [name (guest-docs/builtin-name naming id)]
                    (guest-docs/binding-row (or dispatch-id id)
                                 name
                                 local?
                                 (extension/symbol-contract entry name)
                                 (guest-docs/tool-page descriptor id entry name)
                                 (get bindings id)))))
              @declarations)

        ids
        (into #{} (map #(get % "id")) rows)]

    (into (vec rows)
          (keep
            (fn [[id {:keys [sym] :as row}]]
              (let [{:keys [entry] :as owner} (get registered id)]
                (when-not (or (ids id) (contains? dispatch-aliases id) (str/starts-with? id "_") (:ext.symbol/hidden? entry))
                  (let [name (extension-name naming sym id owner)
                        page (merge (guest-docs/tool-page descriptor id entry name)
                                    (into {}
                                          (filter (comp some? val))
                                          {:text (:doc row)
                                           :params (:keys row)
                                           :result (:result row)
                                           :call (guest-docs/generic-call descriptor name (:signature row))})
                                    (update-keys (select-keys (get overlays id) ["call" "text" "params" "result"]) keyword))]

                    (guest-docs/binding-row id
                                 name
                                 false
                                 (or (:contract row) (extension/symbol-contract entry name))
                                 page
                                 extension_binding))))))
          (sort-by key bound))))

(defn- current-catalog
  [{:keys [language tools mcp-bindings catalog-rows] :as ctx}]
  (into (or (some-> catalog-rows
                    deref)
            (catalog ctx
                     language
                     (some-> tools
                             deref)))
        (some->> mcp-bindings
                 deref
                 (sort-by key)
                 (map val))))

(defn- catalog-target
  [ctx target]
  (let [id (get dispatch-aliases target target)]
    (some #(when (or (= target (get % "name")) (= id (get % "id"))) %) (current-catalog ctx))))

(defn- list-tools [ctx] (mapv #(get % "name") (current-catalog ctx)))

(defn- find-tools
  [ctx & [pattern]]
  (let [re
        (re-pattern (str "(?i)" pattern))

        match?
        #(re-find re (str %))

        {named true rest false}
        (group-by (fn [{:strs [id name]}]
                    (boolean (or (match? id) (match? name)
                                 (when-let [legacy (get legacy-dispatch-ids id)]
                                   (match? legacy)))))
                  (current-catalog ctx))]

    (mapv (fn [{:strs [name local body]}]
            {"name" name "kind" (if local "function" "tool") "body" body})
          (into (vec named) (filter #(match? (get % "body"))) rest))))

(defn- tool-doc
  [ctx & [target]]
  (let [{:strs [catalog_help naming]} (guest-docs/descriptor (:language ctx))]
    (if (nil? target)
      (str catalog_help "\n" (str/join "\n" (list-tools ctx)))
      (let [separator (get naming "separator")
            target
            (if (map? target) (get target "name") target)

            row
            (catalog-target ctx target)]

        (extension/with-context
          {:env (:environment ctx)}
          (or (when (and (get row "prefix") (not (get row "doc")))
                (let [[_ _ tool]
                      (get row "prefix")

                      namespace
                      (first (str/split (get row "name") (re-pattern (java.util.regex.Pattern/quote separator)) 2))]

                  (some-> (corpus/resolve-entry (str namespace "." tool))
                          corpus/entry-text)))
              (get row "doc")
              (let [wanted (corpus/normalize-name target)]
                (some (fn [{:keys [kind name] :as entry}]
                        (when (and (#{"doc" "skill"} kind) (= wanted (corpus/normalize-name name)))
                          (corpus/entry-text entry)))
                      (corpus/entries)))
              (when (bound-row ctx "__vis_mcp_call__")
                (some-> (corpus/resolve-entry (str/replace-first target separator "."))
                        corpus/entry-text))))))))

(defn- tool-contract [ctx target] (get (catalog-target ctx target) "contract"))

(def ^:private doors
  (into {}
        (keep (fn [{:guest/keys [id dispatch-id handler]}]
                (when handler [(or dispatch-id id) handler])))
        verbs))

(defn- replay-page
  [ctx {:strs [door max_pages] :as request} {:strs [tool args kwargs]}]
  (let [{invoke :guest/handler default :guest/window-default}
        (some #(when (and (= tool (:guest/id %)) (contains? % :guest/window-default)) %) verbs)]
    (when-not (and invoke (vector? args) (or (nil? kwargs) (map? kwargs))
                   (not (contains? kwargs "max_pages")))
      (fail! "Invalid page replay."))
    (case door
      "page_next" (apply invoke ctx (host/call-args args kwargs))
      "page_all" (let [count (render/page-count (if (contains? request "max_pages") max_pages default))]
                   (apply invoke ctx (conj args (assoc kwargs "max_pages" count))))
      (fail! "Unknown page operation."))))

(defn- page-call
  [{:keys [page-store session] :as ctx} {:strs [door replay] :as request}]
  (if (= "page_pages" door)
    (pages/walk! page-store session request (partial replay-page ctx {"door" "page_next"}))
    (replay-page ctx request (if page-store (pages/replay! page-store session request) replay))))

(defn handler
  "Return an admitted RPC handler. Read and write byte envelopes at this boundary."
  [ctx id]
  (when-let [invoke (or (get doors (get dispatch-aliases id id))
                        (when (and (bound-row ctx id) (not (str/starts-with? id "__")))
                          (fn [ctx & args]
                            (bound-call ctx id args))))]
    (fn [& args]
      (binding [render/*spelling* (some-> (:language ctx) guest-docs/descriptor (get "spelling"))]
        (let [args (mapv decode-bytes args)
              args (if (= id "council.run") (host/council-arguments (:session ctx) args) args)
              value (host/guest-display (apply invoke ctx args))]
          (encode-bytes (if-let [store (:page-store ctx)]
                          (pages/seal store (:session ctx) value)
                          value)))))))

(defn python-page-call
  "Replay a Python page through the same door as the Babashka worker."
  [ctx request]
  ((handler ctx "__vis_page_call__") request))
