(ns com.blockether.vis.internal.runtime.session-services
  "Explicit JSON bindings for the built-in session services."
  (:require [charred.api :as json]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.foundation.mcp.core :as mcp]
            [com.blockether.vis.internal.foundation.shim-attach :as attach]
            [com.blockether.vis.internal.runtime.guest :as guest]
            [com.blockether.vis.internal.runtime.guest-descriptor :as descriptor]
            [com.blockether.vis.internal.runtime.guest-discovery :as discovery]
            [com.blockether.vis.internal.runtime.guest-docs :as docs]
            [com.blockether.vis.internal.runtime.guest-pages :as pages]
            [com.blockether.vis.internal.runtime.session-live :as live]
            [com.blockether.vis.internal.runtime.session-shell :as shell]
            [com.blockether.vis.internal.runtime.session-tasks :as tasks]
            [com.blockether.vis.internal.view.core :as view]))

(def ^:private shared-help
  {"ls" "ls" "show" "show" "edit" "edit" "attach" "attach"
   "list_attachments" "attachments" "get_attachment" "attachment"
   "read_attachment" "read_attachment" "show_attachment" "show_attachment"})

(defn- service
  [id summary required optional invoke]
  (let [keys (set (concat required optional))]
    {:id (str "session." id)
     :summary summary
     :public-contract (guest/public-contract (get shared-help id id))
     :contract {"parameters" (into (mapv #(hash-map "name" % "required" true) required)
                                   (map #(hash-map "name" % "required" false))
                                   optional)}
     :handler (fn [payload]
                (when-not (and (map? payload)
                               (every? keys (clojure.core/keys payload))
                               (every? #(contains? payload %) required))
                  (throw (ex-info "The service received invalid arguments." {})))
                (try (invoke payload)
                     (catch clojure.lang.ExceptionInfo e
                       (if-let [kind (:file/error-type (ex-data e))]
                         {"__vis_file_error__" {"kind" kind "message" (ex-message e)}}
                         (throw e)))))}))

(def ^:private attachment-doors (attach/attach-bridge-bindings))

(defn- artifact-reader
  [env! door decode? {:strs [target version]}]
  (extension/with-context {:env (env!)}
                          (let [reply ((attachment-doors door) target version true)]
                            (cond (map? reply) {"__vis_file_error__"
                                                {"kind" (get reply "version_error")
                                                 "message" (get reply "message")}}
                                  decode? (json/read-json reply)
                                  :else reply))))

(defn- attach-source
  [env! {:strs [source options]}]
  (extension/with-context
    {:env (env!)}
    (let [source
          (if (string? source) {"path" source} (select-keys source ["base64" "filename" "app"]))

          source
          (if (= "open" (get-in source ["app" "op"]))
            (update-in source ["app" "view"] #(if (map? %) (dissoc % "session_id" "session-id") %))
            source)

          reply
          (json/read-json ((attachment-doors "__vis_attach_page__")
                            (assoc source "options" options)))]

      (if-let [error (get reply "error")]
        {"__vis_file_error__" error}
        reply))))

(defn- ask-form!
  [env! {:strs [request]}]
  (let [sid (:session-id (env!))]
    (when-not (and sid (map? request))
      (throw (ex-info "Ask for input in the active session with a request object." {})))
    (-> request
        (assoc "session_id" (str sid))
        json/write-json-str
        view/request-json!
        json/read-json)))

(defn- view-problems
  [{schema "document" :strs [definition value]}]
  (when-not (and (= "view" schema)
                 (or (nil? definition)
                     (contains? (get (document/schema-document "view") "$defs") definition)))
    (throw (ex-info "The service checks only known view rules." {})))
  (let [fault
        (if definition (document/explain schema definition value) (document/explain schema value))]
    (if fault (vec (take 32 (document/explain-lines fault value))) [])))

(defn- add-help
  [facts name {:keys [text call params result]}]
  (cond-> (-> facts
              (assoc-in ["docs" name] text)
              (assoc-in ["kinds" name] "function"))
    call
    (assoc-in ["calls" name] call)

    params
    (assoc-in ["keys" name] params)

    result
    (assoc-in ["results" name] result)))

(defn- discovery-facts
  [language facts]
  (let [generic {"generic_call" "{name}{signature}"}]
    (if (contains? facts "service_names")
      (reduce (fn [facts [service id]]
                (if-let [name (get-in facts ["service_names" (str "session." service)])]
                  (let [signature (get-in facts ["sigs" name])
                        call (or (get-in facts ["calls" name])
                                 (docs/generic-call generic name signature))]

                    (add-help facts
                              name
                              (assoc (docs/tool-page generic id (docs/shim-verbs id) name)
                                :call call)))
                  facts))
              facts
              shared-help)
      (let [presentation (or (descriptor/descriptor language) generic)]
        (reduce (fn [facts [name id]]
                  (if-let [signature (get-in facts ["sigs" name])]
                    (add-help facts
                              name
                              (docs/tool-page presentation
                                              id
                                              (docs/shim-verbs id)
                                              name
                                              (when-not (= id "ls") signature)))
                    facts))
                facts
                shared-help)))))

(defn block-slots
  "Data that the worker uses to build the MCP handles for this block."
  [env]
  {"session_mcp_catalogs" (mcp/package-catalogs env)})

(defn bindings
  "Add the built-in file and discovery services to the ordinary package tool bindings."
  [env! tools language fold!]
  (let [store
        (pages/new-store)

        search
        (some #(when (= "grep" (:id %)) %) tools)

        search-tools
        (atom (cond-> {"bash" {}}
                search
                (assoc "grep" {:val (:handler search)})))

        call
        (fn [id & args]
          (let [env (env!)]
            (apply (guest/handler {:environment env
                                   :session (:session-id env)
                                   :page-store store
                                   :tools search-tools}
                                  id)
              args)))]

    (cond-> (into
              (into (filterv #(not= "grep" (:id %)) tools)
                    (concat (shell/bindings service env! call) (live/bindings service env!)))
              [(service "ask_form"
                        "Show an input form in this session and wait for an answer."
                        ["request"]
                        []
                        (partial ask-form! env!))
               (service "council_task_operation"
                        "Operate on owned Council attempts and watches."
                        ["operation" "requests"]
                        []
                        tasks/operate-council!)
               (service "fold_session"
                        "Fold completed work. Pass a gist to keep a short summary."
                        ["key"]
                        ["gist"]
                        (fn [{:strs [key gist]}]
                          (extension/with-context {:env (env!)} (fold! key gist))))
               (service "mcp_call"
                        "Call the MCP door for a server admitted to this session."
                        ["server"]
                        ["tool" "arguments" "exact"]
                        (mcp/package-call env!))
               (service "ls"
                        (docs/shim-summary "ls")
                        []
                        ["paths" "options"]
                        (fn [{:strs [paths options]}]
                          (call "ls" paths options)))
               (service "show"
                        (docs/shim-summary "show")
                        ["path"]
                        ["start" "end" "limit"]
                        (fn [{:strs [path start end limit] :or {start 1 limit 250}}]
                          (call "show" path start end {"limit" limit})))
               (service "edit"
                        (docs/shim-summary "edit")
                        ["path" "old"]
                        ["new"]
                        (fn [{:strs [path old new]}]
                          (call "edit" path old new)))
               (service "page"
                        "Read a page admitted to this session."
                        ["request"]
                        []
                        #(call "__vis_page_call__" (get % "request")))
               (service "attach"
                        (docs/shim-summary "attach")
                        ["source"]
                        ["options"]
                        (partial attach-source env!))
               (service "list_attachments"
                        (docs/shim-summary "attachments")
                        []
                        ["filename"]
                        #(extension/with-context {:env (env!)}
                                                 (attach/list-attachment-rows (get % "filename"))))
               (service "get_attachment"
                        (docs/shim-summary "attachment")
                        ["target"]
                        ["version"]
                        (partial artifact-reader env! "__vis_get_attachment__" true))
               (service "read_attachment"
                        (docs/shim-summary "read_attachment")
                        ["target"]
                        ["version"]
                        (partial artifact-reader env! "__vis_read_attachment__" false))
               (service "show_attachment"
                        (docs/shim-summary "show_attachment")
                        ["target"]
                        ["version"]
                        (partial artifact-reader env! "__vis_reinspect_attachment__" false))
               (service "doc"
                        "Read tool help or a manual page."
                        ["facts" "target"]
                        ["live"]
                        (fn [{:strs [facts target live]}]
                          (extension/with-context
                            {:env (env!)}
                            (discovery/doc (discovery-facts language facts) target live false))))
               (service "view_problems"
                        "Check data against a view contract rule."
                        ["document" "definition" "value"]
                        []
                        view-problems)
               (service "apropos"
                        "Find tools and documents by regex."
                        ["facts" "pattern"]
                        []
                        (fn [{:strs [facts pattern]}]
                          (extension/with-context
                            {:env (env!)}
                            (discovery/apropos (discovery-facts language facts) pattern false))))])
      search
      (conj (assoc search
              :id "session.grep"
              :public-contract (guest/public-contract "grep")
              :handler #(call "grep" %))))))
