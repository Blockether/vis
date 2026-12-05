(ns com.blockether.vis.internal.gateway.server.settings
  "Settings routes."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.toggle :as toggle-contract]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.internal.gateway.server.settings-edit :as settings-edit]
            [com.blockether.vis.internal.config.scoped :as scoped]
            [com.blockether.vis.internal.sandbox.scoped-policy :as scoped-policy]
            [com.blockether.vis.internal.foundation.harness.discovery :as harness]
            [com.blockether.vis.internal.foundation.mcp.core :as mcp]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [com.blockether.vis.internal.loop :as lp]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.config.toggles :as toggles]
            [com.blockether.vis.internal.config.validation :as config-validation]
            [com.blockether.vis.internal.gateway.server.http :as http]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.extension.loose-access :as loose-access]
            [com.blockether.vis.internal.extension.package-catalog :as package-catalog]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.runtime.maintenance :as maintenance]
            [com.blockether.vis.internal.util :as util]
            [com.blockether.vis.internal.gateway.state :as state]))

(defn- toggle-json
  [{:keys [id label description type choices value experimental? scopes source scope is-override
           overridden-by inherited-value inherited-source own-value group parent inheritance
           change-error decided-in secret? editor editor-options]}]
  (cond-> {:id id
           :label label
           :type (name type)
           :scopes scopes
           :scope scope
           :source source
           :is-override is-override
           :is-experimental (boolean experimental?)
           :editor (case type
                     :boolean
                     "switch"

                     :string
                     (if secret? "secret" "text")

                     :object
                     editor

                     "select")
           ;; A secret row says only whether a value is saved, never the value.
           :own-value (when-not secret? own-value)
           :inherited-source inherited-source
           :applies (case group
                      (:skills :mcp :engines)
                      "next_call"

                      :sounds
                      "immediate"

                      "next_turn")}
    ;; The contract has no null setting value, so a row without one omits the key.
    (and (not secret?) (some? inherited-value))
    (assoc :inherited-value inherited-value)

    parent
    (assoc :parent parent)

    editor-options
    (assoc :editor-options editor-options)

    (= "restrict" inheritance)
    (assoc :inheritance inheritance)

    decided-in
    (assoc :decided-in decided-in)

    change-error
    (assoc :change-error change-error)

    description
    (assoc :description description)

    (= type :boolean)
    (assoc :enabled (boolean value))

    (and (not= type :boolean) (not secret?))
    (assoc :value value)

    secret?
    (assoc :is-set (boolean (seq value)))

    (= type :string)
    (assoc :max-length toggle-contract/max-string-length)

    choices
    (assoc :choices choices)

    overridden-by
    (assoc :overridden-by
      (cond (= type :boolean) {:scope (:scope overridden-by)
                               :enabled (boolean (:value overridden-by))}
            secret? {:scope (:scope overridden-by)}
            :else {:scope (:scope overridden-by) :value (:value overridden-by)}))))

(defn- nest-rows
  "Put each row in `:children` of the row that its `:parent` names, at any depth.
   A row stays at the top when its parent is not in `rows` or when parents form a cycle.
   So every row shows once. Rows keep their order."
  [rows]
  (let [ids
        (set (map :id rows))

        by-parent
        (group-by #(when (ids (:parent %)) (:parent %)) rows)

        build
        (fn build [seen row]
          (let [kids
                (remove #(seen (:id %)) (get by-parent (:id row)))

                [children seen]
                (reduce (fn [[acc seen] kid]
                          (let [[tree seen] (build seen kid)]
                            [(conj acc tree) seen]))
                        [[] (into seen (map :id) kids)]
                        kids)]

            [(cond-> row
               (seq children)
               (assoc :children children)) seen]))]

    (loop [pending
           (concat (get by-parent nil) rows)

           seen
           #{}

           out
           []]

      (if-let [[row & more] (seq pending)]
        (if (seen (:id row))
          (recur more seen out)
          (let [[tree seen] (build (conj seen (:id row)) row)]
            (recur more seen (conj out tree))))
        out))))

(defn- resource-inventory
  [target]
  (binding [workspace/*workspace-root* (:root target)]
    (let [skills (harness/all-skills (if (= "global" (:scope target)) :global :project))
          servers (mcp/definitions (lp/db-info) target)]

      (set (concat (map #(scoped/resource-id :skills (:name %)) (filter harness/own-setting? skills))
                   (map #(scoped/register-resource! :mcp (:name %)) servers))))))

(def ^:private sections
  "The sections of settings, in order: id, title and the toggle groups that each gathers.
   Owners register toggles into groups. Clients add their own controls, such as provider
   accounts or MCP servers, to the section with the same id."
  [[:general "General" [:council :session :apps :sounds :voice :experimental]]
   [:providers "Providers" [:provider]] [:permissions "Permissions" [:sandbox]]
   [:tools "Tools" [:skills]]])

(defn- group-title [group] (str/capitalize (str/replace (name group) #"[-_]+" " ")))

(defn- request-target
  [request body]
  (let [params (merge (:query-params request) body)]
    (scoped/target (lp/db-info) (get params "scope") (get params "target_id"))))

(defn- mark-overridden
  "Mark rows the optional `context_session_id` session takes from a more specific scope."
  [request target rows]
  (scoped/mark-overridden (lp/db-info)
                          target
                          rows
                          (get-in request [:query-params "context_session_id"])))

(defn- settings-response
  [f]
  (try (f)
       (catch clojure.lang.ExceptionInfo e
         (if-let [status (:status (ex-data e))]
           (http/error-response status
                                (or (:type (ex-data e)) :invalid-setting)
                                (ex-message e)
                                :id (:id (ex-data e))
                                :field-errors (:field-errors (ex-data e)))
           (throw e)))))

(defn- agent-name-setting
  "The agent name row. A locked name carries `:lock-reason`: clients show the row
   read-only."
  []
  (cond-> {:id "agent_name"
           :label "Agent name"
           :description "Shared by all clients of this gateway. Overrides project names."
           :type "string"
           :value (config/agent-name)
           :max-length 80
           :editor "text"
           :own-value (get (config/load-global-config-raw) "agent_name")
           :is-override (contains? (config/load-global-config-raw) "agent_name")
           :inherited-value (or (get (config/load-global-yaml-config-raw) "agent_name") "Vis")
           :inherited-source "default"
           :applies "next_turn"}
    (config/agent-name-lock)
    (assoc :lock-reason (:reason (config/agent-name-lock)))))

(defn- machine-name-setting
  "The machine name row. The environment variable VIS_MACHINE_NAME has no scope
   lock to show, so the description says when it sets the name."
  []
  (let [{:keys [name source saved]} (config/machine-name-state)]
    {:id "machine_name"
     :label "Machine name"
     :description
     (if (= :environment source)
       (str "The environment variable VIS_MACHINE_NAME sets this name now. "
            "A name that you save here applies when the variable is not set.")
       "Clients show this name for this machine. Without a name, they show the host of its address.")
     :type "string"
     :value (or name "")
     :max-length config-validation/machine-name-max-length
     :editor "text"
     :is-optional true
     :own-value saved
     :is-override (some? saved)
     :inherited-value ""
     :inherited-source "default"
     :applies "immediate"}))

(defn- set-machine-name-setting
  "Save the machine name. The inherit action or a blank value removes the saved name."
  [action given]
  (if-not (#{"value" "inherit"} action)
    (http/error-response 400
                         :invalid-setting-action
                         "Machine name takes the value action or the inherit action.")
    (try (state/set-machine-name! (when (= action "value") (:raw given)))
         (http/json-response (machine-name-setting))
         (catch clojure.lang.ExceptionInfo e
           (if (= :config/invalid-machine-name (:type (ex-data e)))
             (http/error-response 400 :invalid-setting-value (ex-message e) :id "machine_name")
             (throw e))))))

(defn- set-agent-name-setting
  "Save the agent name. `:locked?` true also locks the name and false removes the
   lock. A locked name answers 409 to a write without `:locked?`."
  [action {:keys [raw locked?]}]
  (cond (not= action "value")
        (http/error-response 400 :invalid-setting-action "Agent name takes the value action.")
        (not (or (nil? locked?) (boolean? locked?)))
        (http/error-response 400
                             :invalid-setting-value "is_locked must be true or false."
                             :id "agent_name")
        :else
        (try (state/set-agent-name! raw locked?)
             (http/json-response (agent-name-setting))
             (catch clojure.lang.ExceptionInfo e
               (case (:type (ex-data e))
                 :config/invalid-agent-name
                 (http/error-response 400 :invalid-setting-value (ex-message e) :id "agent_name")

                 :config/agent-name-locked
                 (http/error-response 409 :setting-locked (ex-message e) :id "agent_name")

                 (throw e))))))

(defn- extension-rows
  "Row id -> `[extension position]` for each extension loaded where `target` runs.
   An extension's own section holds its engine choice, its settings and each packaged skill
   that has its own switch. A foundation extension is part of Vis and always registered,
   so it gets no section and no engine row (#337)."
  [target]
  (into {}
        (mapcat (fn [{ext-name :ext/name :as ext}]
                  (map-indexed (fn [position id]
                                 [id [ext-name position]])
                               (concat [(scoped/resource-id :engines ext-name)]
                                       (map :id (:ext/toggles ext))
                                       (map #(scoped/resource-id :skills (:name %))
                                            (filter harness/own-setting? (:ext/skills ext)))))))
        (remove #(= "foundation" (:ext/kind %)) (extension/registered-extensions (:root target)))))

(defn- extension-path
  "Name an extension file for its reader: inside the project, or under `~`."
  [root path]
  (let [prefix (str root "/")]
    (if (and root (str/starts-with? (str path) prefix))
      (subs (str path) (count prefix))
      (paths/abbreviate-home (str path)))))

(defn- extension-states
  "Origin, file and load state of each loaded extension where `target` runs, by section
   name. A file that failed before it ever loaded is named by its file."
  [target]
  (let [root
        (:root target)

        origin
        #(if % "project" "global")

        loaded
        (into
          {}
          (map (fn [[path {:keys [ext-name project-root loose-identity]}]]
                 (let [review (when loose-identity (loose-access/pending-summary loose-identity))]
                   [ext-name
                    (cond-> {:origin (origin project-root)
                             :path (extension-path root path)
                             :status "loaded"}
                      review
                      (assoc :access-review review))])))
          (merge (maintenance/invoke! :loaded root) (:loaded (package-catalog/loose-status root))))]

    (reduce (fn [states {:keys [file extension error stale? project-root]}]
              (update states
                      (or extension (.getName (io/file (str file))))
                      merge
                      {:origin (origin project-root)
                       :path (extension-path root file)
                       :status (if stale? "stale" "failed")
                       :error (str error)}))
            loaded
            (concat (maintenance/invoke! :load-failures root)
                    (:failures (package-catalog/loose-status root))))))

(defn- one-thinking-control
  "Keep one thinking control: the three levels while simplified thinking modes are on,
   else the exact provider levels. Both are session settings, so both showed (#334)."
  [rows]
  (let [simplified?
        (not (false? (:value (first (filter #(= "simplified_thinking_modes" (:id %)) rows)))))

        other
        (if simplified? "reasoning_effort" "reasoning_level")]

    (remove #(= other (:id %)) rows)))

(defn- settings-lineage
  "The scopes that `target` inherits from, most general first, each with its label."
  [target]
  (let [label #(:label (scoped/target (lp/db-info) %1 %2))]
    (cond-> [{:scope "global" :label "Machine"}]
      (:project-id target)
      (conj {:scope "project"
             :target-id (:project-id target)
             :label (label "project" (:project-id target))})

      (:group-id target)
      (conj
        {:scope "group" :target-id (:group-id target) :label (label "group" (:group-id target))})

      (= "session" (:scope target))
      (conj {:scope "session" :target-id (:target-id target) :label (:label target)}))))

(defn- decided-in
  "The closest scope above `target` in `lineage` where `row` can change, or nil (#373)."
  [target lineage row]
  (some #(when (some #{(:scope %)} (:scopes row)) %)
        (reverse (remove #(= (:scope target) (:scope %)) lineage))))

(defn- project-extensions
  "The project extensions of the optional `context_session_id` session. Machine settings
   name them, because their reload is in Project settings (#373)."
  [request]
  (when-let [session-id (get-in request [:query-params "context_session_id"])]
    (let [{:keys [project-id root]} (scoped/target (lp/db-info) "session" session-id)
          names (sort (keep (fn [[ext-name {:keys [origin]}]]
                              (when (= "project" origin) (str ext-name)))
                            (when root (extension-states {:root root}))))]

      (when (and project-id (seq names))
        {:target-id project-id
         :label (:label (scoped/target (lp/db-info) "project" project-id))
         :count (count names)
         :names (vec names)}))))

(defn- access-settings
  "The access rows of `target`. A tool list row also suggests the tools that it can name."
  ([target] (access-settings target (scoped-policy/settings (lp/db-info) target)))
  ([target rows]
   (let [names (delay (vec (or (scoped-policy/tool-names target) [])))]
     (mapv #(cond-> % (= "tools" (:editor %)) (assoc :suggestions @names)) rows))))

(defn- settings-catalog
  "The settings of `target`. `change-errors` maps a setting id to the message of its
   failed change hook or external write."
  [request target change-errors]
  (let [local?
        (not= "global" (:scope target))

        resources
        (resource-inventory target)

        owners
        (extension-rows target)

        channel
        (some-> (get-in request [:query-params "channel"])
                keyword)

        lineage
        (settings-lineage target)

        project-extension-note
        (when-not local? (project-extensions request))

        db
        (lp/db-info)

        toggle-rows
        (scoped/settings db target)

        access-rows
        (scoped-policy/settings db target)

        ;; MCP rows stay out: every scope's MCP servers section owns each server's switch.
        ;; An inherited extension row shows read-only where an ancestor scope decides it (#373).
        ;; An engine row shows only where its extension is loaded.
        rows
        (filter
          #(and (or (some #{(:scope target)} (:scopes %))
                    (and local? (owners (:id %)) (decided-in target lineage %)))
                (case (:group %)
                  :skills
                  (resources (:id %))

                  :mcp
                  false

                  :engines
                  (owners (:id %))

                  true)
                (cond (not local?) (and (not (false? (:settings? %))) (toggles/toggle-visible? %))
                      ;; A session control with its own place, such as Fast mode in the footer,
                      ;; does not show again in session settings. A project or group sets its default.
                      (= "session" (:scope target)) (not (false? (:settings? %)))
                      :else true)
                (or (nil? channel) (#{:all :*} channel) (toggles/toggle-for-channel? channel %)))
          (map (fn [row]
                 (cond-> row
                   (get change-errors (:id row))
                   (assoc :change-error (get change-errors (:id row)))

                   (not (some #{(:scope target)} (:scopes row)))
                   (assoc :decided-in (decided-in target lineage row))))
               (one-thinking-control toggle-rows)))

        ;; Everything an extension contributes is configured in that extension's section.
        section
        (fn [row]
          (if-let [[ext-name] (owners (:id row))]
            [:extension ext-name]
            [:vis (or (:group row) :other)]))

        states
        (extension-states target)

        ;; A failed extension keeps its section, so its error shows where its controls were.
        grouped
        (sort-by (fn [[[kind group] _]]
                   [(if (= :vis kind) 0 1) (str group)])
                 (merge (into {}
                              (keep (fn [[ext-name {:keys [status access-review]}]]
                                      (when (or access-review (not= "loaded" status))
                                        [[:extension ext-name] []])))
                              states)
                        (group-by section (mark-overridden request target rows))))]

    (cond-> {:scope (:scope target)
             :target-id (:target-id target)
             :label (:label target)
             :revision (settings-edit/rows-revision target toggle-rows access-rows)
             :lineage lineage
             :groups
             (let [vis
                   (into {}
                         (keep (fn [[[kind group] specs]]
                                 (when (= :vis kind) [group specs])))
                         grouped)

                   rows
                   #(mapv toggle-json (get vis %))

                   section-rows
                   (fn [id groups]
                     (case id
                       ;; The agent name stands first. Experimental switches stand last.
                       ;; Below global, no provider accounts show, so the response rows of the
                       ;; providers section stand in General, before the experimental switches.
                       ;; The machine name has no row: clients rename machines, and the SDK
                       ;; reads and saves it by id.
                       :general
                       (concat (when-not local? [(assoc (agent-name-setting) :scopes ["global"])])
                               (mapcat rows
                                       (cond->> groups
                                         local?
                                         (mapcat #(if (= :experimental %) [:provider %] [%])))))

                       :providers
                       (when-not local? (mapcat rows groups))

                       :permissions
                       (concat (access-settings target access-rows) (rows :sandbox))

                       (mapcat rows groups)))

                   sectioned
                   (set (mapcat last sections))]

               (vec
                 (concat
                   (keep (fn [[id title groups]]
                           (when-let [toggles (seq (section-rows id groups))]
                             {:id (name id) :title title :toggles (nest-rows toggles)}))
                         sections)
                   (keep
                     (fn [[[kind group] specs]]
                       (cond
                         (= :extension kind)
                         {:id (str "extension:" group)
                          :title (str group)
                          :extension (merge {:name (str group) :origin "built_in" :status "loaded"}
                                            (get states group))
                          :toggles (nest-rows (mapv toggle-json
                                                    (sort-by #(second (owners (:id %))) specs)))}
                         (not (sectioned group)) {:id (name group)
                                                  :title (group-title group)
                                                  :toggles (nest-rows (mapv toggle-json specs))}))
                     grouped))))}
      project-extension-note
      (assoc :project-extensions project-extension-note))))

(defn- list-settings-handler
  "GET /v1/settings; typed catalog, provenance and a concurrency revision."
  [request]
  ;; One scope: the rows, the revision and the context session read external storage once.
  (settings-response #(util/with-memo-scope
                        (http/json-response
                          (settings-catalog request (request-target request nil) nil)))))

(defn- reload-extensions-handler
  "POST /v1/extensions/reload; load the extension files where a settings target runs again.
   This runs their code; reading the catalog never does. A machine target reloads global
   extensions alone."
  [request]
  (settings-response
    (fn []
      (let [body
            (http/body-json request)

            _
            (when-not (document/valid-json? "gateway" "settings_target" body)
              (throw (ex-info "Supply a valid settings target" {:status 400})))

            root
            (:root (request-target request body))]

        (http/json-response (let [{:keys [loaded failed scopes]}
                                  (binding [workspace/*workspace-root* root]
                                    (maintenance/invoke! :reload
                                      (when-not root {:global-only? true})))]
                              {"loaded" loaded
                               "failed" failed
                               "scopes" (mapv (fn [{:keys [scope dirs loaded failed extensions]}]
                                                {"scope" (name scope)
                                                 "dirs" dirs
                                                 "loaded" loaded
                                                 "failed" failed
                                                 "extensions" extensions})
                                              scopes)
                               ;; Every client gets this id in `extensions.reloaded`; the caller
                               ;; uses it to skip its own reload event.
                               "reload_id" (package-catalog/complete-reload!)}))))))

(defn- apply-settings-handler
  "PATCH /v1/settings; apply one versioned owner batch, or write nothing."
  [request]
  (settings-response
    (fn []
      (let [body
            (http/body-json request)

            _
            (when-not (document/valid-json? "gateway" "settings_batch" body)
              (throw (ex-info "Supply a valid settings batch" {:status 400})))

            request
            (update request :query-params merge (select-keys body ["channel" "context_session_id"]))

            _
            (when-let [sid (get-in request [:query-params "context_session_id"])]
              (scoped/target (lp/db-info) "session" sid))

            target
            (request-target request body)

            resources
            (resource-inventory target)]

        (doseq [{:strs [id]} (get body "changes")]
          (when (and (#{:skills :mcp} (:group (toggles/toggle-spec id))) (not (resources id)))
            (throw (ex-info "Resource is not available in this target" {:status 400 :id id}))))
        (let [{:keys [change-errors]}
              (settings-edit/apply! (lp/db-info) target (get body "revision") (get body "changes"))]
          (http/json-response (settings-catalog request target change-errors)))))))

(defn- get-setting-handler
  "Read one setting, including response controls hidden in the global dialog."
  [request]
  (settings-response
    (fn []
      (let [target
            (request-target request nil)

            id
            (get-in request [:path-params :id])

            resources
            (resource-inventory target)

            spec
            (first (mark-overridden request
                                    target
                                    (filter #(= id (:id %))
                                            (scoped/settings (lp/db-info) target))))]

        (cond
          (not (toggle-contract/toggle-id? id))
          (http/error-response 400 :invalid-setting-id "Setting id must be lower-case snake_case")
          (scoped-policy/setting? id) (http/json-response (first (filter #(= id (:id %))
                                                                         (access-settings target))))
          (and (= id "agent_name") (= "global" (:scope target))) (http/json-response
                                                                   (agent-name-setting))
          (and (= id "machine_name") (= "global" (:scope target))) (http/json-response
                                                                     (machine-name-setting))
          (and spec
               (some #{(:scope target)} (:scopes spec))
               (or (not (#{:skills :mcp} (:group spec))) (resources id)))
          (http/json-response (toggle-json spec))
          :else (http/error-response 404 :unknown-setting "No setting in this scope" :id id))))))

(defn- set-setting-handler
  "Set one key or remove its override with action=inherit. false is explicit."
  [request]
  (settings-response
    (fn []
      (let [body
            (merge (:query-params request) (http/body-json request))

            target
            (request-target request body)

            resources
            (resource-inventory target)

            id
            (get body "id")

            action
            (get body "action" "toggle")]

        (cond (and (#{:skills :mcp} (:group (toggles/toggle-spec id))) (not (resources id)))
              (http/error-response 404 :unknown-setting "Resource is not available in this target")
              (scoped-policy/setting? id)
              (do (scoped-policy/set-setting! (lp/db-info) target id action (get body "value"))
                  (http/json-response (first (filter #(= id (:id %)) (access-settings target)))))
              (= id "agent_name")
              (if (= "global" (:scope target))
                (set-agent-name-setting action
                                        {:raw (get body "value") :locked? (get body "is_locked")})
                (http/error-response 400 :invalid-setting-scope "Agent name is global"))
              (= id "machine_name")
              (if (= "global" (:scope target))
                (set-machine-name-setting action {:raw (get body "value")})
                (http/error-response 400 :invalid-setting-scope "Machine name is global"))
              :else
              (http/json-response
                (toggle-json
                  (scoped/set-setting! (lp/db-info) target id action (get body "value")))))))))

(defn- preview-setting-handler
  "POST /v1/settings/:id/preview; preview one slot value of a machine setting whose
   editor can preview, such as a sound of a preset. The sound plays on this machine."
  [request]
  (settings-response
    (fn []
      (let [id
            (get-in request [:path-params :id])

            body
            (http/body-json request)

            {:keys [preview-fn]}
            (toggles/toggle-spec id)]

        (cond (not (document/valid-json? "gateway" "setting_preview" body))
              (http/error-response 400 :invalid-preview "Supply a slot and a value")
              (not preview-fn)
              (http/error-response 404 :unknown-setting "This setting has no preview" :id id)
              :else (try (http/json-response {:is-played (boolean (preview-fn (get body "slot")
                                                                              (get body "value")))})
                         (catch clojure.lang.ExceptionInfo e
                           (http/error-response 400 :invalid-preview (ex-message e) :id id))))))))

(def handlers
  "Handlers for this namespace's routes, keyed by the gateway contract's `[method path]`."
  {[:get "/v1/settings"] list-settings-handler
   [:post "/v1/settings"] set-setting-handler
   [:patch "/v1/settings"] apply-settings-handler
   [:post "/v1/extensions/reload"] reload-extensions-handler
   [:get "/v1/settings/:id"] get-setting-handler
   [:post "/v1/settings/:id/preview"] preview-setting-handler})
