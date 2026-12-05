(ns com.blockether.vis.internal.extension.declaration
  "Adapt a validated extension declaration to the engine registry."
  (:require [clojure.java.io :as io]
            [clojure.set :as set]
            [clojure.string :as str]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.extension-ids :as contract]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.extension.approval :as approval]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.sandbox.policy :as security-policy]
            [taoensso.telemere :as tel]))

(defn- refuse! [message data] (throw (ex-info message (assoc data :vis/user-error true))))

(defn- check-unique!
  [label ids]
  (when-not (= (count ids) (count (distinct ids)))
    (refuse! (str "Duplicate " label " in the extension contract.") {})))

(defn validate!
  "Check the shared schema and semantic constraints for a canonical extension declaration."
  [contract]
  (when-let [explanation (try (document/explain "extension" contract)
                              (catch StackOverflowError _ ::too-deep))]
    (refuse! (if (= ::too-deep explanation)
               "The extension contract has too many nested values."
               (str "The declaration does not match the extension schema: "
                    (document/explain-text explanation contract)))
             {}))
  (doseq [[section key description] [["apps" "key" "app key"] ["apps" "placement" "app placement"]
                                    ["app_actions" "id" "app action ID"]
                                    ["automations" "key" "automation key"]
                                    ["providers" "id" "provider ID"]]]
    (check-unique! description (map #(get % key) (get contract section))))
  (check-unique! "workspace grant"
                 (map #(get % "path") (filter approval/workspace-grant? (get contract "grants"))))
  (check-unique! "hook ID" (map #(get % "id") (get contract "hooks")))
  (check-unique! "slash command name" (map #(get % "name") (get contract "slash_commands")))
  (doseq [{:strs [ops phase is_async]}
          (get contract "hooks")

          :let [gates
                (keep extension/gate-op ops)]
          :when (seq gates)]

    (when-not (and (= "before" phase) (not is_async) (= (count gates) (count ops)))
      (refuse!
        "Gates must use synchronous before hooks and cannot share hooks with other operations."
        {})))
  (let [tools (contract/tools contract)]
    (when (> (count tools) 256)
      (refuse! "An extension can declare at most 256 tools and methods." {}))
    (check-unique! "tool ID"
                   (map (fn [[group tool]]
                          (contract/tool-id group (get tool "id")))
                        tools))
    (when-let [alias (or (get contract "alias") (get contract "name"))]
      (check-unique! "published tool name"
                     (map (fn [[group tool]]
                            (str (str/replace (or group alias) "_" "-") "/" (get tool "id")))
                          tools)))
    (check-unique! "tool or callback ID"
                   (concat (map (fn [[group tool]] (contract/tool-id group (get tool "id"))) tools)
                           (contract/callbacks contract)))
    (check-unique! "tool group namespace" (map #(get % "namespace") (get contract "groups")))
    (check-unique! "setting ID" (map #(get % "id") (get contract "settings")))
    (check-unique! "skill path" (map #(if (string? %) % (get % "path")) (get contract "skills")))
    (doseq [[_ {:strs [id parameters]}] tools]
      (check-unique! (str "parameter or alias for " id)
                     (mapcat #(cons (get % "name") (get % "aliases")) parameters))))
  contract)

(defn- checked-grant
  [name grant]
  (security-policy/extension-grant name grant
                                   {:home (System/getProperty "user.home") :vis-home (config/config-dir)}))

(defn- approve-bind-grant!
  [name {:strs [mode reason] :as grant} {:keys [path] :as checked} approved-install? omit-unapproved?]
  (if approved-install?
    (do (when-not (.exists (io/file path))
          (refuse! (str "Extension '" name "' grant path does not exist: " (wire/json-str path))
                   {:extension name :grant checked}))
        grant)
    (let [message (str "Extension '" name "' requested " mode " for " (wire/json-str path)
                       " (" reason "). Review the source and install it with --trust.")
          data {:type ::approval-required :extension name :grant checked}]
      (if omit-unapproved?
        (do (tel/log! {:level :warn :id ::approval-required :data data :msg message}) nil)
        (refuse! message data)))))

(defn with-bind-grants!
  "Validate the bind reply and add grants covered by the package install approval."
  ([contract reply approved-install?]
   (with-bind-grants! contract reply approved-install? nil))
  ([contract reply approved-install? {:keys [omit-unapproved?]}]
   (when (some? reply)
     (when-not (document/valid? "runtime-protocol" "bind_result" reply)
       (refuse! "Invalid bind reply from the extension." {}))
     (when-let [prompt (get reply "prompt")]
       (when (> (alength (.getBytes ^String prompt java.nio.charset.StandardCharsets/UTF_8)) 16384)
         (refuse! "The runtime prompt exceeds 16 KiB." {}))))
   (when (some #(and (approval/workspace-grant? %) (not= % (approval/workspace-request contract)))
               (get reply "grants"))
     (refuse! "Declare the workspace grant in vis-extension.json before installation." {}))
   (if-let [requested (seq (remove approval/workspace-grant? (get reply "grants")))]
     (let [name (get contract "name")
           declared (get contract "grants")
           permission (juxt :path :mode)
           approved (into #{}
                          (comp (remove approval/workspace-grant?)
                                (map (comp permission (partial checked-grant name))))
                          declared)
           added (into []
                       (keep (fn [grant]
                               (let [checked (checked-grant name grant)]
                                 (when-not (contains? approved (permission checked))
                                   (approve-bind-grant! name grant checked approved-install? omit-unapproved?)))))
                       requested)]
       (when (seq added)
         (tel/log! {:level :info :id ::bind-grants :data {:extension name :grants added}
                    :msg "Extension requested filesystem grants at bind."}))
       (assoc contract "grants" (into (vec declared) (distinct added))))
     contract)))

(defn checked-bound!
  "Check the exported IDs. Every declared tool must be present."
  [declaration reply]
  (let [bound (set (get reply "bound"))
        tools (into #{} (map (fn [[group tool]] (contract/tool-id group (get tool "id"))))
                    (contract/tools declaration))
        callbacks (set (contract/callbacks declaration))
        missing (sort (remove bound tools))
        unknown (sort (remove (into (into tools callbacks) contract/runtime-callbacks) bound))]
    (when (seq missing)
      (refuse! (str "The runtime did not bind these tools: " (str/join ", " missing) ".")
               {:missing-tools missing}))
    (when (seq unknown)
      (refuse! (str "The runtime bound unknown IDs: " (str/join ", " unknown) ".")
               {:unknown-ids unknown}))
    (set/difference bound tools)))

(defn bound-network-ids
  "Keep the declaration index as the call ID, even if an earlier row is absent."
  [declaration bound]
  (into [] (filter bound) (map #(contract/callback-id "network_filters" %)
                              (range (count (get declaration "network_filters"))))))

(defn bound-contract
  "Remove callbacks not bound by this runtime. Leave non-callback data intact."
  [declaration bound implicit?]
  (let [project-rows (fn [m [section field]]
                       (if (contains? m section)
                         (update m section #(filterv (fn [row]
                                                      (if-let [id (contract/row-callback-id section field row)]
                                                        (contains? bound id)
                                                        true)) %))
                         m))
        environments (reduce (fn [m id]
                               (cond
                                 (contains? bound id) (cond-> m implicit? (update id #(or % true)))
                                 (map? (get m id)) (dissoc m id)
                                 :else m))
                             declaration contract/runtime-callbacks)]
    (cond-> (reduce project-rows environments contract/row-callback-fields)
      (contains? declaration "providers")
      (update "providers"
              (fn [rows]
                (mapv (fn [{:strs [id callbacks] :as row}]
                        (if (some? callbacks)
                          (assoc row "callbacks" (into {} (filter (fn [[slot _]]
                                                                     (bound (str "providers/" id "/" slot)))) callbacks))
                          row)) rows)))

      (contains? declaration "settings")
      (update "settings"
              (fn [rows]
                (mapv (fn [{:strs [id] :as row}]
                        (let [keep? #(bound (str "settings/" id "/" %))
                              read? (keep? "read")
                              write? (keep? "write")]
                          (when (not= (boolean read?) (boolean write?))
                            (refuse! (str "Bind both read and write for setting " id " in the same runtime.")
                                     {:setting id}))
                          (apply dissoc row (remove keep? contract/setting-callback-fields)))) rows)))

      (contains? declaration "network_filters")
      (update "network_filters"
              #(into [] (keep-indexed (fn [i row]
                                        (when (bound (contract/callback-id "network_filters" i)) row))) %)))))

(defn with-bind-prompt
  "Append the bind reply's text to the common prompt for sessions of this runtime."
  [spec prompt-key runtime-id prompt]
  (cond-> spec
    (not-empty prompt)
    (update prompt-key
            (fn [prior]
              (fn [env]
                (str/join "\n\n" (keep not-empty [(if (fn? prior) (prior env) prior)
                                              (when (= runtime-id (:runtime-id env)) prompt)])))))))

(defn- grant-finding
  [name {:keys [path mode reason]}]
  {:level :info :check-id ::filesystem-grant
   :message (str "Extension '" name "' grants " (case mode :read "read" :read-write "read_write")
                 " access to " (wire/json-str path) " (" reason ").")})

(defn registry-spec
  "Combine the shared fields with contributions that bind callbacks in the runtime."
  [contract {:keys [source-ns alias kind]} contributions]
  (let [{:strs [name description version env grants skills]}
        contract

        checked
        (into []
              (comp (remove approval/workspace-grant?) (map (partial checked-grant name)))
              grants)]

    (cond-> (assoc contributions
              :ext/name name
              :ext/description description
              :ext/source-nses [source-ns]
              :ext/env (mapv #(hash-map :name % :required? true) env)
              :ext/grants checked)
      (seq checked)
      (update :ext/doctor-fn
              (fn [prior]
                (fn [environment]
                  (into (vec (when prior (prior environment))) (map (partial grant-finding name)) checked))))

      kind
      (assoc :ext/kind kind)

      alias
      (assoc-in [:ext/engine :ext.engine/alias] alias)

      version
      (assoc :ext/version version)

      (seq skills)
      (assoc :extension/skills skills))))
