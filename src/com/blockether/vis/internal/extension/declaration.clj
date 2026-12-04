(ns com.blockether.vis.internal.extension.declaration
  "Adapt a validated extension declaration to the engine registry."
  (:require [clojure.string :as str]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.extension-declaration :as contract]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.sandbox.policy :as security-policy]))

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
    (check-unique! "tool group namespace" (map #(get % "namespace") (get contract "groups")))
    (check-unique! "setting ID" (map #(get % "id") (get contract "settings")))
    (check-unique! "skill path" (map #(if (string? %) % (get % "path")) (get contract "skills")))
    (doseq [[_ {:strs [id parameters]}] tools]
      (check-unique! (str "parameter or alias for " id)
                     (mapcat #(cons (get % "name") (get % "aliases")) parameters))))
  contract)

(defn registry-spec
  "Combine the shared fields with contributions that bind callbacks in the runtime."
  [contract {:keys [source-ns alias kind]} contributions]
  (let [{:strs [name description version env grants skills]}
        contract

        protected
        {:home (System/getProperty "user.home") :vis-home (config/config-dir)}]

    (cond-> (assoc contributions
              :ext/name name
              :ext/description description
              :ext/kind kind
              :ext/source-nses [source-ns]
              :ext/env (mapv #(hash-map :name % :required? true) env)
              :ext/grants (mapv #(security-policy/extension-grant name % protected) grants))
      alias
      (assoc-in [:ext/engine :ext.engine/alias] alias)

      version
      (assoc :ext/version version)

      (seq skills)
      (assoc :extension/skills skills))))
