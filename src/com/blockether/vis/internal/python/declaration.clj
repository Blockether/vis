(ns com.blockether.vis.internal.python.declaration
  "Bind declaration callback IDs to the existing Python callback adapters."
  (:require [com.blockether.vis.contract.extension-ids :as ids]
            [com.blockether.vis.contract.toggle :as toggle-contract]
            [com.blockether.vis.internal.extension.declaration :as declaration]
            [com.blockether.vis.internal.extension.result :as result-schema]))

(defn- callable [id] {"__vis_callable__" id})

(defn- bind-field
  [row key]
  (cond-> row
    (get row key)
    (update key callable)))

(defn- handler->
  [row key]
  (-> row
      (dissoc "handler")
      (assoc key (callable (get row "handler")))))

(defn- symbol-row
  [defs group {:strs [id contract result] :as tool}]
  (let [parameters (get contract "parameters")]
    (cond-> (-> tool
                (dissoc "id" "parameters" "result")
                (assoc "fn" (callable (str "tool:" (ids/tool-id group id)))
                       "name" id
                       "marker" "symbol"
                       "params" (into []
                                      (comp (filter #(#{"positional_only" "positional_or_keyword"}
                                                       (get % "kind")))
                                            (map #(get % "name")))
                                      parameters)
                       "varargs" (boolean (some #(= "var_positional" (get % "kind")) parameters))))
      (not= true result)
      (assoc :result-check (result-schema/result-check defs result)))))

(defn- app-fields
  [reg {:strs [placement handler] :as row}]
  (assoc reg (str placement "_app") (assoc (dissoc row "placement" "handler") "open" handler)))

(defn registration
  "Validate the JSON declaration before binding any callbacks."
  [contract reply]
  (when (some? contract)
    (let [{:strs [tools groups activation context prompt hooks slash_commands keybindings
                  settings apps automations providers network_filters prompt_audience]}
          (cond-> (declaration/validate! contract)
            reply (declaration/bound-contract (declaration/checked-bound! contract reply) false))

          symbol-row
          (partial symbol-row (get contract "$defs"))]

      (when-not (= "python" (get contract "runtime"))
        (throw (ex-info "A Python worker must return a Python declaration." {})))
      (cond-> (-> (select-keys contract ["name" "description" "version" "alias" "env" "grants"])
                  (assoc
                    "kind" (get contract "category")
                    "app_hook" (callable "app_hook")
                    "symbols" (into (mapv (partial symbol-row nil) tools)
                                    (map (fn [{:strs [namespace methods]}]
                                           {"marker" "namespace"
                                            "name" namespace
                                            "methods" (mapv (partial symbol-row namespace) methods)}))
                                    groups)
                    "op_hooks" (mapv #(-> %
                                          (dissoc "id")
                                          (handler-> "fn")
                                          (assoc "marker" "op_hook"))
                                     hooks)
                    "slash_commands" (mapv #(assoc (handler-> % "run") "marker" "slash")
                                           slash_commands)
                    "keybindings" (mapv #(cond-> (assoc % "marker" "keybinding") (get % "handler")
                                           (handler-> "run"))
                                        keybindings)
                    "settings" (mapv #(reduce bind-field
                                              (merge {"scopes" toggle-contract/default-scopes} %)
                                              ["on_change" "read" "write"])
                                     settings)
                    "automations" (mapv #(handler-> % "run") automations)
                    "providers" (mapv #(merge (assoc (dissoc % "callbacks") "marker" "provider")
                                              (update-vals (get % "callbacks" {}) callable))
                                      providers)
                    "network_filters" (mapv #(handler-> % "fn") network_filters))
                  (as-> reg (reduce app-fields reg apps)))
        activation
        (assoc "activation" (callable (get activation "handler")))

        context
        (assoc "ctx" (callable (get context "handler")))

        (map? prompt)
        (assoc "prompt"
          (callable (get prompt "handler")) "prompt_audience"
          (get prompt "audience"))

        (string? prompt)
        (assoc "prompt"
          prompt "prompt_audience"
          prompt_audience)))))
