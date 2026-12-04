(ns com.blockether.vis.internal.python.declaration
  "Bind declaration callback IDs to the existing Python callback adapters."
  (:require [com.blockether.vis.internal.extension.declaration :as declaration]))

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
  [{:strs [id contract] :as tool}]
  (let [parameters (get contract "parameters")]
    (-> tool
        (dissoc "id" "parameters" "result")
        (handler-> "fn")
        (assoc "name" id
               "marker" "symbol"
               "params" (into []
                              (comp (filter #(#{"positional_only" "positional_or_keyword"}
                                               (get % "kind")))
                                    (map #(get % "name")))
                              parameters)
               "varargs" (boolean (some #(= "var_positional" (get % "kind")) parameters))))))

(defn- app-fields
  [reg {:strs [placement handler] :as row}]
  (assoc reg (str placement "_app") (assoc (dissoc row "placement" "handler") "open" handler)))

(defn registration
  "Validate the JSON declaration before binding any callbacks."
  [contract]
  (when (some? contract)
    (let [{:strs [tools groups activation context prompt prompts hooks slash_commands keybindings
                  settings apps automations providers network_filters prompt_audience]}
          (declaration/validate! contract)]
      (when-not (= "python" (get contract "runtime"))
        (throw (ex-info "A Python worker must return a Python declaration." {})))
      (cond-> (-> (select-keys contract ["name" "description" "version" "alias" "env" "grants"])
                  (assoc
                    "kind" (get contract "category")
                    "app_hook" (callable "app_hook")
                    "symbols" (into (mapv symbol-row tools)
                                    (map (fn [{:strs [namespace methods]}]
                                           {"marker" "namespace"
                                            "name" namespace
                                            "methods" (mapv symbol-row methods)}))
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
                    "settings" (mapv #(reduce bind-field % ["on_change" "read" "write"]) settings)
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

        prompt
        (assoc "prompt"
          (callable (get prompt "handler")) "prompt_audience"
          (get prompt "audience"))

        (get prompts "python")
        (assoc "prompt"
          (get prompts "python") "prompt_audience"
          prompt_audience)))))
