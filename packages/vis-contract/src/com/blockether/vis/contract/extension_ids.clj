(ns com.blockether.vis.contract.extension-ids
  "Stable wire IDs for extension contributions.")

(defn tool-id
  "The worker RPC ID of a tool or a grouped method."
  [group id]
  (if group (str group "." id) id))

(defn tools
  "All callable rows as [group tool] pairs, in declaration order."
  [contract]
  (into (mapv #(vector nil %) (get contract "tools"))
        (for [{:strs [namespace methods]}
              (get contract "groups")

              method
              methods]

          [namespace method])))

(defn callback-id
  "The worker RPC ID of a callback. Callback IDs and tool IDs do not share a table."
  ([kind] kind)
  ([kind id] (str kind "/" id)))


(def runtime-callbacks
  "Optional environment callbacks whose presence is reported by the runtime."
  ["activation" "context" "prompt"])

(def row-callback-fields
  "Sections where each row supplies one named callback."
  [["hooks" "id"] ["slash_commands" "name"] ["apps" "key"]
   ["app_actions" "id"] ["automations" "key"] ["keybindings" "key"]])

(def setting-callback-fields ["read" "write" "on_change"])

(defn row-callback-id
  [kind field row]
  (when (or (not= "keybindings" kind) (contains? row "handler"))
    (callback-id kind (get row field))))

(defn callbacks
  "Return the callback IDs selected by the extension declaration."
  [declaration]
  (concat
    (filter #(map? (get declaration %)) runtime-callbacks)
    (for [[kind field] row-callback-fields
          row (get declaration kind)
          :let [id (row-callback-id kind field row)]
          :when id]
      id)
    (map-indexed (fn [n _] (callback-id "network_filters" n)) (get declaration "network_filters"))
    (for [{:strs [id callbacks]} (get declaration "providers") slot (keys callbacks)]
      (callback-id (callback-id "providers" id) slot))
    (for [{:strs [id] :as row} (get declaration "settings")
          slot setting-callback-fields :when (get row slot)]
      (callback-id (callback-id "settings" id) slot))))
