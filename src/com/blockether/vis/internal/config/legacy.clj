(ns com.blockether.vis.internal.config.legacy
  "Migrate names from earlier configuration files before contract validation.")

(defn- runtime-map?
  [owner]
  (or (not (contains? owner "runtime_settings")) (map? (get owner "runtime_settings"))))

(defn- move-group
  [config group]
  (if (contains? config group)
    (let [path
          ["runtime_settings" group]

          old
          (get config group)

          new
          (get-in config path)]

      (cond-> (dissoc config group)
        (runtime-map? config)
        (assoc-in path (if (and (map? old) (map? new)) (merge old new) (get-in config path old)))))
    config))

(defn- move-root-alias
  [entry group old-key]
  (if (and (map? entry) (contains? entry old-key))
    (let [settings
          (get-in entry ["runtime_settings" group] ::missing)

          path
          ["runtime_settings" group "root_alias"]]

      (cond-> (dissoc entry old-key)
        (and (runtime-map? entry) (or (= ::missing settings) (map? settings)))
        (assoc-in path (get-in entry path (get entry old-key)))))
    entry))

(defn migrate
  "Move legacy runtime settings into isolated maps. New values win over old values."
  [config {:strs [group root_alias_key]}]
  (if-not group
    config
    (let [roots (get-in config ["workspace" "filesystem"])]
      (cond-> (move-group config group)
        (and root_alias_key
             (vector? roots)
             (some #(and (map? %) (contains? % root_alias_key)) roots))
        (assoc-in ["workspace" "filesystem"]
          (mapv #(move-root-alias % group root_alias_key) roots))))))
