(ns com.blockether.vis.contract.extension-result
  "Check references from tool results to the package's named schemas."
  (:require [clojure.string :as str]
            [com.blockether.vis.contract.extension-declaration :as declaration]
            [com.blockether.vis.contract.wire :as wire]))

(def ^:private prefix "#/$defs/")

(defn- package-ref? [value] (and (string? value) (str/starts-with? value prefix)))

(defn- children
  [schema {single "single" array "array" mappings "map"}]
  (concat (keep schema single) (mapcat schema array) (mapcat #(vals (get schema %)) mappings)))

(defn schema-nodes
  "The root and its subschemas, but not data values such as `const` or `examples`."
  [shape schema descend?]
  (tree-seq map?
            (fn [node]
              (concat (children node (get shape "same"))
                      (when descend? (children node (get shape "other")))))
            schema))

(defn- refs
  [shape schema descend?]
  (filter package-ref? (map #(get % "$ref") (schema-nodes shape schema descend?))))

(defn- ref-name [ref] (subs ref (count prefix)))

(defn- ref-text [ref] (str/replace (wire/json-str ref) "\\/" "/"))

(defn- reference-cycle
  [graph]
  (let [done (volatile! #{})]
    (letfn [(visit [name active]
              (when-not (contains? @done name)
                (or (some (fn [ref]
                            (let [target (ref-name ref)]
                              (if (contains? active target)
                                [name ref]
                                (visit target (conj active target)))))
                          (get graph name))
                    (do (vswap! done conj name) nil))))]
      (some #(visit % #{%}) (sort (keys graph))))))

(defn problem
  "The first missing package reference or cycle, after schema shape validation."
  [shape contract]
  (let [defs
        (get contract "$defs")

        rows
        (concat (map (fn [[group {:strs [id result]}]]
                       [(str "Tool " (declaration/tool-id group id)) result])
                     (declaration/tools contract))
                (map (fn [[name schema]]
                       [(str "Definition " name) schema])
                     (sort-by key defs)))]

    (or (some (fn [[owner schema]]
                (some (fn [ref]
                        (when-not (contains? defs (ref-name ref))
                          (str owner " has no package definition for " (ref-text ref) ".")))
                      (refs shape schema true)))
              rows)
        (when-let [[name ref] (reference-cycle (update-vals (or defs {}) #(refs shape % false)))]
          (str "Definition " name " has a reference cycle at " (ref-text ref) ".")))))

(defn anchor
  "Use `base` for package refs even inside an embedded schema with its own `$id`."
  [shape schema base]
  (if-not (map? schema)
    schema
    (let [step #(anchor shape % base)]
      (reduce (fn [schema {single "single" array "array" mappings "map"}]
                (letfn [(rewrite [schema keys f]
                          (reduce (fn [schema key]
                                    (if (contains? schema key) (update schema key f) schema))
                                  schema
                                  keys))]
                  (-> schema
                      (rewrite single step)
                      (rewrite array #(mapv step %))
                      (rewrite mappings #(update-vals % step)))))
              (cond-> schema
                (package-ref? (get schema "$ref"))
                (update "$ref" #(str base %)))
              (vals shape)))))
