(ns com.blockether.vis.internal.extension.result
  "Compile and check tool result schemas without fetching remote resources."
  (:require [clojure.string :as str]
            [com.blockether.skjema.core :as skjema]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.extension-result :as contract]))

(defn- schema-documents
  [shape schemas]
  (letfn [(refs [doc]
            (into #{}
                  (comp (mapcat #(keep % ["$ref" "$dynamicRef"]))
                        (keep #(document/ref-document (if (str/includes? % "#") % (str % "#")))))
                  (filter map? (contract/schema-nodes shape doc true))))]
    (loop [pending
           (into #{} (mapcat refs) schemas)

           registry
           {}]

      (if-let [name (first pending)]
        (if (contains? registry name)
          (recur (next pending) registry)
          (let [doc (document/schema-document name)]
            (recur (into (vec (rest pending)) (refs doc)) (assoc registry name doc))))
        (into {} (map (juxt #(get % "$id") identity)) (vals registry))))))

(def ^:private package-base "https://vis.blockether.com/schema/extension-package")

(defn compile-result
  "Compile one result schema with explicit access to this package's definitions."
  [defs result]
  (let [schema
        (document/schema-document "extension")

        shape
        (get schema "x-vis-result-schema-children")

        result
        (contract/anchor shape result package-base)

        definitions
        (update-vals (or defs {}) #(contract/anchor shape % package-base))

        package
        {"$id" package-base "$defs" definitions}

        registry
        (cond-> (schema-documents shape [result package])
          (seq definitions)
          (assoc package-base package))]

    (skjema/compile-schema result
                           {:base (get schema "$id") :registry registry :format-assertion true})))

(defn check!
  "Return the result value, or throw an error that names the tool and the violated rule."
  [validator label value data]
  (when-let [explanation (skjema/explain validator value)]
    (throw (ex-info (str label
                         " returned a value outside its result schema: "
                         (document/explain-text explanation value))
                    data)))
  value)

(defn result-check
  "Build the private result check for a registered Python tool."
  [defs result]
  (let [validator (compile-result defs result)]
    (with-meta (partial check! validator) {::contract [defs result]})))
