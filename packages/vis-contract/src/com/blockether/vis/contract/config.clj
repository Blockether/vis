(ns com.blockether.vis.contract.config
  "Vis configuration vocabulary and JSON Schema validation."
  (:require [clojure.string :as str]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.contract.document :as document]))

(set! *warn-on-reflection* true)

(def ^:private schema (delay (document/schema-document "config")))

(def ^:private api-styles (get-in @schema ["$defs" "apiStyle" "oneOf"]))

(def api-style-values "Documented provider API styles." (mapv #(get % "default") api-styles))

(def api-style-aliases
  "Accepted provider API-style spelling to normalized runtime spelling."
  (into {}
        (mapcat (fn [style]
                  (map #(vector % (get style "x-vis-runtime")) (get style "enum"))))
        api-styles))

(defn definition-property-names
  "Property names declared by one object definition in the configuration schema."
  [definition]
  (some-> (get-in @schema ["$defs" definition "properties"])
          keys
          set))

(def workspace-access-values
  "Accepted workspace access spellings."
  (set (get-in @schema ["$defs" "workspaceEntry" "properties" "access" "enum"])))

(def workspace-os-values
  "Workspace host selectors."
  (set (get-in @schema ["$defs" "workspaceOs" "enum"])))

(def titling-modes
  "Session title modes."
  (set (get-in @schema ["$defs" "titling" "properties" "mode" "enum"])))

(def machine-name-max-length
  "Greatest length of a machine name."
  (get-in @schema ["$defs" "machineName" "maxLength"]))

(def runtime-values
  "Accepted IDs for new session runtimes."
  (get-in @schema ["$defs" "config" "properties" "runtime" "enum"]))

(def default-runtime
  "Runtime for new sessions without a selection."
  (get-in @schema ["$defs" "config" "properties" "runtime" "default"]))

(defn assert-runtime-id!
  "Return a valid runtime ID, or report a usage error."
  [id]
  (when-not (some #{id} runtime-values)
    (throw (ex-info (str "Invalid runtime: " (if (nil? id) "no value" (wire/json-str id))
                         ". Use " (str/join " or " runtime-values) ".")
                    {:vis/user-error true :type :config/invalid-runtime :status 400})))
  id)

(defn config-valid?
  "True when the raw string-keyed configuration satisfies the contract schema."
  [config]
  (document/valid-json? "config" "config" config))

(defn config-explain-data
  "JSON Schema errors for configuration, or nil."
  [config]
  (document/explain-json "config" "config" config))

(defn definition-valid?
  "True when raw JSON-shaped data satisfies one configuration definition."
  [definition value]
  (document/valid-json? "config" definition value))
