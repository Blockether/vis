(ns com.blockether.vis.contract.extension-declaration
  "Project a Babashka export to the shared package descriptor. Runs in the host and the worker."
  (:require [clojure.string :as str]))

(def entry "babashka/extension.bb")

(def config "babashka/bb.edn")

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

(defn- fail! [value message] (throw (ex-info message {:span (meta value)})))

(defn- name-text [value] (if (keyword? value) (subs (str value) 1) value))

(defn- field-name
  [value]
  (cond (string? value) value
        (and (keyword? value) (not (namespace value))) (case value
                                                         :async?
                                                         "is_async"

                                                         :saveable?
                                                         "saveable"

                                                         :secret?
                                                         "is_secret"

                                                         (str/replace (name value) "-" "_"))
        :else (fail! value "Use keyword or string keys in declaration fields.")))

(defn- object
  [value key-fn value-fn]
  (when-not (map? value) (fail! value "Use a literal map."))
  (reduce-kv (fn [out k v]
               (let [field (key-fn k)]
                 (when (contains? out field)
                   (fail! value (str "Duplicate declaration key " field ".")))
                 (assoc out field (value-fn field v))))
             {}
             value))

(defn- rows
  [value f]
  (when-not (vector? value) (fail! value "Use a literal vector."))
  (mapv f value))

(defn- literal
  [value key-fn keyword-fn child-fn]
  (cond (map? value) (object value key-fn child-fn)
        (vector? value) (rows value #(child-fn nil %))
        (keyword? value) (keyword-fn value)
        (or (nil? value) (boolean? value) (string? value) (integer? value)) value
        (and (number? value) (not (ratio? value)) (Double/isFinite (double value))) (double value)
        :else (fail! value "Use literal JSON data in the extension declaration.")))

(defn- json-data
  "Keep the exact spelling of JSON data and JSON Schema keys."
  [value]
  (let [spelling #(if (keyword? %) (subs (str %) 1) %)]
    (literal value
             (fn [k]
               (let [key (spelling k)]
                 (when-not (string? key) (fail! value "Use string or keyword keys in JSON data."))
                 key))
             spelling
             (fn [_ v]
               (json-data v)))))

(declare metadata-data)

(defn- field-data
  [field value]
  (if (#{"result" "default" "choices" "editor_options"} field)
    (json-data value)
    (metadata-data value)))

(defn- metadata-data [value] (literal value field-name field-name field-data))

(defn- project-tool
  [handler-info handlers group value]
  (let [fields
        (object value
                field-name
                (fn [k v]
                  (if (= k "fn") v (field-data k v))))

        handler
        (get fields "fn")

        {:keys [name doc]}
        (handler-info handler value)

        id
        (tool-id group (get fields "id"))]

    (when (contains? fields "handler") (fail! value "Use :fn #'handler, not :handler."))
    (vswap! handlers assoc id handler)
    (cond-> (assoc (dissoc fields "fn") "handler" name)
      (and (not (contains? fields "doc")) (some? doc))
      (assoc "doc" doc))))

(defn callback-id
  "The worker RPC ID of a callback. Callback IDs and tool IDs do not share a table."
  ([kind] kind)
  ([kind id] (str kind "/" id)))

(defn- project-callback
  [handler-info callbacks kind key-field value & [infer-doc?]]
  (let [fields
        (object value
                field-name
                (fn [k v]
                  (case k
                    "fn"
                    v

                    "phase"
                    (name-text v)

                    "ops"
                    (rows v name-text)

                    "name"
                    (name-text v)

                    (field-data k v))))

        handler
        (get fields "fn")

        {:keys [name doc]}
        (handler-info handler value)

        id
        (if key-field (callback-id kind (get fields key-field)) (callback-id kind))]

    (when (contains? fields "handler") (fail! value "Use :fn #'handler, not :handler."))
    (vswap! callbacks assoc id handler)
    (cond-> (assoc (dissoc fields "fn") "handler" name)
      (and (not (false? infer-doc?)) key-field (not (contains? fields "doc")) (some? doc))
      (assoc "doc" doc))))

(defn- bind-handler
  [handler-info callbacks kind key handler row]
  (let [{:keys [name]}
        (handler-info handler row)

        id
        (callback-id kind key)]

    (vswap! callbacks assoc id handler)
    name))

(defn- project-slots
  [handler-info callbacks kind key-field slots value]
  (let [fields
        (object value
                field-name
                (fn [_ v]
                  v))

        id
        (field-data key-field (get fields key-field))]

    (reduce-kv (fn [m k v]
                 (assoc m
                   k (if (contains? slots k)
                       (bind-handler handler-info callbacks (callback-id kind id) k v value)
                       (field-data k v))))
               {}
               fields)))

(defn- project-provider
  [handler-info callbacks value]
  (let [fields
        (object value
                field-name
                (fn [_ v]
                  v))

        id
        (field-data "id" (get fields "id"))]

    (reduce-kv
      (fn [m k v]
        (assoc m
          k (if (= "callbacks" k)
              (object
                v
                field-name
                #(bind-handler handler-info callbacks (callback-id "providers" id) %1 %2 value))
              (field-data k v))))
      {}
      fields)))

(defn project
  "Return the JSON descriptor and a local handler table. HANDLER-INFO checks one handler value."
  [form ns-name handler-info]
  (when-not (and (map? form) (= #{:vis/extension} (set (keys form))))
    (fail! form "Use {:vis/extension {...}} as the last form."))
  (let [handlers
        (volatile! {})

        callbacks
        (volatile! {})

        body
        (:vis/extension form)

        contract
        (object
          body
          field-name
          (fn [k v]
            (case k
              "$defs"
              (json-data v)

              "tools"
              (rows v #(project-tool handler-info handlers nil %))

              ("activation" "context" "prompt")
              (project-callback handler-info callbacks k nil v)

              "hooks"
              (rows v #(project-callback handler-info callbacks k "id" %))

              "slash_commands"
              (rows v #(project-callback handler-info callbacks k "name" %))

              "apps"
              (rows v #(project-callback handler-info callbacks k "key" % false))

              "app_actions"
              (rows v #(project-callback handler-info callbacks k "id" % false))

              "automations"
              (rows v #(project-callback handler-info callbacks k "key" %))

              "network_filters"
              (mapv (fn [row index]
                      (project-callback handler-info callbacks (callback-id k index) nil row))
                    (rows v identity)
                    (range))

              "providers"
              (rows v #(project-provider handler-info callbacks %))

              "settings"
              (rows v
                    #(project-slots handler-info callbacks k "id" #{"read" "write" "on_change"} %))

              "groups"
              (rows v
                    (fn [group]
                      (let [fields
                            (object group
                                    field-name
                                    (fn [_ v]
                                      v))

                            ns-id
                            (metadata-data (get fields "namespace"))]

                        (object fields
                                identity
                                (fn [k v]
                                  (if (= k "methods")
                                    (rows v #(project-tool handler-info handlers ns-id %))
                                    (metadata-data v)))))))

              (metadata-data v))))

        implementations
        (get contract "implementations" {})]

    (when (contains? contract "contract_version")
      (fail! body "The Babashka declaration implies contract version 2."))
    (when-not (and (map? implementations) (not (contains? implementations "babashka")))
      (fail! body "The Babashka declaration implies the Babashka implementation."))
    {:contract (-> (merge {"tools" []} contract)
                   (assoc "contract_version" 2
                          "implementations" (assoc implementations
                                              "babashka" {"entry" entry "ns" ns-name})))
     :handlers @handlers
     :callbacks @callbacks}))
