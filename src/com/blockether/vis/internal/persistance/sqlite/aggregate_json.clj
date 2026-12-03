(ns com.blockether.vis.internal.persistance.sqlite.aggregate-json
  "JSON for extension aggregate identifiers and Python state. Object keys in
   identifiers are sorted because SQLite uses text equality for lookups."
  (:require [charred.api :as json]
            [com.blockether.vis.internal.persistance.codec :refer [->kw]]))

(def python-state-kind "py-state")

(defn- object-key [k] (if (nil? k) "null" (->kw k)))

(defn- write-json [value] (json/write-json-str value :escape-slash false :escape-unicode false))

(defn- json-value
  [x]
  (cond (map? x) (reduce-kv (fn [m k v]
                              (let [key (object-key k)]
                                (when (contains? m key)
                                  (throw (ex-info "Two object keys have the same JSON spelling"
                                                  {:type
                                                   :persistance/aggregate-json-key-conflict})))
                                (assoc m key (json-value v))))
                            (sorted-map)
                            x)
        (set? x) (->> x
                      (map json-value)
                      (sort-by write-json)
                      vec)
        (sequential? x) (mapv json-value x)
        (or (keyword? x) (symbol? x) (char? x) (uuid? x)) (->kw x)
        (or (and (float? x) (not (Double/isFinite (double x)))) (ratio? x))
        (throw (ex-info "This number has no exact JSON representation"
                        {:type :persistance/aggregate-json-value}))
        (or (nil? x) (string? x) (boolean? x) (number? x)) x
        :else (throw (ex-info "This value has no JSON representation"
                              {:type :persistance/aggregate-json-value}))))

(defn encode
  "Write JSON with plain keyword names and sorted object keys."
  [value]
  (write-json (json-value value)))

(defn decode
  "Read JSON without changing strings to keywords."
  [text]
  (when text (json/read-json text)))
