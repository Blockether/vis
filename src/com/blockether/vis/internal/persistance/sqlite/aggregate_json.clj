(ns com.blockether.vis.internal.persistance.sqlite.aggregate-json
  "JSON for extension aggregate identifiers and Python state. Object keys in
   identifiers are sorted because SQLite uses text equality for lookups."
  (:require [charred.api :as json]
            [com.blockether.vis.internal.persistance.codec :refer [->kw]]))

(def python-state-kind "py-state")

(defn- object-key [k] (if (nil? k) "null" (->kw k)))

(defn- write-json [value] (json/write-json-str value :escape-slash false :escape-unicode false))

(defn normalize
  "Convert a value to plain JSON types without changing its meaning."
  [x]
  (cond (map? x) (reduce-kv (fn [m k v]
                              (let [key (object-key k)]
                                (when (contains? m key)
                                  (throw (ex-info "Two object keys have the same JSON spelling"
                                                  {:type
                                                   :persistance/aggregate-json-key-conflict})))
                                (assoc m key (normalize v))))
                            (sorted-map)
                            x)
        (set? x) (->> x
                      (map normalize)
                      (sort-by write-json)
                      vec)
        (sequential? x) (mapv normalize x)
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
  (write-json (normalize value)))

(defn decode
  "Read JSON without changing strings to keywords."
  [text]
  (when text (json/read-json text)))
