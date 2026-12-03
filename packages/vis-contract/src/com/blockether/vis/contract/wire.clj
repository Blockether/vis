(ns com.blockether.vis.contract.wire
  "Canonical value and JSON codecs shared by Core, the gateway and every SDK.

   This namespace is a pure deterministic boundary: it performs no transport,
   filesystem, process or lifecycle work. Engine EDN becomes total JSON data;
   in-process readers receive exactly the shape a remote JSON reader receives."
  (:require [charred.api :as json]
            [clojure.string :as str])
  (:import (charred JSONWriter)
           (java.io StringWriter)
           (java.util.function BiConsumer)))

(defn wire-key
  "Keyword/symbol map key -> snake_case string. A boolean-style `foo?` key
   becomes `is_foo` (already-`is-` prefixed keys just drop the `?`). String
   keys (fact keys, scope strings, file paths) pass VERBATIM - rewriting
   them could corrupt user data that legitimately contains hyphens. ANY
   other key (the number/boolean/nil keys a decoded JSON or Python value can
   carry into a tool result) is rendered to its JSON key spelling: JSON has
   no non-string keys, and leaving one unrendered makes the whole event
   unencodable - which kills the transport, not just the field."
  [k]
  (cond (or (keyword? k) (symbol? k))
        (let [n
              (name k)

              n
              (if (str/ends-with? n "?")
                (let [base (subs n 0 (dec (count n)))]
                  (if (str/starts-with? base "is-") base (str "is-" base)))
                n)]

          (str/replace n "-" "_"))
        (string? k) k
        (nil? k) "null"
        :else (str k)))

(defn engine-key
  "Wire key -> engine keyword: THE inverse of [[wire-key]], and the only one.
   `is_foo` -> `:is-foo`, `foo_bar` -> `:foo-bar`.

   It is total only because the engine spells a boolean `:is-foo` and never
   `:foo?`: [[wire-key]] collapses BOTH spellings onto `is_foo`, so while a
   `:foo?` key exists no rule can tell which one a wire key came from. That
   ambiguity is why every inbound seam used to grow its own hand-written list of
   exceptions, and why forgetting one entry was silent. A FOREIGN contract that
   insists on `?` (svar's `:tool-call?`) maps through its own named table at its
   own seam — never by convention here."
  [k]
  (keyword (str/replace (if (keyword? k) (name k) (str k)) "_" "-")))

(defn- throw-key-collision!
  [x key-fn]
  (reduce (fn [seen k]
            (let [key (key-fn k)]
              (when (contains? seen key)
                (throw (ex-info (str "Ambiguous wire key " key) {:type :wire/key-collision :key key})))
              (conj seen key)))
          #{}
          (keys x)))

(defn ->engine
  "Convert a typed wire value into the engine's keyword-keyed shape. Values
   are never re-typed. Do not use this on dictionaries with user-defined keys;
   keep their decoded JSON keys. Ambiguous key spellings throw."
  [x]
  (cond (map? x) (let [result (persistent! (reduce-kv (fn [m k v]
                                                         (assoc! m (engine-key k) (->engine v)))
                                                       (transient {})
                                                       x))]
                   (when-not (= (count x) (count result)) (throw-key-collision! x engine-key))
                   result)
        (sequential? x) (mapv ->engine x)
        :else x))

(defn ->wire
  "Convert an engine value into JSON-encodable data. String dictionary keys
   keep their spelling. If two keys have the same JSON spelling, throw."
  [x]
  (cond (map? x) (let [result (persistent! (reduce-kv (fn [m k v]
                                                         (assoc! m (wire-key k) (->wire v)))
                                                       (transient {})
                                                       x))]
                   ;; A second walk is needed only when keys collapsed.
                   (when-not (= (count x) (count result)) (throw-key-collision! x wire-key))
                   result)
        (coll? x) (mapv ->wire x)
        (keyword? x) (if-let [kns (namespace x)]
                       (str kns "/" (name x))
                       (name x))
        (symbol? x) (str x)
        (uuid? x) (str x)
        ;; JSON has no NaN or infinity. Check the converted value too: a ratio
        ;; or decimal can overflow to infinity. Emit null as JSON.stringify does.
        (instance? Double x) (when (Double/isFinite (double x)) x)
        (instance? Float x) (let [f (float x)]
                              (when (Float/isFinite f)
                                ;; Keep the decimal a JSON client read before conversion.
                                (Double/parseDouble (Float/toString f))))
        (or (ratio? x) (decimal? x))
        (let [d (double x)]
          (when (Double/isFinite d) d))
        (or (string? x) (number? x) (boolean? x) (nil? x)) x
        (instance? java.time.Instant x) (.toEpochMilli ^java.time.Instant x)
        (instance? java.util.Date x) (.getTime ^java.util.Date x)
        :else (str x)))

(defn canonical
  "THE canonical gateway value shape — snake_case STRING map keys, exactly
   what a remote client holds after `parse-json` ∘ `json-str`. In-process and
   remote consumers therefore read the same role-labelled messages and typed
   content blocks.

   Invariant: `(canonical x)` equals `(parse-json (json-str x))`."
  [x]
  (->wire x))

(def ^:private json-object-writer
  (reify
    BiConsumer
      (accept [_ writer value] (json/default-object-writer writer value))))

(defn write-canonical-json!
  "Write data from [[canonical]] or [[parse-json]] without converting it again.
   Flush the supplied writer but do not close it."
  [^java.io.Writer out x]
  (let [writer (JSONWriter. out true true true nil json-object-writer)]
    (.writeObject writer x)
    (.flush writer)))

(defn canonical-json-str
  "Encode a value that is already in the canonical wire shape, without walking
   it again. Callers must supply data returned by [[canonical]] or [[parse-json]];
   this function does not normalize arbitrary engine values."
  ^String [x]
  ;; The sink is already in memory; Charred's convenience writer adds a redundant buffer.
  (let [out (StringWriter.)]
    (write-canonical-json! out x)
    (.toString out)))

(defn json-str
  "Encode any engine value as a JSON string via [[->wire]]."
  ^String [x]
  (canonical-json-str (->wire x)))

(defn ordered-json-str
  "Encode a value for content identity. Sort object keys and set elements at
   every level. Array order is unchanged. Uses the same values and key spellings
   as [[json-str]]."
  ^String [x]
  (letfn [(ordered [v]
            (cond (map? v) (let [result (reduce-kv (fn [m k item]
                                                     (assoc m (wire-key k) (ordered item)))
                                                   (sorted-map)
                                                   v)]
                             (when-not (= (count v) (count result)) (throw-key-collision! v wire-key))
                             result)
                  (set? v) (->> v (map ordered) (sort-by canonical-json-str) vec)
                  (coll? v) (mapv ordered v)
                  :else (->wire v)))]
    (canonical-json-str (ordered x))))

(defn parse-json
  "Parse a JSON string into the canonical wire shape: snake_case STRING map
   keys, identical to [[canonical]]. Returns nil on blank or malformed input
   (callers map that to 400)."
  [^String s]
  (when-not (str/blank? s) (try (json/read-json s) (catch Throwable _ nil))))
