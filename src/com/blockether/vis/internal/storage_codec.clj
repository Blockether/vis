(ns com.blockether.vis.internal.storage-codec
  "Versioned JSON for stored values. See the contract schema `codec.json`."
  (:require [charred.api :as json]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.zstd :as zstd])
  (:import (java.math BigDecimal BigInteger)
           (java.nio.charset StandardCharsets)
           (java.time Duration
                      Instant
                      LocalDate
                      LocalDateTime
                      LocalTime
                      OffsetDateTime
                      OffsetTime
                      Period
                      Year
                      YearMonth
                      ZoneId
                      ZonedDateTime)
           (java.util Arrays Base64 Date UUID)))

(set! *warn-on-reflection* true)

(def ^:private magic (.getBytes "VISJ1" StandardCharsets/US_ASCII))

(defn framed?
  "True for the version 1 JSON frame prefix."
  [data]
  (and (bytes? data)
       (>= (alength ^bytes data) (alength ^bytes magic))
       (Arrays/equals ^bytes data 0 (alength ^bytes magic) ^bytes magic 0 (alength ^bytes magic))))

(defn- tagged [tag v] {"$vis" tag "value" v})

(declare pack-value unpack-value)

(defn- sort-packed
  "Sort packed items by JSON. Compute the key of each item once."
  [pack items]
  (if (< (count items) 2)
    (mapv pack items)
    (->> items
         (map (fn [item] (let [packed (pack item)] [(wire/canonical-json-str packed) packed])))
         (sort-by first)
         (mapv second))))

(defn- pack-map
  [m]
  (let [pairs
        (mapv (fn [[k v]]
                [(if (keyword? k) (subs (str k) 1) k) v])
              m)

        key-text
        (mapv first pairs)

        keywords
        (into [] (comp (filter keyword?) (map #(subs (str %) 1))) (keys m))]

    (if (and (every? string? key-text)
             (every? #(= % (keyword (subs (str %) 1))) (filter keyword? (keys m)))
             (= (count key-text) (count (set key-text))))
      (let [object (into (sorted-map)
                         (map (fn [[k v]]
                                [k (pack-value v)]))
                         pairs)]
        (if (and (empty? keywords) (not (contains? object "$vis")))
          object
          (tagged "map" {"keys" (sort keywords) "object" object})))
      (tagged "entries" (sort-packed (fn [[k v]] [(pack-value k) (pack-value v)]) m)))))

(defn- pack-value
  [x]
  (cond (some? (meta x)) (tagged "metadata" [(pack-value (meta x)) (pack-value (with-meta x nil))])
        (or (nil? x) (boolean? x) (string? x) (instance? Long x)) x
        (keyword? x) (tagged "keyword" [(namespace x) (name x)])
        (symbol? x) (tagged "symbol" [(namespace x) (name x)])
        (bytes? x) (tagged "bytes" (.encodeToString (Base64/getEncoder) ^bytes x))
        (uuid? x) (tagged "uuid" (str x))
        (char? x) (tagged "char" (int x))
        (instance? Instant x) (tagged "instant" (str x))
        (= Date (class x)) (tagged "date-millis" (.getTime ^Date x))
        (instance? LocalDate x) (tagged "local-date" (str x))
        (instance? LocalTime x) (tagged "local-time" (str x))
        (instance? LocalDateTime x) (tagged "local-date-time" (str x))
        (instance? OffsetTime x) (tagged "offset-time" (str x))
        (instance? OffsetDateTime x) (tagged "offset-date-time" (str x))
        (instance? ZonedDateTime x) (tagged "zoned-date-time" (str x))
        (instance? ZoneId x) (tagged "zone" (str x))
        (instance? Duration x) (tagged "duration" (str x))
        (instance? Period x) (tagged "period" (str x))
        (instance? Year x) (tagged "year" (str x))
        (instance? YearMonth x) (tagged "year-month" (str x))
        (instance? Integer x) (tagged "i32" x)
        (instance? Short x) (tagged "i16" x)
        (instance? Byte x) (tagged "i8" x)
        (instance? Double x) (tagged "f64"
                                     (Long/toUnsignedString (Double/doubleToRawLongBits x) 16))
        (instance? Float x) (tagged "f32" (Integer/toUnsignedString (Float/floatToRawIntBits x) 16))
        (instance? BigInteger x) (tagged "bigint" (str x))
        (instance? clojure.lang.BigInt x) (tagged "bigint" (str x))
        (decimal? x) (tagged "decimal" (str x))
        (ratio? x) (tagged "ratio" [(str (numerator x)) (str (denominator x))])
        (record? x) (throw (ex-info "A record has no store codec" {:value-type (str (class x))}))
        (instance? clojure.lang.PersistentQueue x) (tagged "queue" (mapv pack-value x))
        (map-entry? x) (tagged "entry" (mapv pack-value x))
        (sorted? x) (tagged (if (set? x) "sorted-set" "sorted-map")
                            (if (set? x) (mapv pack-value x) (pack-map x)))
        (map? x) (pack-map x)
        (set? x) (tagged "set" (sort-packed pack-value x))
        (vector? x) (mapv pack-value x)
        (sequential? x) (tagged "list" (mapv pack-value x))
        :else (throw (ex-info (str "Value has no store codec: " (.getName (class x)))
                              {:value-type (.getName (class x))}))))

(defn- unpack-map
  [obj keywords]
  (into {}
        (map (fn [[k v]]
               [(if (contains? keywords k) (keyword k) k) (unpack-value v)]))
        obj))

(defn- unpack-value
  [x]
  (cond (vector? x) (mapv unpack-value x)
        (not (map? x)) x
        (not (contains? x "$vis")) (unpack-map x nil)
        :else
        (let [v (get x "value")]
          (case (get x "$vis")
            "metadata"
            (with-meta (unpack-value (second v)) (unpack-value (first v)))

            "map"
            (unpack-map (get v "object") (set (get v "keys")))

            "entries"
            (into {} (map unpack-value) v)

            "keyword"
            (apply keyword v)

            "symbol"
            (apply symbol v)

            "bytes"
            (.decode (Base64/getDecoder) ^String v)

            "uuid"
            (UUID/fromString v)

            "char"
            (char v)

            "i32"
            (int v)

            "i16"
            (short v)

            "i8"
            (byte v)

            "f64"
            (Double/longBitsToDouble (Long/parseUnsignedLong v 16))

            "f32"
            (Float/intBitsToFloat (Integer/parseUnsignedInt v 16))

            "bigint"
            (BigInteger. ^String v)

            "decimal"
            (BigDecimal. ^String v)

            "ratio"
            (/ (BigInteger. ^String (first v)) (BigInteger. ^String (second v)))

            "instant"
            (Instant/parse v)

            "date-millis"
            (Date. (long v))

            "local-date"
            (LocalDate/parse v)

            "local-time"
            (LocalTime/parse v)

            "local-date-time"
            (LocalDateTime/parse v)

            "offset-time"
            (OffsetTime/parse v)

            "offset-date-time"
            (OffsetDateTime/parse v)

            "zoned-date-time"
            (ZonedDateTime/parse v)

            "zone"
            (ZoneId/of v)

            "duration"
            (Duration/parse v)

            "period"
            (Period/parse v)

            "year"
            (Year/parse v)

            "year-month"
            (YearMonth/parse v)

            "entry"
            (clojure.lang.MapEntry/create (unpack-value (first v)) (unpack-value (second v)))

            "queue"
            (into clojure.lang.PersistentQueue/EMPTY (map unpack-value) v)

            "set"
            (into #{} (map unpack-value) v)

            "sorted-set"
            (into (sorted-set) (map unpack-value) v)

            "sorted-map"
            (into (sorted-map) (unpack-value v))

            "list"
            (apply list (map unpack-value v))

            (throw (ex-info "Unknown store value tag" {:tag (get x "$vis")}))))))

(defn json-document
  "Encode a value into the version 1 JSON document, before compression."
  ^String [value]
  (wire/canonical-json-str {"version" 1 "value" (pack-value value)}))

(defn encode-document
  "Frame the UTF-8 bytes from [[json-document]] with standard Zstandard compression."
  ^bytes [^bytes json-bytes]
  (let [data
        (zstd/compress json-bytes)

        offset
        (alength ^bytes magic)

        frame
        (Arrays/copyOf ^bytes magic (+ offset (alength data)))]

    (System/arraycopy data 0 frame offset (alength data))
    frame))

(defn encode
  "Store a UTF-8 JSON document after `VISJ1` and standard Zstandard compression."
  ^bytes [value]
  (encode-document (.getBytes (json-document value) StandardCharsets/UTF_8)))

(defn decode
  "Decode the framed document. SQL NULL is not a frame and returns nil."
  ([frame] (decode frame Integer/MAX_VALUE))
  ([^bytes frame max-size]
   (when frame
     (when-not (framed? frame) (throw (ex-info "Unknown store codec frame" {})))
     (let [^bytes data
           (zstd/decompress frame (alength ^bytes magic) max-size)

           doc
           (json/read-json (String. data StandardCharsets/UTF_8))]

       (when-not (and (= 1 (get doc "version")) (contains? doc "value"))
         (throw (ex-info "Invalid store codec document" {})))
       (unpack-value (get doc "value"))))))
