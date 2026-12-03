(ns worker
  (:require [cheshire.core :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [vis])
  (:import [clojure.lang LineNumberingPushbackReader]
           [java.io BufferedWriter OutputStream OutputStreamWriter PushbackReader StringReader StringWriter]
           [java.net UnixDomainSocketAddress]
           [java.nio.channels Channels SocketChannel]
           [java.util Arrays Base64]
           [java.util.concurrent LinkedBlockingQueue]
           [java.util.regex Pattern]))

(def ^:private guest (create-ns 'vis.session))

(binding [*ns* guest]
  (refer 'clojure.core)
  (alias 'vis 'vis))

(def ^:private eof (Object.))

(def ^:private help-forms (atom []))

(def ^:private dependencies (atom []))

(def ^:private host-names (atom #{}))

(defn- read-form
  [reader]
  (binding [*read-eval* false]
    (read {:eof eof :read-cond :allow :features #{:bb}} reader)))

(defn- remember!
  [name form]
  (swap! help-forms (fn [rows]
                      (conj (filterv #(not= name (first %)) rows) [name form]))))

(defn- eval-form
  [form]
  (if (and (seq? form) (= 'do (first form)))
    (reduce (fn [_ f]
              (eval-form f))
            nil
            (rest form))
    (let [result
          (eval form)

          head
          (when (seq? form) (first form))

          nm
          (when (seq? form) (second form))]

      (cond (and (symbol? nm) (contains? '#{def defn defn- defmacro} head))
            (if (or (contains? '#{defn defn- defmacro} head)
                    (some-> (ns-resolve guest nm)
                            deref
                            fn?))
              (remember! nm form)
              (swap! help-forms (fn [rows]
                                  (filterv #(not= nm (first %)) rows))))
            (contains? '#{require import refer alias use declare} head)
            (swap! dependencies (fn [xs]
                                  (if (some #{form} xs) xs (conj xs form)))))
      result)))

(defn- read-block
  [source consume!]
  (with-open [r (LineNumberingPushbackReader. (StringReader. source))]
    (binding [*ns* guest]
      (loop []

        (let [form (read-form r)]
          (when-not (identical? eof form) (consume! form) (recur)))))))

(defn- output-writer
  [emit!]
  (let [remaining
        (atom (* 64 1024))

        send!
        (fn [^bytes raw off len]
          (let [off
                (long off)

                limit
                (+ off (min (long @remaining) (long len)))]

            (loop [pos off]
              (when (< pos limit)
                (let [end (min (+ pos 4096) limit)]
                  (emit! (.encodeToString (Base64/getEncoder)
                                          (Arrays/copyOfRange raw (int pos) (int end))))
                  (swap! remaining - (- end pos))
                  (recur end))))))

        stream
        (proxy [OutputStream] []
          (write
            ([raw]
             (if (number? raw)
               (send! (byte-array [(unchecked-byte raw)]) 0 1)
               (send! raw 0 (alength ^bytes raw))))
            ([raw off len] (send! raw off len))))]

    (OutputStreamWriter. stream "UTF-8")))

(defn- run-block
  [source emit!]
  (let [out
        (if emit! (output-writer emit!) (StringWriter.))

        report
        #(do (.flush ^java.io.Writer out) (if emit! {} {"stdout" (str out)}))]

    (binding [*out*
              out

              *err*
              out

              *in*
              (StringReader. "")]

      (try (read-block source #(do (eval-form %) (.flush ^java.io.Writer out)))
           (report)
           (catch Throwable t (assoc (report) "error" {"message" (or (ex-message t) (str t))}))))))

(defn- tagged [tag payload] {"type" tag "value" payload})

(defn- encode-value
  [value depth remaining form?]
  (when (or (> depth 64) (neg? (vswap! remaining dec)))
    (throw (ex-info "Checkpoint value exceeds its limits." {})))
  (let [encode #(encode-value % (inc depth) remaining form?)]
    (if-some [m (meta value)]
      (tagged "metadata" [(encode (with-meta value nil)) (encode m)])
      (cond (or (nil? value) (boolean? value) (string? value)) value
            (instance? clojure.lang.BigInt value) (tagged "bigint" (str value))
            (and (integer? value) (<= -9007199254740991 value 9007199254740991)) value
            (integer? value) (tagged "integer" (str value))
            (ratio? value) (tagged "ratio" [(str (numerator value)) (str (denominator value))])
            (decimal? value) (tagged "decimal" (str value))
            (and (float? value) (or form? (Double/isFinite (double value)))) (tagged "float" (str value))
            (keyword? value) (tagged "keyword" (subs (str value) 1))
            (symbol? value) (tagged "symbol" (str value))
            (char? value) (tagged "character" (str value))
            (uuid? value) (tagged "uuid" (str value))
            (inst? value) (tagged "instant" (str (inst-ms value)))
            (record? value) (throw (ex-info "Checkpoint records are not supported." {}))
            (map? value) (tagged "map" (mapv (fn [[k v]] [(encode k) (encode v)]) value))
            (vector? value) (mapv encode value)
            (or (list? value) (and form? (seq? value))) (tagged "list" (mapv encode value))
            (and form? (instance? Pattern value)) (tagged "pattern" [(.pattern ^Pattern value) (.flags ^Pattern value)])
            (set? value) (tagged "set" (mapv encode value))
            :else (throw (ex-info "Checkpoint value is not supported." {}))))))

(defn- decode-tagged
  [tag payload decode]
  (case tag
    "bigint" (bigint payload)
    "integer" (Long/parseLong payload)
    "ratio" (let [[n d] payload] (/ (bigint n) (bigint d)))
    "decimal" (bigdec payload)
    "float" (Double/parseDouble payload)
    "keyword" (keyword payload)
    "symbol" (symbol payload)
    "character" (first payload)
    "uuid" (parse-uuid payload)
    "instant" (java.util.Date. (Long/parseLong payload))
    "map" (into {} (map (fn [[k v]] [(decode k) (decode v)])) payload)
    "list" (apply list (map decode payload))
    "pattern" (let [[pattern flags] payload] (Pattern/compile pattern (int flags)))
    "set" (into #{} (map decode) payload)
    "metadata" (let [[value m] payload] (with-meta (decode value) (decode m)))
    (throw (ex-info "Unknown checkpoint value type." {:type tag}))))

(defn- decode-value
  [data depth remaining]
  (when (or (> depth 64) (neg? (vswap! remaining dec)))
    (throw (ex-info "Checkpoint value exceeds its limits." {})))
  (let [decode #(decode-value % (inc depth) remaining)]
    (cond (vector? data) (mapv decode data)
          (map? data) (decode-tagged (get data "type") (get data "value") decode)
          :else data)))

(defn- captured-value
  [value]
  (try (let [data (encode-value value 0 (volatile! 100000) false)]
         (when (<= (alength (.getBytes (json/generate-string data) "UTF-8")) (* 16 1024 1024))
           [data]))
       (catch Exception _ nil)))

(defn- definitions
  []
  (let [owned (apply dissoc (ns-interns guest) @host-names)]
    [owned
     (filterv (fn [[nm _]]
                (contains? owned nm))
       @help-forms)]))

(defn- helper-inventory
  [target]
  (let [[owned helpers]
        (definitions)

        forms
        (into {} helpers)

        row
        (fn [sym]
          {"name" (str sym) "kind" (if (contains? forms sym) "helper" "value")})]

    (if (nil? target)
      (mapv row (sort (keys owned)))
      (let [sym (symbol (str target))]
        (when (contains? owned sym)
          (if-let [form (get forms sym)]
            ;; Show guest source to the model that writes this language.
            (pr-str form)
            (row sym)))))))

(defn- capture
  []
  (let [[owned helpers]
        (definitions)

        helper-names
        (set (map first helpers))

        state
        (reduce-kv (fn [state nm var]
                     (let [id (str nm)]
                       (if (contains? helper-names nm)
                         (assoc-in state ["inventory" id] "helper")
                         (let [state (assoc-in state ["inventory" id] "value")]
                           (if-let [[data] (captured-value @var)]
                             (assoc-in state ["values" id] data)
                             (assoc-in state ["omissions" id] "not_serializable"))))))
                   {"inventory" {} "values" {} "omissions" {}}
                   owned)]

    ;; The host stores this payload without interpreting guest forms.
    (assoc state
      "source" (json/generate-string
                 {"forms" (mapv #(encode-value % 0 (volatile! 100000) true)
                                (concat @dependencies (map second helpers)))}))))

(defn- bind-tools!
  [{:strs [tools remove]}]
  (doseq [id remove]
    (vis/unbind-tool! id))
  (doseq [entry tools]
    (vis/bind-tool! entry)))

(defn- bind-data!
  [{:strs [name value]}]
  (let [sym (symbol name)]
    (swap! host-names conj sym)
    (intern guest sym value)
    nil))

(defn- restore!
  [{:strs [source values]}]
  (doseq [[nm raw] values]
    (intern guest (symbol nm) (decode-value raw 0 (volatile! 100000))))
  (if (str/starts-with? source "{\"forms\":")
    (binding [*ns* guest]
      (doseq [form (get (json/parse-string source) "forms")]
        (eval-form (decode-value form 0 (volatile! 100000)))))
    ;; Old checkpoints keep the helper definitions as guest source text.
    (read-block source eval-form))
  nil)

(defn- migrate-value
  [^String encoded]
  (try (with-open [r (PushbackReader. (StringReader. (String. (.decode (Base64/getDecoder) encoded) "UTF-8")))]
         (let [opts {:eof eof}
               value (edn/read opts r)]
           (when (and (not (identical? eof value)) (identical? eof (edn/read opts r)))
             (captured-value value))))
       (catch Exception _ nil)))

(defn- migrate-checkpoint
  [values]
  (reduce-kv (fn [state name encoded]
               (if-let [[data] (migrate-value encoded)]
                 (assoc-in state ["values" name] data)
                 (assoc-in state ["omissions" name] "not_serializable")))
             {"values" {} "omissions" {}}
             values))

(def ^:private sdk-state (atom :new))

(defn- install-sdk!
  [{:strs [source]}]
  (when-not (and (string? source) (<= (alength (.getBytes ^String source "UTF-8")) (* 1024 1024)))
    (throw (ex-info "Give SDK source of at most 1 MiB." {})))
  (when-not (compare-and-set! sdk-state :new :installing)
    (throw (ex-info "The guest SDK can be installed only once." {})))
  (read-block source eval)
  (reset! sdk-state :ready)
  nil)

(defn- request
  [op code]
  (case op
    "install_runtime"
    {"protocol" 2 "version" (System/getProperty "babashka.version") "tool_metadata" true "sdk" 2 "capture_codec" "json"}

    "install_sdk"
    (install-sdk! code)

    "bind_tools"
    (bind-tools! code)

    "bind_data"
    (bind-data! code)

    "capture"
    (capture)

    "restore"
    (restore! code)

    "migrate_checkpoint"
    (migrate-checkpoint code)

    (throw (ex-info "Unknown worker operation." {:op op}))))

(defn- reply!
  [pending {:strs [id] :as reply}]
  (let [[before _] (swap-vals! pending #(when % (dissoc % id)))]
    (when-let [waiting (get before id)]
      (deliver waiting reply))))

(defn- host-call!
  [pending outbox seq-id active? session call tool args kwargs]
  (let [rpc
        (swap! seq-id inc)

        waiting
        (promise)

        payload
        (json/generate-string {"args" (vec args) "kwargs" kwargs})]

    (swap! pending (fn [calls]
                     (when-not (and calls @active?) (throw (ex-info "No Vis block is active." {})))
                     (when (>= (count calls) 32) (throw (ex-info "Too many active Vis calls." {})))
                     (assoc calls rpc waiting)))
    (try (.add
           outbox
           {"op" "host_call" "id" rpc "session" session "call" call "tool" tool "payload" payload})
         (let [{failure "error" raw "value"}
               @waiting

               {:strs [error error_data value]}
               (when raw (json/parse-string raw))]

           (when (or error failure)
             (throw (ex-info (or error failure) (assoc (or error_data {}) :tool tool))))
           value)
         (finally (swap! pending #(when % (dissoc % rpc)))))))

(defn- serve!
  [^String socket session]
  (with-open [^SocketChannel ch
              (SocketChannel/open ^java.net.SocketAddress (UnixDomainSocketAddress/of socket))

              r
              (io/reader (Channels/newInputStream ch) :encoding "UTF-8")

              ^BufferedWriter w
              (io/writer (Channels/newOutputStream ch) :encoding "UTF-8")]

    (let [inbox
          (LinkedBlockingQueue.)

          outbox
          (LinkedBlockingQueue.)

          seq-id
          (atom 0)

          pending
          (atom {})

          close!
          (fn []
            (let [[before _] (reset-vals! pending nil)]
              (doseq [[_ waiting] before]
                (deliver waiting {"error" "The Vis host connection closed."})))
            (.add inbox eof)
            (.add outbox eof)
            (.close ch))

          reader
          (future
            (try (loop []

                   (when-let [line (.readLine r)]
                     (let [message (json/parse-string line)]
                       (if (contains? message "op") (.add inbox message) (reply! pending message)))
                     (recur)))
                 (finally (close!))))

          writer
          (future (try (loop []

                         (let [message (.take outbox)]
                           (when-not (identical? message eof)
                             (.write w (json/generate-string message))
                             (.newLine w)
                             (.flush w)
                             (recur))))
                       (finally (close!))))]

      (try (loop []

             (let [message (.take inbox)]
               (when-not (identical? message eof)
                 (let [{:strs [id op code call stream_stdout context]} message
                       active? (atom true)
                       invoke! (partial host-call! pending outbox seq-id active? session call)
                       reply (try (if (= "run_block" op)
                                    (do (when-not (= :ready @sdk-state)
                                          (throw (ex-info
                                                   "Install the guest SDK before running a block."
                                                   {})))
                                        (binding [vis/*invoke* invoke!]
                                          (let [{:strs [tools remove]} (get context "__vis_bind__")
                                                {snapshot "session" roots "roots" typed-handles "typed_handles"}
                                                (get context "value" context)]
                                            (doseq [id remove] (vis/unbind-tool! id))
                                            (doseq [row tools] (vis/bind-tool! row))
                                            (binding [vis/*definitions* helper-inventory
                                                      vis/*typed-handles* (true? typed-handles)
                                                      vis/session snapshot
                                                      vis/roots (update-keys roots keyword)]

                                              {"value" (run-block code
                                                                  (when stream_stdout
                                                                    #(.add outbox
                                                                           {"event" "block_stdout"
                                                                            "session" session
                                                                            "call" call
                                                                            "data" %})))}))))
                                    {"value" (request op code)})
                                  (catch Throwable t {"error" (or (ex-message t) (str t))})
                                  (finally (reset! active? false)))]

                   (.add outbox (assoc reply "id" id)))
                 (recur))))
           (finally (close!) (future-cancel reader) (future-cancel writer))))))

(apply serve! *command-line-args*)
