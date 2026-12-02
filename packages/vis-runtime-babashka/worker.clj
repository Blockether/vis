(ns worker
  (:require [cheshire.core :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [vis])
  (:import [clojure.lang LineNumberingPushbackReader]
           [java.io BufferedWriter StringReader StringWriter]
           [java.net UnixDomainSocketAddress]
           [java.nio.channels Channels SocketChannel]))

(def ^:private guest (create-ns 'vis.session))

(create-ns 'vis.council)

(binding [*ns* guest]
  (refer 'clojure.core)
  (alias 'vis 'vis)
  (alias 'council 'vis.council))

(def ^:private eof (Object.))

(def ^:private help-forms (atom []))

(def ^:private dependencies (atom []))

(def ^:private host-names (atom #{}))

(def ^:private base-tools (set (keys (ns-interns 'vis))))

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

(defn- run-block
  [source]
  (let [out (StringWriter.)]
    (binding [*out* out
              *err* out
              *in* (StringReader. "")]

      (try (read-block source eval-form)
           {"stdout" (str out)}
           (catch Throwable t
             {"stdout" (str out) "error" {"message" (or (ex-message t) (str t))}})))))

(defn- opaque
  [value]
  (try (let [text (binding [*print-level* 64
                            *print-length* 100000
                            *print-meta* true]

                    (pr-str value))]
         (when (and (<= (alength (.getBytes text "UTF-8")) (* 16 1024 1024))
                    (= value (edn/read-string text)))
           text))
       (catch Throwable _ nil)))

(defn- capture
  []
  (let [owned
        (apply dissoc (ns-interns guest) @host-names)

        helpers
        (filter (fn [[nm _]]
                  (contains? owned nm))
                @help-forms)

        helper-names
        (set (map first helpers))

        state
        (reduce-kv (fn [state nm var]
                     (let [id (str nm)]
                       (if (contains? helper-names nm)
                         (assoc-in state ["inventory" id] "helper")
                         (let [state (assoc-in state ["inventory" id] "value")]
                           (if-let [blob (opaque @var)]
                             (assoc-in state ["values" id] blob)
                             (assoc-in state ["omissions" id] "not-readable-edn"))))))
                   {"inventory" {} "values" {} "omissions" {}}
                   owned)]

    (assoc state
      "source" (binding [*print-meta* true]
                 (str/join "\n" (map pr-str (concat @dependencies (map second helpers))))))))

(defn- bind-tools!
  [{:strs [tools remove]}]
  (doseq [id
          remove

          :let [sym
                (symbol id)]
          :when (not (contains? base-tools sym))]

    (vis/unbind-tool! sym id))
  (doseq [id
          tools

          :let [sym
                (symbol id)]
          :when (not (contains? base-tools sym))]

    (vis/bind-tool! sym id)))

(defn- bind-data!
  [{:strs [name value]}]
  (let [sym (symbol name)]
    (swap! host-names conj sym)
    (intern guest sym value)
    nil))

(defn- restore!
  [{:strs [source values]}]
  (doseq [[nm raw] values]
    (intern guest (symbol nm) (edn/read-string raw)))
  (read-block source eval-form)
  nil)

(defn- request
  [op code]
  (case op
    "install-runtime"
    {"protocol" 1 "version" (System/getProperty "babashka.version")}

    "bind-tools"
    (bind-tools! code)

    "bind-data"
    (bind-data! code)

    "run-block"
    (run-block code)

    "capture"
    (capture)

    "restore"
    (restore! code)

    (throw (ex-info "Unknown worker operation." {:op op}))))

(defn- serve!
  [^String socket session]
  (with-open [^SocketChannel ch
              (SocketChannel/open ^java.net.SocketAddress (UnixDomainSocketAddress/of socket))

              r
              (io/reader (Channels/newInputStream ch) :encoding "UTF-8")

              ^BufferedWriter w
              (io/writer (Channels/newOutputStream ch) :encoding "UTF-8")]

    (let [seq-id
          (atom 0)

          send!
          (fn [message]
            (.write w (json/generate-string message))
            (.newLine w)
            (.flush w))

          receive!
          (fn []
            (some-> (.readLine r)
                    json/parse-string))]

      (loop []

        (when-let [{:strs [id op code call]} (receive!)]
          (let [thread (Thread/currentThread)
                invoke! (fn [tool args]
                          (when-not (identical? thread (Thread/currentThread))
                            (throw (ex-info "Call Vis tools on the block thread." {})))
                          (let [rpc (swap! seq-id inc)]
                            (send! {"op" "host-call"
                                    "id" rpc
                                    "session" session
                                    "call" call
                                    "tool" tool
                                    "payload" (json/generate-string {"args" args
                                                                     "session" session})})
                            (let [{reply-id "id" failure "error" raw "value"} (receive!)
                                  {:strs [error value]} (when raw (json/parse-string raw))]

                              (when (or (not= rpc reply-id) failure error)
                                (throw (ex-info (or error failure "The Vis host call ended.")
                                                {:tool tool})))
                              value)))
                reply (try (binding [vis/*invoke* (when (= "run-block" op) invoke!)]
                             {"value" (request op code)})
                           (catch Throwable t {"error" (or (ex-message t) (str t))}))]

            (send! (assoc reply "id" id)))
          (recur))))))

(apply serve! *command-line-args*)
