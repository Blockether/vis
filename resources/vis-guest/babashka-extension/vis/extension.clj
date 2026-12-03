(ns vis.extension
  "Host services for trusted Babashka extension tools."
  (:refer-clojure :exclude [getenv])
  (:import [java.util Base64]))

(def ^:dynamic ^:no-doc *host-call* nil)

(defn- call!
  [op payload]
  (if *host-call*
    (*host-call* op payload)
    (throw (ex-info "Use Vis extension services inside a tool call." {}))))

(defn setting "Read a setting declared by this extension." [id] (call! :setting (name id)))

(defn getenv "Read an environment variable declared by this extension." [name] (call! :env name))

(defn state-dir
  "Return the absolute path to this extension's state directory."
  []
  (call! :state-dir nil))

(defn attach-file!
  "Attach a file to this tool call. Give an absolute path."
  ([path] (attach-file! path {}))
  ([path opts] (call! :attach (assoc opts :path (str path)))))

(defn attach-bytes!
  "Attach bytes to this tool call. Give :filename or :media-type in opts."
  [^bytes data opts]
  (call! :attach (assoc opts :base64 (.encodeToString (Base64/getEncoder) data))))

(defn run-process!
  "Run an argument vector in the session jail. Options include :dir and :timeout-secs."
  ([argv] (run-process! argv {}))
  ([argv opts] (call! :process [argv opts])))

(defn notify!
  "Send a session notice. Options include :level, :title, and :duration-ms."
  ([text] (notify! text {}))
  ([text opts] (call! :notify (assoc opts :text text))))
