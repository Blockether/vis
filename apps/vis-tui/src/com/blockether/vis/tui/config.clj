(ns com.blockether.vis.tui.config
  "Process-local configuration for the standalone terminal application.

   Gateway-owned settings and provider credentials never enter this file. It stores
   only client preferences, as JSON, under ~/.vis/tui/config.json."
  (:require [charred.api :as json]
            [com.blockether.vis.tui.paths :as paths]
            [clojure.java.io :as io]))

(defn- config-file
  "Resolve the runtime user's preferences path, never the native-image builder's."
  ^java.io.File []
  (io/file (paths/vis-home) "tui" "config.json"))

(def ^:private config-lock (Object.))

(defn- read-file
  [^java.io.File file]
  (if (.isFile file)
    (try (let [value (json/read-json (slurp file))]
           (if (map? value) value {}))
         (catch Throwable _ {}))
    {}))

(defn- write-file!
  [^java.io.File file prefs]
  (let [parent (.getParentFile file)
        temp (io/file parent (str ".config-" (random-uuid) ".json"))]
    (.mkdirs parent)
    (try
      (spit temp (str (json/write-json-str prefs :indent-str "  ") "\n"))
      (java.nio.file.Files/move (.toPath temp)
                                (.toPath file)
                                (into-array java.nio.file.CopyOption
                                            [java.nio.file.StandardCopyOption/REPLACE_EXISTING
                                             java.nio.file.StandardCopyOption/ATOMIC_MOVE]))
      (finally (java.nio.file.Files/deleteIfExists (.toPath temp))))
    prefs))

(defn- migrate-preferences
  [prefs]
  (let [old-key "show_python_code"]
    (if (contains? prefs old-key)
      (cond-> (dissoc prefs old-key)
        (not (contains? prefs "show_code"))
        (assoc "show_code" (get prefs old-key)))
      prefs)))

(defn load-raw
  "Read the app-local, string-keyed JSON configuration."
  []
  (locking config-lock
    (let [file (config-file)
          before (read-file file)
          prefs (migrate-preferences before)]
      (when (not= before prefs)
        (try (write-file! file prefs) (catch java.io.IOException _ nil)))
      prefs)))

(defn update!
  "Atomically replace app-local configuration with `(f current)`."
  [f]
  (locking config-lock
    (let [file (config-file)
          next-value (or (f (dissoc (migrate-preferences (read-file file)) "toggles")) {})]
      (when-not (map? next-value)
        (throw (ex-info "TUI configuration update must return a map" {:type :tui/invalid-config})))
      (write-file! file (dissoc next-value "toggles")))))

(def no-provider-error-type
  "Gateway `error.type` for a router that resolved no usable provider."
  "no-provider")

(defn no-provider-ex
  "True when `error`, or any exception in its cause chain, is the gateway's
   no-provider failure. The standalone TUI only ever sees the error body the
   gateway put on the wire, so this matches that shape."
  [error]
  (boolean (some (fn [^Throwable cause]
                   (= no-provider-error-type (get-in (ex-data cause) ["error" "type"])))
                 (take-while some?
                             (iterate (fn [^Throwable cause]
                                        (.getCause cause))
                                      error)))))
