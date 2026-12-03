(ns com.blockether.vis.internal.state-migration
  "One-time upgrade of gateway state. Normal readers only read JSON."
  (:require [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.speech.voices :as voices]
            [com.blockether.vis.internal.state-file :as state-file])
  (:import [com.blockether.vispython Locations]
           [java.io File]
           [java.nio.channels FileChannel]
           [java.nio.file Files LinkOption OpenOption StandardOpenOption]
           [java.nio.file.attribute PosixFilePermissions]))

(def ^:private migration-monitor (Object.))

(defn- matches
  [^File dir pattern]
  (filter (fn [^File file]
            (and (.isFile file) (re-matches pattern (.getName file))))
          (.listFiles dir)))

(defn- valid-state-file?
  [^File file definition]
  (let [value (when (.isFile file)
                (try (json/read-str (slurp file :encoding "UTF-8") :extra-data-fn (constantly nil))
                     (catch Exception _ nil)))]
    (document/valid-json? "state" definition value)))

(def ^:private secret-mode (PosixFilePermissions/fromString "rw-------"))

(defn- secret-mode?
  [^File file]
  (= secret-mode (Files/getPosixFilePermissions (.toPath file) (make-array LinkOption 0))))

(defn- upgrade!
  [^File old private? definition]
  (locking migration-monitor
    (try
      (with-open [channel
                  (FileChannel/open
                    (.toPath (io/file (.getParentFile old) ".state-migration.lock"))
                    (into-array OpenOption [StandardOpenOption/CREATE StandardOpenOption/WRITE]))

                  _lock
                  (.lock channel)]

        (when (.isFile old)
          (let [file (io/file (.getParentFile old) (str/replace (.getName old) #"\.edn$" ".json"))]
            (when-not (valid-state-file? file definition)
              (let [value (wire/->wire (edn/read-string (slurp old :encoding "UTF-8")))]
                (when-not (document/valid-json? "state" definition value)
                  (throw (ex-info "Old state is not valid." {})))
                (state-file/write-with-mode! file value private? old)))
            (when (and private? (not (secret-mode? file)))
              (Files/setPosixFilePermissions (.toPath file) secret-mode))
            (when-not (and (valid-state-file? file definition)
                           (or (not private?) (secret-mode? file)))
              (throw (ex-info "JSON state is not valid." {})))
            (Files/deleteIfExists (.toPath old)))))
      (catch Exception _
        ;; Parse errors can contain credential material. Keep the old file and omit the cause.
        (throw (ex-info (str "Could not migrate Vis state file " old ". The old file is unchanged.")
                        {:type :vis/state-migration-failed :file (str old)}))))))

(defn migrate!
  "Convert known EDN files to JSON. Keep a valid JSON file and restrict its mode if private.
   Remove the old file only after validation."
  ([]
   (migrate! {:home (paths/vis-home)
              :push-home (or (System/getProperty "vis.push.home") (paths/vis-home))
              :voices-dir (voices/voices-dir)
              :python-root (Locations/stateRoot)}))
  ([{:keys [home push-home voices-dir python-root]}]
   (let [registry
         (io/file home "gateway" "registry")

         push
         (io/file push-home)

         tokens
         (io/file home "mcp-tokens")

         cache
         (io/file home "cache" "openrouter" "models.edn")]

     (doseq [[^File old private? definition]
             (concat
               [[(io/file push "devices.edn") true "devices"]
                [(io/file push "apns" "apns.edn") false "apns"]
                [(io/file push "relay.edn") false "relay"]]
               (map #(vector % true "gateway_registry") (matches registry #"[0-9a-f]{64}\.edn"))
               (map #(vector % false "gateway_boot") (matches registry #"[0-9a-f]{64}\.boot\.edn"))
               (map #(vector % true "mcp_tokens") (matches tokens #"[a-z0-9]+(?:-[a-z0-9]+)*\.edn"))
               (map #(vector % true "mcp_client_secret")
                    (matches tokens #"[a-z0-9]+(?:-[a-z0-9]+)*\.client-secret\.edn"))
               (map #(vector % false "voice")
                    (matches (io/file voices-dir) #"[a-z0-9][a-z0-9-]*\.edn"))
               (when python-root
                 (for [[kind definition] [["build-identities" "python_build_identity"]
                                          ["shared-decisions" "python_shared_decision"]]
                       file (matches (io/file python-root kind) #"[0-9a-f]{64}\.edn")]

                   [file true definition])))]
       (when (.isFile old) (upgrade! old private? definition)))
     ;; A cache has no user data. Never read the old file.
     (Files/deleteIfExists (.toPath cache))
     nil)))
