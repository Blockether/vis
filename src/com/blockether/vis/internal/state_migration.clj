(ns com.blockether.vis.internal.state-migration
  "One-time upgrade of gateway state. Normal readers only read JSON."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.speech.voices :as voices]
            [com.blockether.vis.internal.state-file :as state-file])
  (:import [com.blockether.vispython Locations]
           [java.io File]
           [java.nio.channels FileChannel]
           [java.nio.file Files OpenOption StandardOpenOption]))

(def ^:private migration-monitor (Object.))

(defn- matches
  [^File dir pattern]
  (filter (fn [^File file]
            (and (.isFile file) (re-matches pattern (.getName file))))
          (.listFiles dir)))

(defn- upgrade!
  [^File old private? valid-value?]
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
            (if (.exists file)
              (when-not (valid-value? (state-file/read-json file))
                (throw (ex-info "Existing JSON state is not valid." {})))
              (let [value (edn/read-string (slurp old :encoding "UTF-8"))]
                (when-not (valid-value? value) (throw (ex-info "Old state is not valid." {})))
                (state-file/write-with-mode! file value private? old)))
            (Files/deleteIfExists (.toPath old)))))
      (catch Exception _
        ;; Parse errors can contain credential material. Keep the old file and omit the cause.
        (throw (ex-info (str "Could not migrate Vis state file " old ". The old file is unchanged.")
                        {:type :vis/state-migration-failed :file (str old)}))))))

(defn migrate!
  "Convert known EDN files to JSON and remove each source after a successful write.
   If JSON already exists, keep it and remove the old file. A failure keeps the old file."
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

     (doseq [[^File old private? valid-value?]
             (concat [[(io/file push "devices.edn") true map?]
                      [(io/file push "apns" "apns.edn") false map?]
                      [(io/file push "relay.edn") false map?]]
                     (map #(vector % true map?) (matches registry #"[0-9a-f]{64}\.edn"))
                     (map #(vector % false map?) (matches registry #"[0-9a-f]{64}\.boot\.edn"))
                     (map #(vector % true map?)
                          (matches tokens #"[a-z0-9]+(?:-[a-z0-9]+)*(?:\.client-secret)?\.edn"))
                     (map #(vector % false map?)
                          (matches (io/file voices-dir) #"[a-z0-9][a-z0-9-]*\.edn"))
                     (when python-root
                       (for [kind ["build-identities" "shared-decisions"]
                             file (matches (io/file python-root kind) #"[0-9a-f]{64}\.edn")]

                         [file true (if (= "build-identities" kind) vector? string?)])))]
       (when (.isFile old) (upgrade! old private? valid-value?)))
     ;; A cache has no user data. Never read the old file.
     (Files/deleteIfExists (.toPath cache))
     nil)))
