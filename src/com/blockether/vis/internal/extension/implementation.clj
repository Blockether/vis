(ns com.blockether.vis.internal.extension.implementation
  "Read package contracts and select an implementation without loading it."
  (:require [charred.api :as json]
            [clojure.set :as set]
            [com.blockether.vis.contract.extension-ids :as ids]
            [com.blockether.vis.internal.util :as util]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.config :as config]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.extension.declaration :as registration]
            [com.blockether.vis.internal.runtime.packages :as packages])
  (:import [java.io File InputStream]
           [java.nio ByteBuffer]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files LinkOption Path]))

(set! *warn-on-reflection* true)

(def ^:private no-follow (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))

(defn refuse! [message data] (throw (ex-info message (assoc data :vis/user-error true))))

(defn check-runtime!
  [id]
  (config/assert-runtime-id! id)
  (when-not (some #{"extension"} (get (packages/descriptor id) "roles"))
    (refuse! (str "Runtime " (wire/json-str id) " is not available for extensions.")
             {:runtime-id id})))

(defn regular-file!
  "Return a regular file. Do not follow links inside the package."
  ^File [^File root path message]
  (let [^Path base
        (.toPath root)

        ^Path file
        (.resolve base ^String path)]

    (when-not (and (.startsWith (.normalize file) base)
                   (Files/isRegularFile file no-follow)
                   (= (.normalize file) (.toRealPath file (make-array LinkOption 0))))
      (refuse! message {:entry path}))
    (.toFile file)))

(defn read-manifest!
  "Read the bounded JSON package descriptor without checking runtime entries."
  [^File project]
  (let [file (regular-file! project
                            "vis-extension.json"
                            "Add a regular vis-extension.json file to the project.")]
    (with-open [^InputStream in (io/input-stream file)]
      (let [bytes (.readNBytes in (inc (* 128 1024)))]
        (when (> (alength bytes) (* 128 1024)) (refuse! "vis-extension.json exceeds 128 KiB." {}))
        (try (let [decoder (.newDecoder StandardCharsets/UTF_8)]
               (json/read-json (str (.decode decoder (ByteBuffer/wrap bytes)))))
             (catch Exception _ (refuse! "vis-extension.json is not valid UTF-8 JSON." {})))))))

(defn validate!
  "Validate an extension package descriptor."
  [contract]
  (when (contains? contract "runtime")
    (refuse! "A publication descriptor cannot select its active runtime." {}))
  (registration/validate! contract))

(defn source!
  "Read the required declaration without loading any code."
  [^File project]
  {:contract (validate! (read-manifest! project)) :json? true})

(defn read-source!
  "Read the package declaration without loading any code."
  [project]
  (:contract (source! project)))

(defn select!
  "Read the contract and check the requested entry only. Never select another runtime."
  [directory id]
  (let [project
        (.getCanonicalFile (io/file directory))

        {:keys [contract] :as source}
        (source! project)

        implementation
        (get-in contract ["implementations" id])]

    (when-not implementation
      (refuse! (str "The package has no " id " implementation.") {:runtime-id id}))
    (let [path (first (str/split implementation #"#" 2))]
      (assoc source
        :implementation implementation
        :entry (regular-file! project path (str "The package has no " id " entry at " path "."))))))

(def ^:dynamic *bind-evidence*
  "Recent reports from implementations of the same installed source and declaration."
  (atom {}))

(defn- source-key
  [^File root declaration installed?]
  (let [root (.getCanonicalFile root)
        receipt (.toPath (io/file root "receipt.json"))
        data (when (and installed? (Files/isRegularFile receipt no-follow) (<= (Files/size receipt) 16384))
               (try (with-open [^InputStream in (Files/newInputStream receipt no-follow)]
                      (json/read-json (String. (.readNBytes in 16385) StandardCharsets/UTF_8)))
                    (catch Exception _ nil)))
        {:strs [repository_url subdirectory revision source]} data]
    (if (and (= (get data "name") (get declaration "name"))
             (= (get data "version") (get declaration "version")))
      (cond
        (and (string? repository_url) (string? revision)) [repository_url (or subdirectory "") revision]
        (string? source) [source]
        :else [(.getPath root)])
      [(.getPath root)])))

(defn check-callback-coverage!
  "A package needs one implementation for each declared callback. Check only when all
   implementations of this source and version have reported. Never start a worker here."
  [declaration ^File root installed? runtime-id bound]
  (let [callbacks (set (ids/callbacks declaration))
        runtimes (keys (get declaration "implementations"))
        reported (if (and (seq callbacks) (< 1 (count runtimes)))
                   (let [key [(source-key root declaration installed?)
                              (util/sha256-hex (util/canonical-json declaration))]
                         state (swap! *bind-evidence*
                                      (fn [state]
                                        (let [updated (assoc-in state [key runtime-id]
                                                                 (set/intersection callbacks bound))]
                                          (if (> (count updated) 256)
                                            (dissoc updated (first (remove #{key} (keys updated))))
                                            updated))))]
                     (get state key))
                   {runtime-id bound})]
    (when (every? #(contains? reported %) runtimes)
      (let [missing (sort (remove (reduce into #{} (vals reported)) callbacks))]
        (when (seq missing)
          (refuse! (str "Extension '" (get declaration "name") "' declares callbacks that no runtime bound: "
                        (str/join ", " missing) ".")
                   {:unbound-callbacks missing}))))))
