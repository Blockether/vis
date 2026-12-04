(ns com.blockether.vis.internal.extension.implementation
  "Read package contracts and select an implementation without loading it."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.contract.extension-declaration :as declaration]
            [com.blockether.vis.internal.extension.babashka-declaration :as babashka]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.session.runtime :as runtime])
  (:import [java.io File InputStream]
           [java.nio ByteBuffer]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files LinkOption Path]))

(set! *warn-on-reflection* true)

(def ^:private no-follow (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))

(defn refuse! [message data] (throw (ex-info message (assoc data :vis/user-error true))))

(defn check-runtime!
  [id]
  (try (runtime/require-available! id)
       (catch clojure.lang.ExceptionInfo e
         (refuse! (str "Runtime " (wire/json-str id) " is not available in this gateway.")
                  (ex-data e)))))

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

(defn- check-unique!
  [label ids]
  (when-not (= (count ids) (count (distinct ids)))
    (refuse! (str "Duplicate " label " in the extension contract.") {})))

(defn validate!
  "Check the shared schema and semantic constraints for a canonical package descriptor."
  [contract]
  (when-let [explanation (try (document/explain "extension" contract)
                              (catch StackOverflowError _ ::too-deep))]
    (refuse! (if (= ::too-deep explanation)
               "The extension contract has too many nested values."
               (str "The package descriptor does not match the extension schema: "
                    (document/explain-text explanation contract)))
             {}))
  (check-unique! "hook ID" (map #(get % "id") (get contract "hooks")))
  (check-unique! "slash command name" (map #(get % "name") (get contract "slash_commands")))
  (doseq [{:strs [ops phase is_async]}
          (get contract "hooks")

          :let [gates
                (keep extension/gate-op ops)]
          :when (seq gates)]

    (when-not (and (= "before" phase) (not is_async) (= (count gates) (count ops)))
      (refuse!
        "Gates must use synchronous before hooks and cannot share hooks with other operations."
        {})))
  (let [tools (declaration/tools contract)]
    (when (> (count tools) 256)
      (refuse! "An extension can declare at most 256 tools and methods." {}))
    (check-unique! "tool ID"
                   (map (fn [[group tool]]
                          (declaration/tool-id group (get tool "id")))
                        tools))
    (when-let [alias (or (get contract "alias") (get contract "name"))]
      (check-unique! "published tool name"
                     (map (fn [[group tool]]
                            (str (str/replace (or group alias) "_" "-") "/" (get tool "id")))
                          tools)))
    (check-unique! "tool group namespace" (map #(get % "namespace") (get contract "groups")))
    (check-unique! "setting ID" (map #(get % "id") (get contract "settings")))
    (check-unique! "skill path" (map #(if (string? %) % (get % "path")) (get contract "skills")))
    (doseq [[_ {:strs [id parameters]}] tools]
      (check-unique! (str "parameter or alias for " id)
                     (mapcat #(cons (get % "name") (get % "aliases")) parameters))))
  contract)

(defn- compile-declaration!
  [project]
  (validate! (babashka/read-file! (regular-file! project
                                                 declaration/entry
                                                 "Add a regular babashka/extension.bb file."))))

(defn print-manifest!
  "Print the version 2 publication descriptor without loading the Babashka extension."
  [{:keys [directory] :or {directory "."}}]
  (println (wire/ordered-json-str (compile-declaration! (.getCanonicalFile (io/file directory))))))

(defn read-source!
  "Use the Babashka file as the source of truth when present. Check any published JSON against it."
  [^File project]
  (let [manifest?
        (Files/exists (.resolve (.toPath project) "vis-extension.json") no-follow)

        script?
        (Files/exists (.resolve (.toPath project) ^String declaration/entry) no-follow)]

    (if script?
      (let [contract (compile-declaration! project)]
        (when (and manifest? (not= contract (read-manifest! project)))
          (refuse!
            "vis-extension.json does not match babashka/extension.bb. Update the publication copy."
            {:entry declaration/entry}))
        contract)
      (let [contract (validate! (read-manifest! project))]
        (when (and (= 2 (get contract "contract_version"))
                   (get-in contract ["implementations" "babashka"]))
          (refuse! "Version 2 packages with Babashka need a regular babashka/extension.bb file."
                   {:entry declaration/entry}))
        contract))))

(defn select!
  "Read the contract and check the requested entry only. Never select another runtime."
  [directory id]
  (check-runtime! id)
  (let [project
        (.getCanonicalFile (io/file directory))

        contract
        (read-source! project)

        implementation
        (get-in contract ["implementations" id])]

    (when-not implementation
      (refuse! (str "The package has no " id " implementation.") {:runtime-id id}))
    (let [path (if (= "babashka" id) declaration/config (get implementation "entry"))]
      {:contract contract
       :implementation implementation
       :entry (regular-file! project path (str "The package has no " id " entry at " path "."))})))
