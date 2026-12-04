(ns com.blockether.vis.compat.root-bindings
  "Project admitted roots for the retained workspace binding format."
  (:require [clojure.string :as str]
            [com.blockether.vis.internal.config.core :as config])
  (:import [java.nio.file Paths]))

(set! *warn-on-reflection* true)

(defn- root-alias
  [entry]
  (let [group (get-in (config/distribution-config) ["legacy_runtime_settings" "group"])]
    (get-in entry ["runtime_settings" group "root_alias"] ::absent)))

(defn- project-path-name
  [entry resolved-path]
  (or
    (let [alias (root-alias entry)]
      (when-not (= ::absent alias)
        (if (and (string? alias) (re-matches #"[a-z][a-z0-9_]*_path" alias))
          alias
          (throw (ex-info "Invalid runtime root alias"
                          {:type :vis/invalid-config
                           :problems [(str "workspace.filesystem entry "
                                           (get entry "id")
                                           ": the runtime root alias must end in _path")]})))))
    (let [path
          (Paths/get resolved-path (make-array String 0))

          stem
          (or (some-> path
                      .getFileName
                      str
                      not-empty)
              (get entry "id"))

          stem
          (-> stem
              (str/replace #"(.)([A-Z][a-z]+)" "$1_$2")
              (str/replace #"([a-z0-9])([A-Z])" "$1_$2")
              (str/replace #"[^A-Za-z0-9]+" "_")
              (str/replace #"^_+|_+$" "")
              str/lower-case)]

      (when (str/blank? stem)
        (throw (ex-info "Workspace project needs an explicit runtime root alias"
                        {:type :vis/invalid-config
                         :problems [(str
                                      "workspace.filesystem entry "
                                      (get entry "id")
                                      ": set its runtime root alias to a name ending in _path")]})))
      (str (when (re-find #"^[0-9]" stem) "project_") stem "_path"))))

(defn project-paths
  "Snapshot registered project names without turning generic filesystem grants into projects."
  [entries resolve-path]
  (reduce
    (fn [bindings entry]
      (if (and (false? (get entry "search")) (= ::absent (root-alias entry)))
        bindings
        (let [path
              (resolve-path (get entry "path"))

              alias
              (project-path-name entry path)]

          (when (or (= "project_root_path" alias)
                    (and (contains? bindings alias) (not= path (get bindings alias))))
            (throw
              (ex-info
                (str "Conflicting project path name: " alias)
                {:type :vis/invalid-config
                 :problems
                 [(str
                    "workspace.filesystem: "
                    alias
                    " is reserved or names more than one project; set a distinct runtime root alias")]})))
          (assoc bindings alias path))))
    (sorted-map)
    entries))
