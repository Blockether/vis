(ns build
  (:require [clojure.tools.build.api :as b]))

(defn stage
  "Verify the pinned display pack and stage it for this classpath."
  [_]
  (b/delete {:path "target"})
  (let [{:keys [exit]} (b/process {:command-args ["../../bin/stage-display-pack" "target/pack"]})]
    (when-not (zero? exit) (throw (ex-info "Could not stage the display pack." {:exit exit}))))
  (let [marker (-> "deps.edn"
                   slurp
                   read-string
                   :deps/prep-lib
                   :ensure)]
    (b/write-file {:path marker :string ""})))
