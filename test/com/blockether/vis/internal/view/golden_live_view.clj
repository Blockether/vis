(ns com.blockether.vis.internal.view.golden-live-view
  "Export accepted patch frames from the shared engine ingress cases."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.walk :as walk]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.util :as util]
            [com.blockether.vis.internal.view.core :as core]
            [com.blockether.vis.internal.view.materializer :as view]))

(defn- frame [{:strs [name owner expect] :as c}]
  (binding [core/*live-owner* (when owner {:extension owner})]
    (let [opened (-> (get c "view")
                     wire/->engine core/normalize-live-view view/materialize
                     (assoc :id "applies"))
          patch (core/landed-patch opened (wire/->engine (get c "ops")))
          at (mapv #(if (string? %) (or (parse-long %) %) %) (get expect "at"))
          result (wire/->wire (view/apply-patch opened patch))]
      (when-not (= (get expect "value") (get-in result at))
        (throw (ex-info "The engine answer does not match the shared case" {:name name})))
      {:name name :opened opened :patch patch})))

(defn -main [out]
  (let [source (io/resource "vis-contract/fixtures/live-view-checks.json")
        cases (filter #(vector? (get-in % ["expect" "at"]))
                      (get (json/read-json (slurp source)) "applies"))
        frames (with-redefs [util/now-ms (fn ^long [] 1)] (mapv frame cases))
        sorted (walk/postwalk #(if (map? %) (into (sorted-map) %) %) (wire/->wire frames))]
    (io/make-parents out)
    (spit out (str (json/write-json-str sorted :escape-slash false) "\n"))
    (println (str "live view accepted patches: " (count frames)))
    (shutdown-agents)))
