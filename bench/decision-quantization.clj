;; Run in the Vis repository: clojure -M bench/decision-quantization.clj
;; CATALOG REQUESTS MODEL PRECISION OUTPUT
(require '[clojure.string :as str]
         '[com.blockether.vis.internal.decisions.core :as decisions]
         '[com.blockether.vis.internal.decisions.assets :as assets]
         '[com.blockether.vis.contract.wire :as wire])

(defn measured [f]
  (let [t (System/nanoTime)
        result (f)]
    [(/ (- (System/nanoTime) t) 1e6) result]))

(defn percentile [xs p]
  (nth (vec (sort xs)) (dec (long (Math/ceil (* p (count xs)))))))

(let [[catalog requests id precision result] *command-line-args*
      art (get (wire/parse-json (slurp catalog)) id)
      model (assoc-in (assets/entry id) [:artifacts :inference-int8]
                      (select-keys (update-keys art keyword) [:sha256 :requires]))
      inputs (mapv decisions/parse-body (str/split-lines (slurp requests)))
      requests (mapv #(assoc (get % "request") "model" id "precision" precision) inputs)]
  (with-redefs [assets/manifest (constantly [model])
                assets/install-dir (fn [_ kind] (get art (if (= kind :inference) "fp32" "int8")))]
    (let [run-first #(decisions/infer! (first requests))
          [cold _] (measured run-first)
          _ (dotimes [_ 2] (run-first))
          times (vec (repeatedly 20 #(first (measured run-first))))
          outputs (mapv #(get (decisions/infer! %) "answers") requests)]
      (spit result (wire/json-str {"cold_ms" cold "p50_ms" (percentile times 0.5)
                                  "p95_ms" (percentile times 0.95) "outputs" outputs})))))
