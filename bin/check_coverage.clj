(ns check-coverage
  "Check line coverage of engine functions under `src/`."
  (:require [clofidence.storm :as storm]
            [clofidence.tracer :as tracer]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.tools.namespace.find :as find]
            [hansel.utils :as form]
            [lazytest.hooks :as hooks]))

(defn- source-line
  [expression line coord]
  (second
    (reduce (fn [[parent line] s]
              (let [child (form/get-form-at-coord parent [(or (parse-long s) s)])]
                [child (or (:line (meta child)) line)]))
            [expression line]
            (if (str/blank? coord) [] (str/split coord #",")))))

(defn- line-counts
  [hits]
  (reduce (fn [m {:form/keys [id file form emitted-coords line]}]
            (if (and (string? file) (.isFile (io/file "src" file)))
              (reduce (fn [m coord]
                        (let [entry [file (source-line form line coord)]]
                          (update m entry (fn [prior] (or prior (contains? (get hits id) coord))))))
                      m
                      (or emitted-coords (:clojure.storm/emitted-coords (meta form))))
              m))
          {}
          (vals (tracer/interesting-forms (storm/registered-forms) {}))))

(hooks/defhook engine
  "Fail the test run if engine line coverage is below the minimum."
  (config [config _]
    ;; Test fixtures use this property to start child JVMs. The current JVM
    ;; keeps its class loader, but the children use the normal compiler.
    (System/setProperty "java.class.path" (System/getProperty "vis.coverage.child-classpath"))
    config)
  (post-test-run [_ results]
    (let [floor (parse-long (or (System/getenv "VIS_ENGINE_COVERAGE_MIN") "85"))
          hits (tracer/immutable-coords-coverage)]
      (when-not (and floor (<= 1 floor 100))
        (throw (ex-info "VIS_ENGINE_COVERAGE_MIN must be an integer from 1 to 100" {})))
      ;; Load any untested namespaces after the snapshot. Their lines count as missed.
      (doseq [n (find/find-namespaces-in-dir (io/file "src"))] (require n))
      (let [lines (line-counts hits)
            total (count lines)
            covered (count (filter true? (vals lines)))
            pct (if (pos? total) (* 100.0 (/ covered total)) 0.0)]
        (printf "Engine line coverage: %d / %d = %.2f%% (minimum %d%%)\n"
                covered total pct floor)
        (flush)
        (when (or (zero? total) (< pct floor))
          (throw (ex-info "Engine line coverage is below the minimum"
                          {:covered covered :total total :minimum floor})))))
    results))
