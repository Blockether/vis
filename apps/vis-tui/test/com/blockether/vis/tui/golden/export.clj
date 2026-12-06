(ns com.blockether.vis.tui.golden.export
  "Run all test exporters in one process."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]))

(defn -main
  [out-root & _]
  (let [prefix
        "com.blockether.vis.tui.golden."

        dir
        (io/file "test/com/blockether/vis/tui/golden")

        total
        (reduce (fn [total ^java.io.File file]
                  (let [filename (.getName file)]
                    ;; The tuidiff launchers start the engine to record worlds. They do not export grids.
                    (if (and (str/ends-with? filename ".clj")
                             (not= "export.clj" filename)
                             (not (str/starts-with? filename "tuidiff")))
                      (let [slice (subs filename 0 (- (count filename) 4))
                            ns-sym (symbol (str prefix (str/replace slice "_" "-")))]

                        (require ns-sym)
                        (if-let [export! (ns-resolve ns-sym (if (= slice "mermaid") 'export-smoke! 'export!))]
                          (let [n (export! (str (io/file out-root slice)))]
                            (when-not (nat-int? n)
                              (throw (ex-info "Exporter must return a count"
                                              {:slice slice :value n})))
                            (println (str slice ": " n))
                            (+ (long total) (long n)))
                          total))
                      total)))
                0
                (sort (.listFiles dir)))]

    (println (str "Total: " total))
    (shutdown-agents)))
