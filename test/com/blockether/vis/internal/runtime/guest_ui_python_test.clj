(ns com.blockether.vis.internal.runtime.guest-ui-python-test
  (:require [com.blockether.vis.internal.runtime.guest-ui :as ui]
            [com.blockether.vis.internal.runtime.guest-ui-python :as python]
            [lazytest.core :refer [defdescribe expect it]]))

(defn regenerate! "Write the Python UI builders from the view schema." [] (python/regenerate!))

(defdescribe generated-python-builders
             (it "assigns notes only to paths in the builder table"
                 (let [paths (set (map #(get % "name") (ui/builders)))]
                   (doseq [language [:python :clojure]
                           path (keys (ui/builder-notes language))]

                     (expect (contains? paths path) (str "Unknown " language " builder: " path)))))
             (it "matches the Python module that ships with the SDK"
                 (let [path "packages/vis-agent/src/blockether/vis/_ui_generated.py"]
                   (expect (= (python/python-source) (slurp path))
                           (str path " is stale; run guest-ui-python-test/regenerate!")))))
