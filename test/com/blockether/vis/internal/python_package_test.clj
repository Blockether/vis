(ns com.blockether.vis.internal.python-package-test
  "The published Python SDK against its checkout sources and canonical contracts."
  (:require [clojure.java.io :as io]
            [com.blockether.vis.internal.foundation.shell :as shell]
            [lazytest.core :refer [defdescribe describe expect it]]))

(defn- python-tuple
  [source binding]
  (let [body (second (re-find (re-pattern (str binding #"\s*=\s*\(([^)]*)\)")) source))]
    (mapv second (re-seq #"\"([^\"]+)\"" (or body "")))))

(defdescribe
  python-package-test
  (describe "the module `vis-agent` ships"
            (it "is the very file the engine execs into an extension context"
                (expect (= (slurp (io/resource "vis-session-package/sdk/blockether/vis/__init__.py"))
                           (slurp (io/resource "blockether/vis/__init__.py")))))
            (it "carries the runtime's record module byte for byte"
                (expect (= (slurp (io/resource "vis-python/vis_records.py"))
                           (slurp (io/resource "blockether/vis/_vis_records.py"))))))
  (describe "the outside host"
            (it "answers the engine's own shell result keys, so no lookup can KeyError"
                (expect (= (set (keys @#'shell/shell-result-base))
                           (set (python-tuple (slurp (io/resource "blockether/vis/_outside.py"))
                                              "_SHELL_RESULT_KEYS"))))))
  (describe "the distribution"
            (it "supplies the SDK metadata to the release builder"
                (let [project (slurp (io/resource "vis-sdk/project.toml"))]
                  (expect (re-find #"(?m)^name = \"vis-agent\"$" project))
                  (expect (re-find #"(?m)^version = \"[0-9]+\.[0-9]+\.[0-9]+\"$" project))))))
