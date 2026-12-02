(ns com.blockether.vis.internal.python-package-test
  "The published Python SDK against its checkout sources and canonical contracts."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.internal.foundation.shell :as shell]
            [lazytest.core :refer [defdescribe describe expect it]]))

(def ^:private agent-dir "packages/vis-agent")

(defn- pyproject [dir] (slurp (io/file dir "pyproject.toml")))

(defn- declared-version [dir] (second (re-find #"(?m)^version = \"([^\"]+)\"" (pyproject dir))))

(defn- python-tuple
  [source binding]
  (let [body (second (re-find (re-pattern (str binding #"\s*=\s*\(([^)]*)\)")) source))]
    (mapv second (re-seq #"\"([^\"]+)\"" (or body "")))))

(defdescribe
  python-package-test
  (describe "the module `vis-agent` ships"
            (it "is the very file the engine execs into an extension context"
                (expect (= (slurp (io/file agent-dir "src/blockether/vis/__init__.py"))
                           (slurp (io/resource "blockether/vis/__init__.py")))))
            (it "carries the runtime's record module byte for byte"
                (expect (= (slurp (io/resource "vis-python/vis_records.py"))
                           (slurp (io/file agent-dir "src/blockether/vis/_vis_records.py"))))))
  (describe "the outside host"
            (it "answers the engine's own shell result keys, so no lookup can KeyError"
                (expect (= (set (keys @#'shell/shell-result-base))
                           (set (python-tuple (slurp (io/file agent-dir
                                                              "src/blockether/vis/_outside.py"))
                                              "_SHELL_RESULT_KEYS"))))))
  (describe "the distribution"
            (it "carries the product version"
                (expect (= (str/trim (slurp "VIS_VERSION")) (declared-version agent-dir))))))
