(ns com.blockether.vis.internal.python.format-test
  (:require [com.blockether.vis.internal.python.format :as pyfmt]
            [lazytest.core :refer [defdescribe expect it]]))

(defdescribe beautify-python-test
             (it "keeps code that does not parse verbatim"
                 (expect (= "def f(:" (pyfmt/beautify-python "def f(:")))))
