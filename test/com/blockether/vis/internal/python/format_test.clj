(ns com.blockether.vis.internal.python.format-test
  (:require [com.blockether.vis.compat.legacy-display :as display]
            [lazytest.core :refer [defdescribe expect it]]))

(defdescribe legacy-format-test
             (it "keeps code that does not parse verbatim"
                 (expect (= "def f(:" (display/format-source "def f(:")))))
