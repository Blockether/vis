(ns com.blockether.vis.tui.columns-test
  "Column clipping for Live and Ask layouts."
  (:require [com.blockether.vis.tui.columns :as columns]
            [lazytest.core :refer [defdescribe expect it]]))

(defdescribe width-slots-test
             (it "gives a cell past the right edge no width"
                 (expect (= [[0 10] [10 0]] (columns/width-slots 10 [20 20])))))
