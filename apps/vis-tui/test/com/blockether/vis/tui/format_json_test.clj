(ns com.blockether.vis.tui.format-json-test
  (:require [com.blockether.vis.tui.error :as error]
            [com.blockether.vis.tui.presentation :as presentation]
            [lazytest.core :refer [defdescribe expect it]]))

(defdescribe json-fallbacks
  (it "shows structured errors as JSON when they have no message"
    (expect (= "ERROR: {\"tone\":\"bad\"}" (error/format-error {:tone :bad})))
    (expect (= "ERROR: null" (error/format-error nil))))
  (it "shows unrecognized answer data as JSON code blocks"
    (expect (= [:ast {} [:code {:lang "json"} "{\"tone\":\"bad\"}"]]
               (presentation/->ast {:tone :bad})))))
