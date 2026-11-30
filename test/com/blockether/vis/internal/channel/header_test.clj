(ns com.blockether.vis.internal.channel.header-test
  (:require [com.blockether.vis.internal.channel.header :as vh]
            [lazytest.core :refer [defdescribe expect it]]))

(defdescribe
  unmark-session-id-test
  (it "reads a marked id back to the bare one, and leaves anything else alone"
      (expect (= "123e4567-e89b-12d3-a456-426614174000"
                 (vh/unmark-session-id "vis_session_id#123e4567-e89b-12d3-a456-426614174000")))
      ;; The marker travels through prose, so its case is not load-bearing.
      (expect (= "abc" (vh/unmark-session-id "VIS_SESSION_ID#abc")))
      (expect (= "abc" (vh/unmark-session-id "  abc  ")))
      (expect (nil? (vh/unmark-session-id nil)))
      (expect (= {"target" "abc"} (vh/unmark-session-id {"target" "abc"})))))
