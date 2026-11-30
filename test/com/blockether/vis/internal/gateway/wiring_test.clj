(ns com.blockether.vis.internal.gateway.wiring-test
  (:require [com.blockether.vis.internal.automation.runner :as automation-runner]
            [com.blockether.vis.internal.gateway.view :as gateway-view]
            [com.blockether.vis.internal.gateway.wiring :as wiring]
            [lazytest.core :refer [defdescribe expect it]]))

(defdescribe ask-gate-test
             (it "refuses an extension automation run and a subagent of it, where nobody answers"
                 (with-redefs [automation-runner/refuse-ask!
                               #(= "run" (str %))

                               gateway-view/input-home
                               #(if (= "child-of-run" (str %)) "run" (str %))]

                   (expect (false? (#'wiring/may-ask? "run")))
                   (expect (false? (#'wiring/may-ask? "child-of-run")))
                   (expect (true? (#'wiring/may-ask? "child-of-person"))))))
