(ns com.blockether.vis.tui.toggles-test
  (:require [com.blockether.vis.tui.toggles :as toggles]
            [lazytest.core :refer [defdescribe expect it]]))

(defdescribe memory-toggle-values
  (it "sets and resets an in-memory toggle"
      (let [id "registry_value_test"]
        (toggles/register-toggle! {:id id :label "Registry value" :default false})
        (expect (false? (toggles/value-of id)))
        (expect (true? (toggles/set-value! id true)))
        (expect (true? (toggles/value-of id)))
        (expect (false? (toggles/reset-to-default! id))))))
