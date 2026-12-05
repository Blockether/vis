(ns com.blockether.vis.internal.view.input-relay-test
  (:require [com.blockether.vis.internal.view.input-relay :as relay]
            [lazytest.core :refer [defdescribe expect it throws?]]))

(defdescribe
  receipt-mailbox
  (it
    "keeps one live submission and sends its validation only once"
    (let [secrets
          (atom [])

          mailbox
          (relay/create #{"private"} #(swap! secrets into %))

          answer
          (promise)]

      (expect (relay/begin! mailbox))
      (expect (not (relay/begin! mailbox)))
      (let [job (future (relay/validate! mailbox "name" 0 "Ada" {"name" "Ada" "private" "masked"}))]
        (try (let [{:keys [validation]} (relay/poll! mailbox answer 3000)]
               (expect (= "Ada" (get validation "value")))
               (expect (= ["masked"] @secrets))
               (expect (nil? (relay/poll! mailbox answer 0)))
               (expect (throws? clojure.lang.ExceptionInfo #(relay/verdict! mailbox "other" true)))
               (expect (= {:is-validated true} (relay/verdict! mailbox (get validation "id") " ")))
               (expect (= false (deref job 1000 ::timeout))))
             (finally (future-cancel job) (relay/end! mailbox))))))
  (it "unblocks validation on close and refuses any late verdict"
      (let [mailbox
            (relay/create #{} (constantly nil))

            answer
            (promise)]

        (expect (relay/begin! mailbox))
        (let [job (future (relay/validate! mailbox "name" 0 "Ada" {"name" "Ada"}))]
          (try (let [id (get-in (relay/poll! mailbox answer 3000) [:validation "id"])]
                 (expect (some? id))
                 (relay/close! mailbox)
                 (expect (= "The form is closed." (deref job 1000 ::timeout)))
                 (expect (throws? clojure.lang.ExceptionInfo #(relay/verdict! mailbox id nil)))
                 (expect (not (relay/begin! mailbox))))
               (finally (future-cancel job)))))))
