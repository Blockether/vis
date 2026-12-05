(ns com.blockether.vis.internal.extension.services-test
  (:require [clojure.java.io :as io]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.gateway :as gateway-contract]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.bus :as bus]
            [com.blockether.vis.internal.foundation.mpl-capture :as capture]
            [com.blockether.vis.internal.extension.services :as services]
            [com.blockether.vis.internal.view.core :as view]
            [lazytest.core :refer [defdescribe expect it throws?]]))

(defdescribe service-boundary
             (it "does not require a namespace named for a specific runtime"
                 (let [source
                       (io/resource "com/blockether/vis/internal/extension/services.clj")

                       [_ _ & clauses]
                       (binding [*read-eval* false]
                         (with-open [r (java.io.PushbackReader. (io/reader source))]
                           (read r)))

                       requires
                       (for [[clause & specs]
                             (filter seq? clauses)

                             :when (= :require clause)
                             spec
                             specs]

                         (if (vector? spec) (first spec) spec))]

                   (expect (seq requires))
                   (expect (not-any? #(re-find #"(?i)python" (str %)) requires))))
             (it "returns a typed error when a service does not exist"
                 (let [result (try (services/dispatch! "missing-service" nil {})
                                   (catch clojure.lang.ExceptionInfo e (ex-data e)))]
                   (expect (= :unknown-service (:error result))))))

(defdescribe
  attachment-service
  (it "reads a pending attachment from the calling block"
      (binding [capture/*attachment-sink* (atom [])]
        (let [row (services/dispatch! "attach" {"base64" "aGVsbG8=" "filename" "hello.txt"} {})
              id (get row "id")]

          (expect (= "hello.txt" (get row "filename")))
          (expect (= id (:id (services/dispatch! "attachment-get" [id nil] {}))))
          (expect (= [id] (mapv :id (services/dispatch! "attachment-list" "hello.txt" {}))))
          (expect (= "aGVsbG8=" (services/dispatch! "attachment-read" [id nil] {})))))))

(defdescribe
  contract-problems-service
  (it "checks a named definition and the root"
      (expect (= []
                 (services/dispatch! "contract-problems" ["common" "non_blank_string" "name"] {})))
      (expect (seq (services/dispatch! "contract-problems" ["common" "non_blank_string" ""] {})))
      (expect (seq (services/dispatch! "contract-problems" ["runtime-protocol" "#" {}] {})))))

(defdescribe
  deferred-input-service
  (it
    "does not let a nested or later call use an open input receipt"
    (let [inputs
          (atom {})

          owner
          (atom true)

          stopped
          (atom [])

          receipt
          {:id "input" :promise (promise)}

          run!
          (fn [call payload]
            (services/dispatch! "input-cancel"
                                payload
                                {:entry {:inputs inputs :active (atom nil) :call-owned-input? true}
                                 :environment {:session-id "same-session"}
                                 :call call}))]

      (with-redefs [view/start-input!
                    (constantly receipt)

                    view/stop-input!
                    #(swap! stopped conj (:id %))]

        (expect (= {:id "input"} (run! owner {"op" "open" "request" {}})))
        (let [poll {"op" "poll" "id" "input"}]
          (expect (throws? clojure.lang.ExceptionInfo #(run! (atom true) poll)))
          (expect (nil? (run! owner poll)))
          (services/end-inputs! inputs #(identical? owner (:call %)))
          (expect (= ["input"] @stopped))
          (expect (empty? @inputs))
          (expect (throws? clojure.lang.ExceptionInfo #(run! owner poll))))))))

(defn- bus-service
  "Build a connection that checks the service wire shapes."
  [subscriptions call-owned?]
  (fn [sid call payload]
    (let [definition
          "bus-subscribe_service/properties/"

          entry
          {:subscriptions subscriptions
           :active (atom nil)
           :call-owned-bus? call-owned?
           :contract {"name" "test-bus-extension"}}]

      (expect (document/valid? "extension-host" (str definition "payload") payload))
      (let [result (wire/->wire (services/dispatch!
                                  "bus-subscribe"
                                  payload
                                  {:entry entry :environment {:session-id sid} :call call}))]
        (expect (document/valid? "extension-host" (str definition "result") result))
        result))))

(defdescribe
  call-owned-subscriptions
  (it
    "delivers signals in order and refuses other calls, sessions and connections"
    (let [subscriptions
          (atom {})

          owner
          (atom true)

          run!
          (bus-service subscriptions true)

          foreign!
          (bus-service (atom {}) true)

          id
          (get (run! "one" owner {"op" "open" "scope" "session" "pattern" "board.*"}) "id")

          poll
          {"op" "poll" "id" id "wait_ms" 1000}

          close
          {"op" "close" "id" id}]

      (try (expect (throws? clojure.lang.ExceptionInfo #(run! "one" (atom true) poll)))
           (expect (throws? clojure.lang.ExceptionInfo #(run! "two" owner close)))
           (expect (throws? clojure.lang.ExceptionInfo #(foreign! "one" owner close)))
           (doseq [n [1 2 3]]
             (expect (= 1
                        (bus/publish! {:owner "test-bus-extension" :session "one"}
                                      "board.update"
                                      {"card-id" n}
                                      "session"))))
           (expect (= [1 2 3]
                      (mapv (fn [_]
                              (get-in (run! "one" owner poll) ["signal" "data" "card-id"]))
                            (range 3))))
           (expect (= {"is_closed" true} (run! "one" owner close)))
           (expect (not (bus/open? id)))
           (finally (services/end-subscriptions! subscriptions (constantly true))))))
  (it
    "keeps the existing backlog and drops new signals when the queue is full"
    (let [subscriptions
          (atom {})

          owner
          (atom true)

          run!
          (bus-service subscriptions true)

          delivery
          (promise)

          subscribe!
          bus/subscribe!

          backlog
          (:backlog gateway-contract/bus-limits)]

      (try (with-redefs [bus/subscribe! (fn [caller pattern receive]
                                          (deliver delivery receive)
                                          (subscribe! caller pattern receive))]
             (let [id (get (run! "one" owner {"op" "open" "pattern" "test"}) "id")
                   poll {"op" "poll" "id" id}
                   receive @delivery]

               (doseq [n (range (+ backlog 2))]
                 (receive {"topic" "test" "scope" "session" "published_at_ms" 1 "data" n}))
               (expect (= (range backlog)
                          (mapv (fn [_]
                                  (get-in (run! "one" owner poll) ["signal" "data"]))
                                (range backlog))))
               (expect (= {"signal" nil} (run! "one" owner poll)))
               (services/end-subscriptions! subscriptions #(identical? owner (:call %)))
               (expect (not (bus/open? id)))))
           (finally (services/end-subscriptions! subscriptions (constantly true))))))
  (it "keeps compatible worker-owned subscriptions until the worker stops"
      (let [subscriptions
            (atom {})

            owner
            (atom true)

            run!
            (bus-service subscriptions false)

            id
            (get (run! "one" owner {"op" "open" "pattern" "test"}) "id")]

        (try (services/end-subscriptions! subscriptions #(identical? owner (:call %)))
             (expect (= {"signal" nil} (run! "one" (atom true) {"op" "poll" "id" id})))
             (finally (services/end-subscriptions! subscriptions (constantly true))))
        (expect (not (bus/open? id))))))
