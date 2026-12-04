(ns com.blockether.vis.internal.extension.services-test
  (:require [clojure.java.io :as io]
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
                   (expect (not-any? #(re-find #"(?i)python|babashka" (str %)) requires))))
             (it "returns a typed error when a service does not exist"
                 (let [result (try (services/dispatch! "missing-service" nil {})
                                   (catch clojure.lang.ExceptionInfo e (ex-data e)))]
                   (expect (= :unknown-service (:error result))))))

(defdescribe attachment-service
  (it "reads a pending attachment from the calling block"
      (binding [capture/*attachment-sink* (atom [])]
        (let [row (services/dispatch! "attach" {"base64" "aGVsbG8=" "filename" "hello.txt"} {})
              id (get row "id")]
          (expect (= "hello.txt" (get row "filename")))
          (expect (= id (:id (services/dispatch! "attachment-get" [id nil] {}))))
          (expect (= [id] (mapv :id (services/dispatch! "attachment-list" "hello.txt" {}))))
          (expect (= "aGVsbG8=" (services/dispatch! "attachment-read" [id nil] {})))))))

(defdescribe contract-problems-service
  (it "checks a named definition and the root"
      (expect (= [] (services/dispatch! "contract-problems" ["common" "non_blank_string" "name"] {})))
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
