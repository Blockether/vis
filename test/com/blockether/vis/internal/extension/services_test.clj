(ns com.blockether.vis.internal.extension.services-test
  (:require [clojure.java.io :as io]
            [com.blockether.vis.internal.extension.services :as services]
            [lazytest.core :refer [defdescribe expect it]]))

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
