(ns com.blockether.vis.internal.loop.sandbox-grant-epoch-test
  (:require [com.blockether.vis.test-direct-execution :as direct-exec]
            [com.blockether.vis.test-direct-checkpoint :as direct-checkpoint]
            [com.blockether.vis.internal.python.env :as env]
            [com.blockether.vis.internal.sandbox.jail :as process-jail]
            [lazytest.core :refer [around-each defdescribe expect it set-ns-context!]]))

(set-ns-context! [(around-each [f]
                               (with-redefs-fn {#'process-jail/grants (atom {})
                                                #'env/dispose-python-context! (constantly nil)
                                                #'direct-checkpoint/checkpoint-session-turn! (constantly nil)}
                                 f))])

(defn- check-dispatch
  [after-audit! & [after-admission!]]
  (let [sid
        "grant-session"

        owner
        (Object.)

        publish!
        #(process-jail/grant-jail! sid {:write-rules [%]})

        current-rules
        #(get (process-jail/live-jail sid nil) :write-rules)

        make-sandbox
        (fn []
          (delay {:python-context (current-rules) :sandbox-ns "fixture"}))

        environment
        {:session-id sid
         :grant-owner owner
         :python-sandbox (atom (make-sandbox))
         :python-sandbox-factory make-sandbox
         :sandbox-caps {:network {:filesystem-policy-fn #(hash-map :read-write (current-rules))}}}

        syncs
        (atom [])

        dispatches
        (atom [])]

    (process-jail/own-grants! sid owner)
    (publish! :first)
    (with-redefs-fn {#'env/refresh-confinement!
                     (fn [context roots opts _]
                       (let [sync (swap! syncs conj [context (roots) (:write-rules opts)])]
                         (when (= 1 (count sync)) (after-audit! sid publish!))))
                     #'direct-checkpoint/begin-snapshot! (fn [& _]
                                             (when after-admission! (after-admission! publish!)))
                     #'direct-exec/run-python-code (fn [context & _]
                                                     (swap! dispatches conj
                                                       [context (current-rules)])
                                                     {})}
      (fn []
        (let [error (try (direct-exec/execute-code environment "pass")
                         nil
                         (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))]
          {:syncs @syncs :dispatches @dispatches :error error})))))

(defdescribe
  grant-dispatch-admission-test
  (it "syncs the replacement worker and its audit policy before admitting a block"
      (expect (= {:syncs [[[:first] [:first] [:first]] [[:second] [:second] [:second]]]
                  :dispatches [[[:second] [:second]]]
                  :error nil}
                 (check-dispatch (fn [_ publish!]
                                   (publish! :second))))))
  (it "does not dispatch through an environment that lost grant ownership during audit sync"
      (expect (= {:syncs [[[:first] [:first] [:first]]] :dispatches [] :error ::env/context-retired}
                 (check-dispatch (fn [sid _]
                                   (process-jail/own-grants! sid (Object.)))))))
  (it "keeps the admitted context when a later grant is published before execution"
      (expect
        (= {:syncs [[[:first] [:first] [:first]]] :dispatches [[[:first] [:second]]] :error nil}
           (check-dispatch (constantly nil) #(% :second))))))
