(ns com.blockether.vis.internal.loop.python-exec-test
  (:require [clojure.string :as str]
            [com.blockether.vis.internal.config.runtime-settings :as rt]
            [com.blockether.vis.test-direct-execution :as direct-exec]
            [com.blockether.vis.test-direct-checkpoint :as direct-checkpoint]
            [com.blockether.vis.internal.python.env :as python-env]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.python.worker :as worker]
            [lazytest.core :refer [around-each defdescribe expect it set-ns-context!]]))

(set-ns-context!
  [(around-each [f]
     (with-redefs-fn {#'direct-exec/INTERRUPT_UNWIND_MS 50} f))])

(defn- failed-block
  [end!]
  (let [token (cancellation/cancellation-token)
        retired? (atom false)
        observed (atom [])
        env {:cancel-token token
             :python-context-retired-atom retired?
             :extensions (atom [{:ext/name "test-observer"
                                 :ext/op-hooks [{:op :py3
                                                 :phase :after
                                                 :fn (fn [_ _ _ result]
                                                       (swap! observed conj (:error result))
                                                       result)}]}])}]
    (with-redefs-fn {#'python-env/run-python-block (fn [& _]
                                                     (end! token retired?)
                                                     {:stdout "Output before failure"
                                                      :error {:message "Python error"}})
                     #'direct-exec/interrupt-block! (constantly true)}
      #(let [result (#'direct-exec/run-python-code (Object.) "pass" :env env)]
         {:result (select-keys result [:stdout :error]) :observed @observed}))))

(defdescribe detached-sandbox-retirement-test
  (it "retires the old context while a sandbox build holds the slot"
      (let [building (promise)
            finish (promise)
            stopped (promise)
            old "old-context"
            environment {:python-context old
                         :python-context-retired-atom (atom false)
                         :python-sandbox (atom (delay (deliver building true) @finish))}
            build (future (python-env/sandbox environment))]
        (try
          (expect (true? (deref building 5000 false)))
          (with-redefs [python-env/retire-python-context! #(deliver stopped %)]
            (let [retire (future (direct-exec/retire-python-context-once!
                                   old environment :environment-detached nil))]
              (try
                (expect (true? (deref retire 1000 ::blocked)))
                (expect (= old (deref stopped 0 nil)))
                (finally (deliver finish nil) @retire))))
          (finally (deliver finish nil) @build)))))

(defdescribe settled-block-state-test
  (it "uses the same context and saves partial state after receiving a guest error"
      (let [session "settled-guest-error"
            stopped (atom false)
            saved (atom [])
            value (atom nil)
            environment {:python-context session
                         :sandbox-ns ::sandbox
                         :python-context-retired-atom (atom false)
                         :python-sandbox-factory (constantly (delay :replacement))}]
        (with-redefs-fn
          {#'python-env/count-top-level-forms (constantly 1)
           #'python-env/py-run-block (fn [_ code]
                                      (if (= code "x = 42\nraise ValueError()")
                                        (do (reset! value 42)
                                            "{\"stdout\": \"\", \"error\": \"ValueError\"}")
                                        (str "{\"stdout\": \"" @value "\", \"error\": null}")))
           #'python-env/map-python-error (fn [_ error _] {:message error})
           #'direct-checkpoint/begin-snapshot! (constantly nil)
           #'direct-checkpoint/checkpoint-session-turn! (fn [_ _ _ _ _ mode] (swap! saved conj mode) nil)
           #'python-env/retire-python-context! (fn [& _] (reset! value nil) (reset! stopped true))}
          (fn []
            (expect (= "ValueError" (get-in (direct-exec/execute-code environment "x = 42\nraise ValueError()")
                                          [:error :message])))
            (expect (not @stopped))
            (expect (= [:partial] @saved))
            (expect (= "42" (:stdout (direct-exec/execute-code environment "print(x)")))))))))

(defdescribe after-hook-lifecycle-test
  (it "does not run an after hook when the turn is cancelled or the context is retired"
      (doseq [[end! error] [[(fn [token _] (cancellation/cancel! token :gateway-drain))
                             {:message "Code execution was interrupted" :type :vis/interrupted}]
                            [(fn [_ retired?] (reset! retired? true)) {:message "Python error"}]]]
        (expect (= {:result {:stdout "Output before failure" :error error} :observed []}
                   (failed-block end!)))))
  (it "passes the block failure to the after hook while the session is live"
      (expect (= {:result {:stdout "Output before failure" :error {:message "Python error"}}
                  :observed [{:message "Python error"}]}
                 (failed-block (constantly nil))))))

(defn- await-gate [gate]
  (let [result (deref gate 5000 ::timeout)]
    (when (= ::timeout result)
      (throw (ex-info "Test gate did not open" {})))
    result))

(defdescribe disposed-block-dispatch-test
  (it "does not send a disposed worker block to the in-process interpreter"
      (let [session (str "disposed-before-dispatch-" (random-uuid))
            local-calls (atom 0)]
        (swap! @#'python-env/session-workers assoc session session)
        (with-redefs-fn
          {#'worker/stop-worker! (constantly nil)
           #'python-env/parse-block (fn [context _]
                                      (python-env/dispose-python-context! context)
                                      {:forms 1})
           #'python-env/local-driver (fn [& _]
                                        (swap! local-calls inc)
                                        "{}")}
          (fn []
            (let [outcome (try (python-env/run-python-block session "pass")
                               (catch clojure.lang.ExceptionInfo e (ex-data e)))]
              (expect (= 0 @local-calls))
              (expect (= {:type :vis/session-disposed :session session} outcome))))))))

(defdescribe block-wall-test
  (it "does not leave a late guest request live after the wall returns"
      (let [session "wall-before-tag"
            before-tag (promise)
            submit (promise)
            sent (promise)
            reply (promise)
            stops (atom [])
            env {:python-context-retired-atom (atom false)}
            interrupt! python-env/interrupt-guest!]
        (with-redefs-fn
          {#'rt/await-wall (fn [_ _ timeout _] (await-gate before-tag) timeout)
           #'python-env/worker-of (constantly ::peer)
           #'python-env/run-python-block
           (fn [& _]
             (deliver before-tag true)
             (await-gate submit)
             (#'python-env/with-block-call session nil
               (fn [] (deliver sent true) @reply)))
           #'worker/pending-call-replies (fn [_ _] (when (realized? sent) [reply]))
           #'worker/interrupt-call! (fn [& _] (throw (ex-info "Stop found a target too soon" {})))
           #'python-env/interrupt-guest!
           (fn [context stop-awaited?]
             (let [landed? (interrupt! context stop-awaited?)]
               (deliver submit true)
               (await-gate sent)
               landed?))
           #'python-env/retire-python-context!
           (fn [context]
             (swap! stops conj context)
             (deliver reply {:error {:message "Worker stopped"}}))}
          (fn []
            (try
              (expect (:timeout? (#'direct-exec/run-python-code session "pass" :env env)))
              (expect (realized? sent))
              (expect (= [session] @stops))
              (expect (realized? reply))
              (finally (deliver submit true) (deliver reply {})))))))
  (it "keeps hang diagnostics when a cancelled wait retires a worker before its watcher"
      (let [session "cancel-before-unwind"
            token (cancellation/cancellation-token)
            sent (promise)
            reply (promise)
            watched (atom [])
            stops (atom [])
            env {:python-context session
                 :sandbox-ns ::sandbox
                 :cancel-token token
                 :python-context-retired-atom (atom false)
                 :python-sandbox-factory (constantly (delay :replacement))}]
        (with-redefs-fn
          {#'rt/await-wall (fn [& _]
                            (await-gate sent)
                            (cancellation/cancel! token)
                            (throw (InterruptedException.)))
           #'python-env/run-python-block (fn [& _] (deliver sent true) @reply)
           #'direct-checkpoint/begin-snapshot! (constantly nil)
           #'direct-checkpoint/checkpoint-session-turn! (constantly nil)
           #'python-env/pending-guest-replies (fn [& _] [reply])
           #'python-env/interrupt-guest! (constantly true)
           #'direct-exec/watch-python-unwind!
           (fn [_ _ _ pending _] (reset! watched pending))
           #'python-env/retire-python-context!
           (fn
             ([_] (swap! stops conj [:capture-hang (realized? reply)]))
             ([_ _ capture-hang? _]
              (swap! stops conj [(if capture-hang? :capture-hang :skip-hang) (realized? reply)])))}
          (fn []
            (try
              (expect (= :vis/interrupted (get-in (direct-exec/execute-code env "pass") [:error :type])))
              (expect (= [reply] @watched))
              (expect (= [[:capture-hang false]] @stops))
              (finally (deliver reply {})))))))
  (it "does not collect hang evidence when a cancelled block returned its outcome"
      (let [token (cancellation/cancellation-token)
            stops (atom [])
            env {:python-context "cancel-after-unwind"
                 :sandbox-ns ::sandbox
                 :cancel-token token
                 :python-context-retired-atom (atom false)
                 :python-sandbox-factory (constantly (delay :replacement))}]
        (with-redefs-fn
          {#'python-env/run-python-block (fn [& _]
                                           (cancellation/cancel! token)
                                           {:stdout "" :error {:message "KeyboardInterrupt"}})
           #'direct-checkpoint/begin-snapshot! (constantly nil)
           #'direct-checkpoint/checkpoint-session-turn! (constantly nil)
           #'python-env/pending-guest-replies (constantly [])
           #'python-env/interrupt-guest! (constantly true)
           #'python-env/retire-python-context!
           (fn
             ([_] (swap! stops conj :capture-hang))
             ([_ _ capture-hang? _] (swap! stops conj (if capture-hang? :capture-hang :skip-hang))))}
          (fn []
            (expect (= :vis/interrupted (get-in (direct-exec/execute-code env "pass") [:error :type])))
            (expect (= [:skip-hang] @stops))))))
  (it "does not replace a retired sandbox when cancellation wins renewal"
      (let [session "cancel-before-renew"
            token (cancellation/cancellation-token)
            old (delay {:python-context session})
            retired (atom false)
            factory-calls (atom 0)
            env {:cancel-token token
                 :python-sandbox (atom old)
                 :python-sandbox-factory #(do (swap! factory-calls inc) (delay :replacement))
                 :python-context-retired-atom retired}
            renew! python-env/renew-python-sandbox!]
        @old
        (with-redefs-fn
          {#'rt/await-wall (fn [execution _ timeout _] (await-gate execution) timeout)
           #'python-env/run-python-block (constantly {})
           #'direct-exec/interrupt-block! (fn [& _] (reset! retired true))
           #'python-env/dispose-python-context! (constantly nil)
           #'python-env/renew-python-sandbox!
           (fn [& args]
             ;; The wall already chose to call renewal on a live turn.
             (cancellation/cancel! token)
             (apply renew! args))}
          (fn []
            (expect (:timeout? (#'direct-exec/run-python-code session "pass" :env env)))
            (expect (cancellation/cancelled? token))
            (expect (zero? @factory-calls))
            (expect (identical? old @(:python-sandbox env)))
            (expect @retired)))))
  (it "does not say that state is kept when the session discards the timed-out block"
      (let [session "discard-after-wall"
            env {:python-sandbox-factory (constantly (delay :replacement))
                 :python-context-retired-atom (atom false)}]
        (with-redefs-fn
          {#'rt/await-wall (fn [execution _ timeout _] (await-gate execution) timeout)
           #'python-env/run-python-block (constantly {})
           #'direct-exec/interrupt-block! (constantly nil)}
          (fn []
            (let [message (get-in (#'direct-exec/run-python-code session "pass" :env env)
                                  [:error :message])]
              (expect (str/includes? message "Vis discarded the changes of this block") message)
              (expect (not (str/includes? message "Python state is kept.")) message)))))))
