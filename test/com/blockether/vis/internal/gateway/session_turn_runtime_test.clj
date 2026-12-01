(ns com.blockether.vis.internal.gateway.session-turn-runtime-test
  (:require [com.blockether.vis.internal.gateway.diagnostics :as diagnostics]
            [com.blockether.vis.internal.gateway.state :as state]
            [com.blockether.vis.internal.loop.environment :as loop-env]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [lazytest.core :refer [around-each defdescribe expect it set-ns-context!]]))

(set-ns-context! [(around-each [f]
                               (with-redefs-fn {#'state/registry (atom {})
                                                #'state/turn-terminal-claims
                                                (java.util.concurrent.ConcurrentHashMap.)}
                                 f))])

(defn- running-entry
  [tid token]
  {:current-turn tid :turns {tid {:turn_id tid :status "running" :cancel-token token}}})

(defn- check-backstop-handoff
  [worker-wins? recycled?]
  (let [sid
        "backstop-session"

        tid
        "old"

        token
        (cancellation/cancellation-token)

        registry
        @#'state/registry

        env
        (atom :old-entry)

        marks
        (atom [])

        landing
        (promise)

        handoff!
        (fn []
          (when recycled? (reset! env :new-entry))
          (swap! registry assoc sid (running-entry "successor" nil)))]

    (swap! registry assoc sid (running-entry tid token))
    (with-redefs-fn {#'diagnostics/capture!
                     (fn [_]
                       (when worker-wins? (#'state/claim-turn-terminal! sid tid token) (handoff!)))
                     #'loop-env/condemn-env! (fn [_]
                                               (swap! marks conj
                                                 [@env (:current-turn (get @registry sid))]))
                     #'state/persist-forced-terminal! (constantly nil)
                     #'state/finish-turn! (fn [& _]
                                            (handoff!))
                     #'state/turn-terminal-payload (constantly {})
                     #'state/append-event! (constantly nil)
                     #'state/emit-context-updated! (constantly nil)
                     #'state/after-turn-terminal! (constantly nil)}
      (fn []
        (#'state/start-cancel-terminal-backstop!
         sid
         tid
         token
         0
         (fn [& args]
           (apply #'state/cancel-waiting-turn! args)
           (deliver landing (Thread/currentThread))))
        (let [^Thread timer (deref landing 5000 nil)]
          (expect (some? timer))
          (when timer (.join timer 5000) (expect (not (.isAlive timer))))
          (expect (= (if worker-wins? [] [[:old-entry tid]]) @marks)))))))

(defdescribe backstop-handoff-test
             (it "does not mark a shared entry after the worker hands it to a successor"
                 (check-backstop-handoff true false))
             (it "marks the old entry before a backstop launches a successor that recycles it"
                 (check-backstop-handoff false true)))

(defdescribe
  park-terminal-fence-test
  (it
    "rejects an old forced terminal if park wins after its run check"
    (let [sid
          "park-session"

          tid
          "old"

          token
          (cancellation/cancellation-token)

          registry
          @#'state/registry

          current-run?
          @#'state/current-turn-run?

          parked
          (atom false)

          writes
          (atom [])

          events
          (atom [])]

      (swap! registry assoc sid (running-entry tid token))
      (with-redefs-fn {#'state/current-turn-run? (fn [& args]
                                                   (let [current? (apply current-run? args)]
                                                     (when (compare-and-set! parked false true)
                                                       (#'state/park-turn! sid tid {} false))
                                                     current?))
                       #'state/store-resume-row! (fn [& _]
                                                   (swap! writes conj :park))
                       #'state/persist-forced-terminal! (fn [& _]
                                                          (swap! writes conj :terminal))
                       #'state/finish-turn! (constantly nil)
                       #'state/turn-terminal-payload (constantly {})
                       #'state/append-event! (fn [_ event _]
                                               (swap! events conj event))
                       #'state/emit-context-updated! (constantly nil)
                       #'state/after-turn-terminal! (constantly nil)}
        #(do (#'state/cancel-waiting-turn! sid tid token)
             (expect (= [:park] @writes))
             (expect (empty? @events))
             (expect (true? (get-in @registry [sid :turns tid ::state/parked?])))))))
  (it "does not park a run that already owns its terminal"
      (let [sid
            "park-session"

            tid
            "old"

            token
            (cancellation/cancellation-token)

            registry
            @#'state/registry

            saved
            (atom [])]

        (swap! registry assoc sid (running-entry tid token))
        (with-redefs-fn {#'state/store-resume-row! (fn [& args]
                                                     (swap! saved conj args))}
          #(do (expect (#'state/claim-turn-terminal! sid tid token))
               (#'state/park-turn! sid tid {} false)
               (expect (empty? @saved))
               (expect (nil? (get-in @registry [sid :turns tid ::state/parked?]))))))))

(defn- await-gate
  [gate]
  (loop []

    (let [value (try (deref gate 5000 ::timeout) (catch InterruptedException _ ::interrupted))]
      (if (= ::interrupted value) (recur) value))))

(defn- with-permit-worker
  [semaphore executing waiting f]
  (let [sid
        "permit-session"

        tid
        "permit-turn"

        token
        (cancellation/cancellation-token)

        backstop
        (promise)

        worker-returned
        (promise)

        entered
        (atom false)

        worker-future
        cancellation/worker-future]

    (swap! @#'state/registry assoc sid (running-entry tid token))
    (with-redefs-fn {#'state/turn-permits (delay semaphore)
                     #'state/turns-executing executing
                     #'state/turns-waiting waiting
                     #'state/start-turn-stall-watchdog! (constantly nil)
                     #'state/append-event! (constantly nil)
                     #'state/start-cancel-terminal-backstop! (fn [& args]
                                                               (deliver backstop (last args)))
                     #'state/run-turn! (fn [& _]
                                         (reset! entered true))
                     #'state/cancel-waiting-turn! (constantly nil)
                     #'cancellation/worker-future
                     (fn [name body opts]
                       (worker-future name
                                      #(try (body) (finally (deliver worker-returned true)))
                                      opts))}
      (fn []
        (#'state/launch-turn-worker! sid tid "test" {:cancel-token token})
        (f token backstop entered worker-returned)))))

(defdescribe
  turn-permit-ownership-test
  (it
    "returns an acquired permit when cancel wins before the worker enters"
    (let [semaphore
          (java.util.concurrent.Semaphore. 1 true)

          acquired
          (promise)

          resume
          (promise)

          executing
          (atom 0)

          waiting
          (atom 0)]

      (add-watch waiting
                 ::pause
                 (fn [_ _ old n]
                   (when (and (pos? old) (zero? n)) (deliver acquired true) (await-gate resume))))
      (with-permit-worker semaphore
                          executing
                          waiting
                          (fn [token backstop entered worker-returned]
                            (try (expect (= true (await-gate acquired)))
                                 (expect (= 0 (.availablePermits semaphore)))
                                 (cancellation/cancel! token :test-stop)
                                 (let [release! (await-gate backstop)]
                                   (expect (ifn? release!))
                                   (release!))
                                 (expect (= 1 (.availablePermits semaphore)))
                                 (finally (deliver resume true)
                                          (expect (= true (await-gate worker-returned)))))
                            (expect (false? @entered))
                            (expect (= 0 @executing))
                            (expect (= 1 (.availablePermits semaphore)))))))
  (it
    "never decrements the execution count before permit registration"
    (let [semaphore
          (java.util.concurrent.Semaphore. 1 true)

          before-inc
          (promise)

          resume
          (promise)

          counts
          (atom [])

          n
          (atom 0)

          executing
          (reify
            clojure.lang.IDeref
              (deref [_] @n)
            clojure.lang.IAtom
              (swap [_ f]
                (when (identical? f inc) (deliver before-inc true) (await-gate resume))
                (let [count (swap! n f)]
                  (swap! counts conj count)
                  count)))]

      (with-permit-worker
        semaphore
        executing
        (atom 0)
        (fn [token backstop _entered worker-returned]
          (let [timer
                (promise)

                released
                (promise)]

            (try (expect (= true (await-gate before-inc)))
                 (cancellation/cancel! token :test-stop)
                 (let [release! (await-gate backstop)]
                   (expect (ifn? release!))
                   (future (deliver timer (Thread/currentThread))
                           (try (release!) (finally (deliver released true)))))
                 (let [^Thread timer-thread
                       (await-gate timer)

                       deadline
                       (+ (System/nanoTime) 5000000000)]

                   ;; The losing ordering returns; serialized ownership waits for registration.
                   (expect (loop []

                             (cond (realized? released) true
                                   (= Thread$State/BLOCKED (.getState timer-thread)) true
                                   (> (System/nanoTime) deadline) false
                                   :else (do (Thread/onSpinWait) (recur))))))
                 (finally (deliver resume true) (expect (= true (await-gate worker-returned)))))
            (expect (= true (await-gate released)))
            (expect (every? #(<= 0 %) @counts))
            (expect (= 0 @executing))
            (expect (= 1 (.availablePermits semaphore)))))))))
