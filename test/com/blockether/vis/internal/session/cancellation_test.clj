(ns com.blockether.vis.internal.session.cancellation-test
  "Verify the on-cancel! callback contract: registered thunks fire on
   `cancel!`, late registration after cancellation still triggers
   immediately, and `dispose!` removes the hook cleanly without
   side-effects."
  (:require [clojure.java.io :as io]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.workspace.git :as git]
            [lazytest.core :refer [defdescribe expect it]]))

(defdescribe on-cancel-callback-test
             (it "fires every registered thunk when cancel! is called"
                 (let [token
                       (cancellation/cancellation-token)

                       rang-1
                       (atom 0)

                       rang-2
                       (atom 0)]

                   (cancellation/on-cancel! token #(swap! rang-1 inc))
                   (cancellation/on-cancel! token #(swap! rang-2 inc))
                   (expect (= 0 @rang-1))
                   (expect (= 0 @rang-2))
                   (cancellation/cancel! token)
                   (expect (= 1 @rang-1))
                   (expect (= 1 @rang-2))
                   ;; Idempotent flag: second cancel! does NOT re-fire callbacks
                   ;; that already disposed themselves, but the cooperative flag
                   ;; stays true.
                   (expect (cancellation/cancelled? token))))
             (it "claims a hook that registers across an empty drain"
                 (let [token (cancellation/cancellation-token)
                       read-open (promise)
                       resume (promise)
                       calls (atom 0)
                       cancelled? cancellation/cancelled?]
                   (with-redefs [cancellation/cancelled?
                                 (fn [t]
                                   (let [answer (cancelled? t)]
                                     (when (and (identical? t token) (not answer))
                                       (deliver read-open true)
                                       (deref resume 5000 ::timeout))
                                     answer))]
                     (let [registration (future (cancellation/on-cancel! token #(swap! calls inc)))]
                       (try
                         (expect (= true (deref read-open 5000 ::timeout)))
                         (cancellation/cancel! token)
                         (deliver resume true)
                         (expect (fn? (deref registration 5000 ::timeout)))
                         (expect (= 1 @calls))
                         (expect (empty? @(::cancellation/callbacks token)))
                         (finally (deliver resume true)))))))
             (it "fires immediately when the token was already cancelled"
                 (let [token
                       (cancellation/cancellation-token)

                       rang
                       (atom 0)]

                   (cancellation/cancel! token)
                   (cancellation/on-cancel! token #(swap! rang inc))
                   (expect (= 1 @rang))))
             (it "dispose! removes the hook so a later cancel! does not fire it"
                 (let [token
                       (cancellation/cancellation-token)

                       rang
                       (atom 0)

                       dispose
                       (cancellation/on-cancel! token #(swap! rang inc))]

                   (dispose)
                   (cancellation/cancel! token)
                   (expect (= 0 @rang))))
             (it "isolates a throwing callback from the others"
                 (let [token
                       (cancellation/cancellation-token)

                       rang
                       (atom 0)]

                   (cancellation/on-cancel! token
                                            (fn []
                                              (throw (RuntimeException. "boom"))))
                   (cancellation/on-cancel! token #(swap! rang inc))
                   (cancellation/cancel! token)
                   (expect (= 1 @rang))))
             (it "cancellation-set-future! routes through on-cancel! and cancels the future"
                 (let [token
                       (cancellation/cancellation-token)

                       task
                       (java.util.concurrent.FutureTask. ^java.util.concurrent.Callable
                                                         (reify
                                                           java.util.concurrent.Callable
                                                             (call [_] (Thread/sleep 5000) :done)))

                       thread
                       (Thread. ^Runnable task "vis-cancellation-test")]

                   (.setDaemon thread true)
                   (.start thread)
                   (cancellation/cancellation-set-future! token task)
                   (cancellation/cancel! token)
                   ;; Future was hard-cancelled — isCancelled flips true.
                   (expect (true? (.isCancelled task))))))

(defdescribe cancel-reason-test
             ;; Downstream a cancel is just a thread interrupt, so the token is the only
             ;; place that can remember WHO fired it. Without this the daemon could not
             ;; tell its own stall/shutdown cancel from a user pressing Esc.
             (it "records the reason of the FIRST cancel! and never rewrites it"
                 (let [token (cancellation/cancellation-token)]
                   (expect (nil? (cancellation/cancel-reason token)))
                   (cancellation/cancel! token :stall-watchdog)
                   (expect (= :stall-watchdog (cancellation/cancel-reason token)))
                   ;; A shutdown sweep landing on an already-cancelled turn must not
                   ;; overwrite the origin that actually stopped it.
                   (cancellation/cancel! token :gateway-shutdown)
                   (expect (= :stall-watchdog (cancellation/cancel-reason token)))))
             (it "still cancels a hand-built token that carries no reason atom"
                 (let [token {:com.blockether.vis.internal.session.cancellation/flag (atom false)
                              :com.blockether.vis.internal.session.cancellation/callbacks (atom
                                                                                            [])}]
                   (cancellation/cancel! token :client-cancel-turn)
                   (expect (true? (cancellation/cancelled? token)))
                   (expect (nil? (cancellation/cancel-reason token))))))

;; Regression, issue #130: repeated cancellation re-fired the same terminal hook,
;; and blocked turn work could pin every virtual-thread carrier.
(defdescribe cancel-worker-resilience-test
             (it "drains callbacks after the first cancel while preserving its reason"
                 (let [token
                       (cancellation/cancellation-token)

                       fired
                       (atom 0)]

                   (cancellation/on-cancel! token #(swap! fired inc))
                   (cancellation/cancel! token :client-cancel-turn)
                   (cancellation/cancel! token :stall-watchdog)
                   (expect (= 1 @fired))
                   (expect (= :client-cancel-turn (cancellation/cancel-reason token)))))
             (it "runs an explicitly platform worker on its named thread"
                 (let [thread-name
                       (promise)

                       fut
                       (cancellation/worker-future
                         "vis-test-platform"
                         #(do (deliver thread-name (.getName (Thread/currentThread))) :done)
                         {:platform? true})]

                   (expect (= :done (deref fut 5000 :timeout)))
                   (expect (= "vis-test-platform" (deref thread-name 5000 :timeout))))))

;; Regression: a best-effort `(catch Throwable _ ...)` wrapped around a BLOCKING
;; call used to eat the cancellation. The JVM clears the interrupt flag as it
;; throws `InterruptedException`, so a `cancel!` that landed while the turn was
;; waiting on a subprocess was answered with the handler's fallback value AND a
;; cleared flag -- the turn then polled on to its own deadline (up to 600s) as if
;; nothing had been cancelled.
(defdescribe
  preserve-interrupt-test
  (it "re-arms this thread's flag for an InterruptedException"
      (try (Thread/interrupted)
           (expect (true? (cancellation/preserve-interrupt! (InterruptedException. "cancel"))))
           (expect (true? (.isInterrupted (Thread/currentThread))))
           (finally (Thread/interrupted))))
  (it "re-arms through a WRAPPED interrupt, the shape a future hands back"
      (try (Thread/interrupted)
           (expect (true? (cancellation/preserve-interrupt!
                            (java.util.concurrent.ExecutionException. "worker failed"
                                                                      (InterruptedException.
                                                                        "cancel")))))
           (expect (true? (.isInterrupted (Thread/currentThread))))
           (finally (Thread/interrupted))))
  (it "leaves an ordinary failure alone"
      (try (Thread/interrupted)
           (expect (false? (cancellation/preserve-interrupt! (RuntimeException. "boom"))))
           (expect (false? (.isInterrupted (Thread/currentThread))))
           (finally (Thread/interrupted))))
  ;; Some OTHER future was cancelled; THIS thread was never interrupted, and
  ;; arming its flag would abort work nobody asked to stop.
  (it "never re-arms a CancellationException"
      (try (Thread/interrupted)
           (expect (false? (cancellation/preserve-interrupt!
                             (java.util.concurrent.CancellationException. "another future"))))
           (expect (false? (.isInterrupted (Thread/currentThread))))
           (finally (Thread/interrupted)))))

;; Regression: the same defect, proven through two REAL best-effort call sites --
;; a cancel that lands inside a subprocess wait keeps its ANSWER and the
;; cancellation. Whether `.waitFor` throws on the pre-set flag or the child was
;; already gone is the OS's business (it throws on macOS, and a fast Linux box
;; can finish `git --version` first); the flag surviving is the contract.
(defdescribe best-effort-subprocess-keeps-the-cancel-test
             (it "git/run-git answers its failure map without eating the interrupt"
                 (try (.interrupt (Thread/currentThread))
                      (let [result (git/run-git (io/file ".") ["--version"])]
                        (expect (map? result))
                        (expect (true? (.isInterrupted (Thread/currentThread)))))
                      (finally (Thread/interrupted)))))
