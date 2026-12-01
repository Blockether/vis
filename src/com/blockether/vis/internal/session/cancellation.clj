(ns com.blockether.vis.internal.session.cancellation
  "Cancellation token - leaf module.

   The cancellation token lets a UI thread (TUI, REPL caller) abort an
   in-flight `turn!` AND interrupt the worker future hosting the
   blocking provider call. The cooperative side is checked at every
   iteration boundary; the future side hard-cancels any HTTP call
   that has already started.

   Public API:

     `(cancellation-token)`       - fresh token
     `(cancellation-atom token)`  - cooperative flag atom (pass to `turn!`)
     `(cancellation-set-future! token fut)` - register the worker future
     `(cancel! token)`            - set flag + interrupt registered future
     `(cancel! token reason)`     - same, stamping WHO cancelled
     `(cancel-reason token)`      - the recorded origin of the cancel
     `(cancelled? token)`         - true once `cancel!` has been called
     `(cancellation? throwable)`  - true if exception was caused by `cancel!`
     `(preserve-interrupt! t)`    - re-arm the interrupt flag a catch-all ate

   This namespace has zero side effects at load time and depends only
   on Java interop - channels and the runtime can require it
   directly without pulling in the rest of the SDK."
  (:refer-clojure))

(defn virtual-threads-available?
  "True when this JVM exposes Java virtual-thread APIs. Reflection keeps
   source compatible with older runtimes."
  []
  (try (.getMethod Thread "startVirtualThread" (into-array Class [Runnable]))
       true
       (catch Throwable _ false)))

(defonce ^:private running-virtual-workers (java.util.concurrent.ConcurrentHashMap/newKeySet))

(defn virtual-workers
  "Live virtual threads that [[worker-future]] started. Hang reports read them
   when the runtime cannot list virtual threads itself."
  []
  (vec running-virtual-workers))

(defn worker-runtime
  "Runtime probe for worker execution. `:worker-helper` is stable metadata for
   diagnostics; `:virtual-threads?` reports whether new worker tasks will use
   Java virtual threads."
  []
  {:worker-helper :vis/worker-future :virtual-threads? (virtual-threads-available?)})

(defn worker-future
  "Run `f` on a cancellable worker Future. Uses a virtual thread when the JVM
   supports it, otherwise falls back to a named daemon platform thread.

   Pass `{:platform? true}` for work that can pin a virtual-thread carrier in
   native or uninterruptible code. A platform worker costs one thread but cannot
   starve the virtual-thread scheduler that runs ordinary lightweight work.

   The returned value implements java.util.concurrent.Future plus Clojure
   deref/realized? protocols so legacy `future` call sites can migrate without
   losing timeout/cancellation behavior."
  ([f] (worker-future "vis-worker" f nil))
  ([name f] (worker-future name f nil))
  ([name f {:keys [platform?]}]
   (let [task
         (java.util.concurrent.FutureTask. ^java.util.concurrent.Callable
                                           (reify
                                             java.util.concurrent.Callable
                                               (call [_] (f))))

         _runner
         (if (and (not platform?) (virtual-threads-available?))
           (let [m
                 (.getMethod Thread "startVirtualThread" (into-array Class [Runnable]))

                 tracked
                 ^Runnable
                 (fn []
                   (let [thread
                         (Thread/currentThread)

                         ^java.util.Set workers
                         running-virtual-workers]

                     (.setName thread (str name))
                     (.add workers thread)
                     (try (.run task) (finally (.remove workers thread)))))]

             (.invoke m nil (object-array [tracked])))
           (doto (Thread. ^Runnable task (str name)) (.setDaemon true) (.start)))]

     (reify
       java.util.concurrent.Future
         (cancel [_ may-interrupt-if-running] (.cancel task may-interrupt-if-running))
         (isCancelled [_] (.isCancelled task))
         (isDone [_] (.isDone task))
         (get [_] (.get task))
         (get [_ timeout unit] (.get task timeout unit))
       clojure.lang.IDeref
         (deref [_] (.get task))
       clojure.lang.IBlockingDeref
         (deref [_ timeout-ms timeout-val]
           (try (.get task timeout-ms java.util.concurrent.TimeUnit/MILLISECONDS)
                (catch java.util.concurrent.TimeoutException _ timeout-val)))
       clojure.lang.IPending
         (isRealized [_] (.isDone task))))))

(defn cancellation-token
  "Construct a fresh cancellation token.

   The token bundles three things every cancellable boundary needs:
     - `::flag`      — cooperative boolean atom, polled at iteration
                        boundaries by callers that can return
                        gracefully.
     - `::callbacks` — vec of `[id thunk]` pairs registered by in-flight workers.
                        Nil means `cancel!` closed the registry.
     - `::reason`    — WHO fired the cancel, stamped by `cancel!` and read
                        back with `cancel-reason`. Downstream every cancel
                        looks identical (a thread interrupt), so without
                        this stamp a self-inflicted cancel (stall watchdog,
                        shutdown) is indistinguishable from a user Esc.

   `cancellation-set-future!` (legacy single-future API) is kept for
   call sites that have not migrated yet; it now routes through the
   callback registry too so behaviour stays identical."
  []
  {::flag (atom false) ::callbacks (atom []) ::reason (atom nil)})

(defn cancellation-atom
  "Cooperative flag atom — read with `@` at iteration boundaries when
   the consumer can return without external help."
  [token]
  (::flag token))

(defn cancelled?
  "True once `cancel!` has been called on this token."
  [token]
  (boolean (some-> token
                   ::flag
                   deref)))

(defn when-live!
  "Run `f` only while the token is live, in the same critical section used by
   [[cancel!]]. Use for a short publication step, not cleanup or I/O."
  [token f]
  (if-let [flag (cancellation-atom token)]
    (locking flag
      (when-not @flag (f)))
    (f)))

(defn cancel-reason
  "Why this token was cancelled — the `reason` of the FIRST `cancel!` call,
   or nil when it was never cancelled (or came from a hand-built token).

   Cancellation is the one turn outcome with no stack trace worth reading:
   the loop only sees an interrupt. Callers log this so a post mortem can
   tell a user stop from the daemon cancelling its own turn."
  [token]
  (some-> token
          ::reason
          deref))

(defn on-cancel!
  "Register a no-arg `thunk` to fire the moment `cancel!` is invoked
   on `token`. Returns a `dispose!` thunk the caller MUST invoke when
   the cancellable work finishes normally — otherwise callbacks
   accumulate for the token's lifetime.

   If `cancel!` has already fired on this token, `thunk` runs
   synchronously here and `dispose!` is a no-op. This matches the
   contract every consumer wants: registering AFTER cancellation
   must still cancel, not silently swallow the request.

   Replaces the atom-watch pattern earlier eval boundaries hand-rolled:
   one shared callback list, no per-consumer add-watch / remove-watch
   plumbing, no risk of leaving a watch on the flag after the worker
   finishes."
  [token thunk]
  (when (and token (fn? thunk))
    (let [cb-id
          (Object.)

          callbacks
          (::callbacks token)

          [before after]
          (swap-vals! callbacks (fn [cbs]
                                  (if (or (nil? cbs) (cancelled? token))
                                    cbs
                                    (conj cbs [cb-id thunk]))))]

      ;; Cancel closes the registry, even if it is empty. A retry that sees the
      ;; closed registry fires here instead of adding to the drained batch.
      (when (identical? before after) (try (thunk) (catch Throwable _ nil)))
      (fn dispose! []
        (swap! callbacks (fn [cbs]
                           (when cbs (filterv #(not (identical? cb-id (first %))) cbs))))))))

(defn cancellation-set-future!
  "Register a worker `Future` so `cancel!` interrupts it. Thin
   convenience over `on-cancel!`: wraps `.cancel(true)` in a thunk
   and discards the returned `dispose!` (the future's own completion
   makes the second cancel a no-op).

   Returns the future for convenient threading."
  [token ^java.util.concurrent.Future fut]
  (when (and token fut)
    (on-cancel! token
                (fn []
                  (try (.cancel fut true) (catch Throwable _ nil)))))
  fut)

(defn cancel!
  "Abort the in-flight turn. Flips the cooperative flag and runs every registered
   `on-cancel!` callback exactly once. Each callback is wrapped in its own
   `try`/`catch` so one bad consumer cannot starve the rest.

   The callback list is atomically drained before callbacks run. Repeated stops
   from a user, watchdog, or shutdown therefore preserve the first reason without
   re-entering a turn's terminal/unwind path.

   `reason` names the ORIGIN (`:client-cancel-turn`, `:stall-watchdog`,
   `:gateway-shutdown`, …). The first one wins and is read back with
   [[cancel-reason]]. The one-arity call records `:unspecified`."
  ([token] (cancel! token :unspecified))
  ([token reason]
   (when token
     (let [flag
           (::flag token)

           [callbacks _]
           (locking flag
             (when-let [stamp (::reason token)]
               (try (swap! stamp #(or % reason :unspecified)) (catch Throwable _ nil)))
             (try (reset! flag true) (catch Throwable _ nil))
             (reset-vals! (::callbacks token) nil))]
       (doseq [[_ thunk] callbacks]
         (try (thunk) (catch Throwable _ nil)))))
   nil))

(defn ^:private cancellation-cause?
  "Walk an exception's cause chain looking for an `InterruptedException`.
   Some HTTP libs wrap thread interruption in a runtime exception, so
   the obvious `(instance? InterruptedException e)` check misses them."
  [^Throwable e]
  (loop [t e]
    (cond (nil? t) false
          (instance? InterruptedException t) true
          (instance? java.util.concurrent.CancellationException t) true
          :else (recur (.getCause t)))))

(defn cancellation?
  "True if the given throwable was caused by a `cancel!` call. Channels
   should treat this as a normal (cancelled) outcome rather than an
   error and avoid showing stack traces."
  [^Throwable e]
  (cancellation-cause? e))

(defn preserve-interrupt!
  "Re-arm THIS thread's interrupt flag when `t` is, or wraps, an
   `InterruptedException`, and answer whether it did.

   The JVM CLEARS the flag as it throws, so a best-effort
   `(catch Throwable _ ...)` around anything that BLOCKS -- `.waitFor` on a
   subprocess, `Thread/sleep`, an unbounded `deref` -- silently EATS the
   cancellation: [[cancel!]] interrupted the turn, the handler answered its
   fallback value, and the thread polled on to its own deadline as if nothing
   had happened. Every catch-all that can see a blocking call runs this FIRST:
   the fallback value still stands (the measurement, the git output, the token
   really is unavailable), while the cancellation survives to the next
   interruptible call, which throws at once.

   `CancellationException` is deliberately NOT re-armed -- some OTHER future was
   cancelled; this thread was never interrupted, and pretending otherwise would
   abort work nobody asked to stop."
  [^Throwable t]
  (let [interrupted? (loop [x t]
                       (cond (nil? x) false
                             (instance? InterruptedException x) true
                             :else (recur (.getCause x))))]
    (when interrupted? (.interrupt (Thread/currentThread)))
    interrupted?))
