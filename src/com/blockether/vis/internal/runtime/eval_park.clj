(ns com.blockether.vis.internal.runtime.eval-park
  "A bounded pause of the local timer of an active session worker."
  (:require [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.internal.config.runtime-settings :as settings])
  (:import (java.util.concurrent TimeUnit)))

(def ^:private ack-ms 1000)

(def ^:private budget-ms
  (get-in (document/schema-document "runtime-protocol") ["$defs" "eval_park_budget_ms" "maximum"]))

(defn state
  "Create one park state per eval. `deadline` is a monotonic timer read by the host wall."
  [deadline control]
  (assoc control
    :deadline deadline
    :lease (atom nil)
    :ack (atom nil)))

(defn acknowledge!
  "Deliver a reply to the outstanding park or resume request, if it matches."
  [{:keys [ack]} frame]
  (when-let [{:keys [id reply] :as pending} (some-> ack
                                                    deref)]
    (when (and (= id (get frame "id")) (compare-and-set! ack pending nil))
      (deliver reply frame)
      true)))

(defn- exchange!
  [{:keys [ack block deadline send! fail!]} expires id op fields park]
  (let [reply
        (promise)

        until
        (min (long expires) (+ (System/nanoTime) (.toNanos TimeUnit/MILLISECONDS ack-ms)))]

    (reset! deadline until)
    (reset! ack {:id id :reply reply})
    (try (try (send! (str op "_request")
                     (assoc fields
                       "id" id
                       "op" op
                       "block" block))
              (catch InterruptedException e (throw e))
              (catch Exception _ (fail! :failed)))
         (let [frame
               (deref reply (max 0 (.toMillis TimeUnit/NANOSECONDS (- until (System/nanoTime)))) nil)

               value
               (get frame "value")]

           (cond (or (nil? frame) (<= until (System/nanoTime))) (fail! :park-timeout)
                 (not (and (document/valid-json? "runtime-protocol" "reply" frame)
                           (document/valid-json? "runtime-protocol" "eval_park_result" value)
                           (= park (get value "park"))))
                 (fail! :failed)))
         (finally (reset! ack nil)))))

(defn- enter!
  [{:keys [closed? deadline lease next-id] :as state}]
  (locking lease
    (when-not (closed?)
      (if @lease
        (do (when (<= (long (:expires @lease)) (System/nanoTime)) ((:fail! state) :park-timeout))
            (swap! lease update :depth inc))
        (let [id
              (next-id)

              expires
              (+ (System/nanoTime) (.toNanos TimeUnit/MILLISECONDS budget-ms))]

          (exchange! state expires id "park_eval" {"budget_ms" budget-ms} id)
          ;; Do not lift the host wall until the worker acknowledges the park.
          (let [release (settings/hold-blocking-wall!)]
            (reset! lease {:id id :expires expires :depth 1 :release release})
            (reset! deadline expires))))
      true)))

(defn- leave!
  [{:keys [closed? deadline lease next-id] :as state}]
  (locking lease
    (let [{:keys [id expires depth release]} @lease]
      (if (> (long depth) 1)
        (swap! lease update :depth dec)
        (try (when-not (closed?) (exchange! state expires (next-id) "resume_eval" {"park" id} id))
             (finally (release) (reset! lease nil) (reset! deadline nil)))))))

(defn with-call!
  "Acquire a lease at the first blocking wait. Keep it through the host call so
   successive polls do not need more handshakes. Concurrent calls share the lease."
  [state f]
  (let [scope (atom :open)]
    (try (binding [settings/*blocking-wall-park* (fn [thunk]
                                                   (locking scope
                                                     (when (and (= :open @scope) (enter! state))
                                                       (reset! scope :parked)))
                                                   (thunk))]
           (f))
         (finally (when (= :parked (locking scope (first (reset-vals! scope :closed))))
                    (leave! state))))))
