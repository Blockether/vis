(ns com.blockether.vis.internal.view.input-relay
  "Relay form validators to the worker that owns the input receipt."
  (:require [clojure.string :as str]
            [com.blockether.vis.contract.wire :as wire])
  (:import [java.nio.charset StandardCharsets]))

(set! *warn-on-reflection* true)

(def ^:private submission-ms 10000)

(def ^:private request-bytes (* 256 1024))

(defn create
  "Create a private receipt mailbox. Only one submission can hold it at a time."
  [secret-fields remember-secrets!]
  {:state (atom {}) :secret-fields secret-fields :remember-secrets! remember-secrets!})

(defn- deadline ^long [ms] (+ (System/nanoTime) (* 1000000 (long ms))))

(defn- remaining ^long [end] (max 0 (quot (- (long end) (System/nanoTime)) 1000000)))

(defn begin!
  "Claim the mailbox for one submission, or return nil if busy or closed."
  [{:keys [state]}]
  (locking state
    (when-not (or (:closed? @state) (:deadline @state))
      (swap! state assoc :deadline (deadline submission-ms))
      true)))

(defn end!
  "Release the submission claim, including on interruption."
  [{:keys [state]}]
  (locking state (swap! state dissoc :deadline :pending)))

(defn close!
  "Reject any outstanding validation without waiting for the worker."
  [{:keys [state]}]
  (locking state
    (when-let [signal (get-in @state [:pending :signal])]
      (deliver signal "The form is closed."))
    (reset! state {:closed? true})))

(defn wake!
  "Wake a poller after the form answer was delivered."
  [{:keys [state]}]
  (locking state (.notifyAll ^Object state)))

(defn validate!
  "Queue one validator for the current submission and wait for its verdict."
  [{:keys [state]} field index value values]
  (let [id
        (str (random-uuid))

        data
        (wire/->wire {:id id :field field :index index :value value :values values})

        signal
        (promise)]

    (if (> (alength (.getBytes (wire/canonical-json-str data) StandardCharsets/UTF_8))
           request-bytes)
      "The values exceed the validation size limit."
      (if-let [end (locking state
                     (let [{:keys [deadline pending closed?]} @state]
                       (when (and (not closed?) (not pending) deadline (pos? (remaining deadline)))
                         (swap! state assoc :pending {:data data :signal signal})
                         (.notifyAll ^Object state)
                         deadline)))]
        (try (deref signal (remaining end) "The validator did not reply in time.")
             (finally (locking state
                        (when (identical? signal (get-in @state [:pending :signal]))
                          (swap! state dissoc :pending)))))
        "The validator is no longer available."))))

(defn poll!
  "Return a form answer or take one pending worker validation."
  [{:keys [state secret-fields remember-secrets!]} answer wait-ms]
  (let [end (deadline wait-ms)]
    (locking state
      (loop []

        (let [{:keys [pending]} @state
              left (remaining end)]

          (cond (realized? answer) {:answer @answer}
                (and pending (not (:sent? pending)) (pos? (remaining (:deadline @state))))
                (let [data (:data pending)]
                  (remember-secrets! (keep (get data "values") secret-fields))
                  (swap! state assoc-in [:pending :sent?] true)
                  {:validation data})
                (pos? left) (do (.wait ^Object state left) (recur))))))))

(defn verdict!
  "Complete a matching validation after this receipt's owner has taken it."
  [{:keys [state]} id verdict]
  (locking state
    (let [{:keys [deadline pending]} @state]
      (when-not (and (:sent? pending)
                     (= id (get-in pending [:data "id"]))
                     (pos? (remaining deadline)))
        (throw (ex-info "The input validation is no longer pending." {})))
      (swap! state dissoc :pending)
      (deliver (:signal pending) (if (and (string? verdict) (str/blank? verdict)) false verdict))
      {:is-validated true})))
