(ns com.blockether.vis.internal.python.worker-peer
  "Host-side client of the runtime worker's JSON-line protocol.
   Dispatch and cancellation stay in Vis; interpreter operations live in the runtime."
  (:require [charred.api :as json]
            [clojure.string :as str]
            [com.blockether.vis.internal.util :as util])
  (:import (java.io BufferedReader BufferedWriter InputStreamReader OutputStreamWriter)
           (java.nio.channels Channels SocketChannel)
           (java.nio.charset StandardCharsets)
           (java.util.concurrent ExecutionException
                                 Executors
                                 ExecutorService
                                 Future
                                 FutureTask
                                 LinkedBlockingQueue
                                 ThreadPoolExecutor
                                 TimeUnit)
           (java.util.concurrent.atomic AtomicLong)))

(set! *warn-on-reflection* true)

(defn- write-executor
  "One thread owns every socket write of a peer. An interrupt of a blocked channel
   write closes the channel, and the worker exits on that EOF (#465). The caller's
   interrupt therefore never reaches the channel. The thread stops when idle."
  ^ExecutorService []
  (doto (ThreadPoolExecutor. 1
                             1
                             30
                             TimeUnit/SECONDS
                             (LinkedBlockingQueue.)
                             (util/daemon-thread-factory "vis-python-worker-write"))
    (.allowCoreThreadTimeOut true)))

(defn peer-over
  "A peer over `channel`: what to read, what to write, who is waiting for a
   reply, and which of the peer's requests this side is still serving."
  [^SocketChannel channel]
  {:channel channel
   :reader (BufferedReader. (InputStreamReader. (Channels/newInputStream channel)
                                                StandardCharsets/UTF_8))
   :writer (BufferedWriter. (OutputStreamWriter. (Channels/newOutputStream channel)
                                                 StandardCharsets/UTF_8))
   :pending (atom {})
   :serving (atom {})
   :rpc-state (atom {})
   :seq (AtomicLong. 0)
   :workers (Executors/newCachedThreadPool (util/daemon-thread-factory "vis-python-worker"))
   :writes (write-executor)})

(defn lifecycle-stop-reply
  "The reply that a pending call gets when Vis stops its worker on purpose, such as a
   retirement after a failed block or a disposal. The keyword key cannot come from
   the JSON wire, so a guest cannot send it."
  [message]
  {"error" message ::lifecycle-stop true})

(defn lifecycle-stop?
  "True when `t` or one of its causes is a call that Vis ended because it stopped the
   worker on purpose (see [[lifecycle-stop-reply]]), not a failure of the call."
  [t]
  (boolean (some #(::lifecycle-stop (ex-data %)) (take-while some? (iterate ex-cause t)))))

(defn send-line!
  "Write one message on the peer's write thread and wait until it is written.
   The single thread keeps each line whole. An interrupt does not stop the wait:
   a closed channel ends the write, and the interrupt stays set for the caller."
  [peer message]
  (let [^BufferedWriter writer
        (:writer peer)

        line
        (util/json-str message)

        ^Future written
        (.submit ^ExecutorService (:writes peer)
                 ^Callable
                 (fn []
                   (.write writer ^String line)
                   (.write writer "\n")
                   (.flush writer)
                   nil))]

    (loop [interrupted? false]
      (let [outcome (try (.get written)
                         ::written
                         (catch InterruptedException _ ::interrupted)
                         (catch ExecutionException error
                           (when interrupted? (.interrupt (Thread/currentThread)))
                           (throw (.getCause error))))]
        (if (identical? ::interrupted outcome)
          (recur true)
          (when interrupted? (.interrupt (Thread/currentThread))))))))

(defn- begin-rpc!
  [peer direction message]
  (let [thread
        (Thread/currentThread)

        record
        {:id (get message "id")
         :op (get message "op")
         :call (get message "call")
         :task (:task (meta message))
         :session (get message "session")
         :tool (get message "tool")
         :started-ms (util/now-ms)
         :thread-id (.threadId thread)
         :thread thread}]

    (swap! (:rpc-state peer) assoc-in [direction :active (:id record)] record)))

(defn- finish-rpc!
  [peer direction id status]
  (swap! (:rpc-state peer) (fn [state]
                             (if-let [record (get-in state [direction :active id])]
                               (-> state
                                   (update-in [direction :active] dissoc id)
                                   (assoc-in [direction :last-completed]
                                             (-> record
                                                 (dissoc :thread)
                                                 (assoc :status status
                                                        :finished-ms (util/now-ms)))))
                               state))))

(defn rpc-snapshot
  "Payload-free last completions and active calls in both directions, including
   active caller stacks (also virtual threads). At most 64 calls and frames per direction.
   Cancellation does not remove a request still owed a real guest reply."
  [peer]
  (let [now (util/now-ms)]
    (into {}
          (for [[direction {:keys [active last-completed]}] @(:rpc-state peer)]
            [direction
             {:last-completed last-completed
              :active-count (count active)
              :active (mapv (fn [record]
                              (let [^Thread thread (:thread record)]
                                (-> record
                                    (dissoc :thread)
                                    (assoc :elapsed-ms (- now (long (:started-ms record)))
                                           :thread-state (str (.getState thread))
                                           :stack (mapv str (take 64 (.getStackTrace thread)))))))
                            (take 64 (sort-by :id (vals active))))}]))))

(defn request!
  "Ask the peer `message` and answer its reply value; its error throws here.
   `timeout-ms` bounds CONTROL messages only; ordinary work waits for its real
   result. Pending replies survive caller cancellation until the child replies
   or closes, so cancellation can still watch the actual guest execution.
   Message metadata may supply `:admit!` to guard registration and
   `:await-reply!` to wait on the promise with a movable deadline."
  ([peer message] (request! peer message nil))
  ([peer message timeout-ms]
   (let [id
         (.incrementAndGet ^AtomicLong (:seq peer))

         waiting
         (promise)]

     (let [register! (fn []
                       (begin-rpc! peer :outbound (assoc message "id" id))
                       (swap! (:pending peer) assoc id waiting))]
       (if-let [admit! (:admit! (meta message))]
         (admit! register!)
         (register!)))
     (try (send-line! peer (assoc message "id" id))
          (catch Throwable error
            (swap! (:pending peer) dissoc id)
            (finish-rpc! peer :outbound id :send-failed)
            (deliver waiting {"error" (ex-message error)})
            (throw error)))
     (let [reply (if-let [await-reply! (:await-reply! (meta message))]
                   (await-reply! waiting ::timed-out)
                   (if timeout-ms (deref waiting (long timeout-ms) ::timed-out) @waiting))]
       (when (identical? ::timed-out reply)
         (throw (ex-info (str "the python worker did not answer " (get message "op"))
                         {:type :vis/python-worker-timeout
                          :op (get message "op")
                          :timeout-ms timeout-ms})))
       (if (contains? reply "error")
         (throw (ex-info (str (get reply "error"))
                         (cond-> {:type :vis/python-worker :op (get message "op")}
                           (::lifecycle-stop reply)
                           (assoc ::lifecycle-stop true))))
         (get reply "value"))))))

(defn- submit-host-call!
  [peer serve message]
  (let [id (get message "id")
        task (FutureTask.
               ^Runnable
               (fn []
                 (begin-rpc! peer :inbound message)
                 (try (serve peer message)
                      (finish-rpc! peer :inbound id :ok)
                      (catch Throwable error
                        (finish-rpc! peer :inbound id :failed)
                        (throw error))))
               nil)]
    ;; The cancel snapshot sees this call even if the executor has not run it.
    (swap! (:serving peer) assoc id {:call (get message "call") :tool (get message "tool") :task task})
    (try (.execute ^ExecutorService (:workers peer) task)
         (catch Throwable error
           (swap! (:serving peer) dissoc id)
           (throw error)))))

(defn pump!
  "Read this peer until it closes: a reply settles whoever waits for it, a
   request goes to `serve` on a thread of its own — serving inline would stall
   the pump behind a call that is itself waiting on this peer. The optional
   `:receive-event!` handler on `serve` runs on the pump and must not wait on the peer.

   On close every pending call fails with `reason`, because a caller parked on a
   child that has died would otherwise wait forever."
  [peer serve reason]
  (try (loop []

         (when-let [line (.readLine ^BufferedReader (:reader peer))]
           (when-not (str/blank? line)
             (let [message (json/read-json line :key-fn identity)]
               (cond
                 (contains? message "op") (submit-host-call! peer serve message)
                 (contains? message "event")
                 (when-let [receive! (:receive-event! (meta serve))] (receive! message))
                 :else
                 (let [id (get message "id")
                       [pending _] (swap-vals! (:pending peer) dissoc id)]
                   (finish-rpc! peer :outbound id (if (contains? message "error") :failed :ok))
                   (some-> (get pending id)
                           (deliver message))))))
           (recur)))
       (catch Throwable _ nil)
       (finally (let [[pending _] (reset-vals! (:pending peer) {})]
                  (doseq [[id waiting] pending]
                    (finish-rpc! peer :outbound id :closed)
                    (deliver waiting {"error" (reason)})))
                (.shutdownNow ^ExecutorService (:workers peer))
                (.shutdown ^ExecutorService (:writes peer)))))

(defn claim-reply!
  "True exactly once per served request `id`: whoever answers it first — the tool
   that finished, or the interrupt that failed it — is the only answer the child
   ever reads. A late answer for an id already claimed is dropped here, never sent."
  [peer id]
  (let [[before _] (swap-vals! (:serving peer) dissoc id)]
    (contains? before id)))
