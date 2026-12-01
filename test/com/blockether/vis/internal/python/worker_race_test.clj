(ns com.blockether.vis.internal.python.worker-race-test
  (:require [charred.api :as json]
            [com.blockether.vis.internal.python.host :as python-host]
            [com.blockether.vis.internal.python.worker :as worker]
            [com.blockether.vis.internal.python.worker-peer :as peer]
            [lazytest.core :refer [around-each defdescribe expect it set-ns-context!]])
  (:import (clojure.lang IBlockingDeref IDeref)
           (java.io BufferedReader StringReader)
           (java.util.concurrent ExecutorService Executors LinkedBlockingQueue TimeUnit)))

(set-ns-context! [(around-each [f]
                               (with-redefs-fn {#'worker/workers (atom {})
                                                #'worker/worker-starts (atom {:generation 0
                                                                              :stopping 0})
                                                #'worker/worker-policy-fns (atom {})
                                                #'worker/retired-workers (atom {})
                                                #'worker/kept-children (atom #{})
                                                #'worker/spares (atom {})
                                                #'worker/spare-dirs (atom #{})
                                                #'worker/spare-warmup (atom nil)}
                                 f))])

(defn- await-result [result] (deref result 5000 ::timed-out))

(defdescribe
  late-spare-stop-test
  (it
    "stops a spare that finishes closing warm-up after shutdown returns"
    (let [state
          {:peer ::spare}

          closing
          (promise)

          closed
          (promise)

          waiting
          (promise)

          stopped
          (promise)

          stop-thread
          (promise)

          start-spare!
          @#'worker/start-spare!

          stop-thread!
          @#'worker/stop-thread!]

      (with-redefs-fn {#'worker/STOP_ALL_MS 0
                       #'worker/start! (constantly state)
                       #'peer/request!
                       (fn [_ message]
                         (when (= "close" (get message "op")) (deliver closing true) @closed))
                       #'worker/start-spare!
                       (fn [packages]
                         (let [spare (start-spare! packages)]
                           (reify
                             IDeref
                               (deref [_] (deliver waiting true) @spare)
                             IBlockingDeref
                               (deref [_ _ timeout] (deliver waiting true) timeout))))
                       #'worker/stop-thread! (fn [f]
                                               (let [thread (stop-thread! f)]
                                                 (deliver stop-thread thread)
                                                 thread))
                       #'worker/stop-state! (fn [state]
                                              (deliver stopped [state worker/*keep-children?*]))}
        (fn []
          (try (worker/keep-spares! "pass" [nil])
               (expect (true? (await-result closing)))
               (expect (nil? (worker/stop!)))
               (expect (true? (await-result waiting)))
               (expect (not (realized? stopped)))
               (finally (deliver closed true)
                        (when (realized? stop-thread) (.join ^Thread @stop-thread 5000))))
          (expect (= [state false] (deref stopped 0 ::not-stopped))))))))

(defdescribe worker-publish-after-stop-test
             (it "does not install a worker whose start crosses shutdown"
                 (doseq [start [(fn []
                                  (worker/start-worker! worker/shared-key))
                                (fn []
                                  (worker/prestart-worker! worker/shared-key "pass"))]]
                   (let [state {:peer ::started}
                         starting (promise)
                         ready (promise)
                         stopped (atom [])]

                     (with-redefs-fn {#'worker/start! (fn [_]
                                                        (deliver starting true)
                                                        @ready
                                                        state)
                                      #'worker/warm-up! (fn [_ _])
                                      #'worker/stop-state! (fn [state]
                                                             (swap! stopped conj
                                                               [state worker/*keep-children?*]))}
                       (fn []
                         (let [request (future (try (start)
                                                    (catch clojure.lang.ExceptionInfo e
                                                      (:type (ex-data e)))))]
                           (try (expect (true? (await-result starting)))
                                (expect (nil? (worker/stop!)))
                                (finally (deliver ready true)))
                           (let [result (await-result request)]
                             (try (expect (empty? @@#'worker/workers))
                                  (expect (= [[state false]] @stopped))
                                  (expect (= :vis/python-worker-stopping result))
                                  (finally (reset! @#'worker/workers {})))))))))))

(defdescribe
  queued-callback-cancel-test
  (it
    "replies to an earlier queued callback, without claiming other or cleanup callbacks"
    (let [lines
          (LinkedBlockingQueue.)

          running
          (promise)

          release
          (promise)

          replies
          (atom {})

          dispatched
          (atom [])

          ^ExecutorService executor
          (Executors/newSingleThreadExecutor)

          transport
          {:reader (proxy [BufferedReader] [(StringReader. "")]
                     (readLine []
                       (let [line (.take lines)]
                         (when-not (= ::closed line) line))))
           :pending (atom {})
           :serving (atom {})
           :rpc-state (atom {})
           :host-sessions (atom #{"owned"})
           :workers executor
           :writes (Executors/newSingleThreadExecutor)}

          submit
          (fn [id call]
            (.add lines
                  (json/write-json-str
                    {"id" id "op" "host" "session" "owned" "tool" (str id) "call" call})))

          pump-barrier!
          (fn []
            (let [read (promise)]
              (swap! (:pending transport) assoc 9 read)
              (.add lines "{\"id\":9,\"value\":true}")
              (= {"id" 9 "value" true} (await-result read))))]

      (swap! @#'worker/workers assoc worker/shared-key {:peer transport})
      (.execute executor #(do (deliver running true) @release))
      (with-redefs-fn {#'worker/alive? boolean
                       #'worker/INTERRUPT_REPLY_MS 10000
                       #'python-host/dispatch (fn [_ tool _]
                                                (swap! dispatched conj tool)
                                                tool)
                       #'peer/send-line!
                       (fn [_ message]
                         (swap! replies update (get message "id") (fnil conj []) message))
                       #'peer/request! (fn [_ _]
                                         (submit 3 "target")
                                         (pump-barrier!))}
        (fn []
          (let [pump (future
                       (peer/pump! transport @#'worker/serve-host-call! (constantly "closed")))]
            (try (expect (true? (await-result running)))
                 (submit 1 "target")
                 (submit 2 "other")
                 (expect (pump-barrier!))
                 (expect (true?
                           (worker/interrupt-call! worker/shared-key "owned" "target" :cancel)))
                 (expect (= #{1} (set (keys @replies))))
                 (expect (string? (get-in @replies [1 0 "error"])))
                 (deliver release true)
                 (.get (.submit executor
                                ^Runnable (fn []))
                       5
                       TimeUnit/SECONDS)
                 (expect (= ["2" "3"] @dispatched))
                 (expect (= [{"id" 2 "value" "2"}] (get @replies 2)))
                 (expect (= [{"id" 3 "value" "3"}] (get @replies 3)))
                 (expect (= 1 (count (get @replies 1))))
                 (finally (deliver release true)
                          (.add lines ::closed)
                          (await-result pump)
                          (.shutdownNow executor)))))))))
