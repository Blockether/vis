(ns com.blockether.vis.internal.loop-cache-memory-test
  (:require [com.blockether.vis.internal.loop :as lp]
            [com.blockether.vis.internal.loop.environment :as loop-env]
            [com.blockether.vis.internal.loop.transcript :as transcript]
            [com.blockether.vis.internal.persistance.core :as persistance]
            [com.blockether.vis.internal.util :as util]
            [com.blockether.vis.test-session :as session]
            [lazytest.core :refer [defdescribe expect it set-ns-context!]]))

(set-ns-context! session/contexts)

(defdescribe request-cache-does-not-retain-message-payloads-test
             (it "request cache does not retain message payloads"
                 (let [history
                       (atom {})

                       text
                       (apply str (repeat 100000 "payload"))]

                   (#'transcript/note-prompt-cache-request!
                    history
                    :openai
                    "model"
                    {:id "cache-context" :fixed-prefix-weight 0}
                    [{:role "user" :content text}]
                    1000
                    0
                    1000)
                   (expect (not-any? #(and (string? %) (= text %)) (tree-seq coll? seq @history)))
                   (expect (nil? (get-in @history [[:openai "model"] :messages]))))))

(defdescribe request-cache-bounds-route-history-test
             (it "request cache bounds route history"
                 (let [history (atom {})]
                   (dotimes [i 100]
                     (#'transcript/note-prompt-cache-request!
                      history
                      :openai
                      (str "model-" i)
                      {:id "cache-context" :fixed-prefix-weight 0}
                      [{:role "user" :content "hello"}]
                      1000
                      0
                      1000))
                   (expect (<= (count @history) 8)))))

(defdescribe
  request-cache-weak-hints-are-optional-test
  (it
    "request cache weak hints are optional"
    (let [history
          (atom {})

          context
          {:id "cache-context" :fixed-prefix-weight 0}

          messages
          [{:role "system" :content "stable"} {:role "user" :content "question"}]]

      (#'transcript/note-prompt-cache-request! history :openai "model" context messages 1000 0 1000)
      (doseq [reference (get-in @history [[:openai "model"] :message-refs])]
        (.clear ^java.lang.ref.WeakReference reference))
      (let [sample (#'transcript/note-prompt-cache-request!
                    history
                    :openai
                    "model"
                    context
                    (conj messages {:role "assistant" :content "answer"})
                    1100
                    500
                    1001)]
        (expect (= :append-only (:continuity sample)))
        (expect (= 1000 (:reusable-tokens sample)))))))

(defdescribe prompt-cache-estimation-work-test
  (it "does not search old breakpoints for an exact append"
      (let [history (atom {})
            context {:id "cache-context" :fixed-prefix-weight 3}
            messages [{:role "user" :content "one"}]
            calls (atom 0)
            note (fn [msgs input ms]
                   (transcript/note-prompt-cache-request! history :anthropic "model" context msgs input 0 ms))]
        (note messages 100 1)
        (with-redefs-fn {#'transcript/shared-cache-breakpoint-prefix-count (fn [& _] (swap! calls inc) 1)}
          (fn []
            (expect (= {:continuity :append-only :reusable-tokens 100 :reuse-kind :exact}
                       (note (conj messages {:role "assistant" :content "two"}) 200 2)))
            (expect (zero? @calls)))))))

(defdescribe
  request-cache-retains-expiry-denominator-across-route-switches-test
  (it
    "request cache retains expiry denominator across route switches"
    (let [history
          (atom {})

          context
          {:id "cache-context" :fixed-prefix-weight 0}

          messages
          [{:role "user" :content "question"}]]

      (#'transcript/note-prompt-cache-request! history :openai "old" context messages 1000 0 1)
      (#'transcript/note-prompt-cache-request! history :openai "new" context messages 1000 0 400000)
      (let [sample (#'transcript/note-prompt-cache-request!
                    history
                    :openai
                    "old"
                    context
                    messages
                    1100
                    0
                    400001)]
        (expect (= :expired (:continuity sample)))
        (expect (= 1000 (:reusable-tokens sample)))))))

(defdescribe
  request-cache-message-budget-does-not-disable-disk-checkpoints-test
  (it
    "request cache message budget does not disable disk checkpoints"
    (let [history
          (atom {})

          messages
          (vec (repeat 5 {:role "user" :content "small"}))]

      (with-redefs-fn {#'transcript/PROMPT_CACHE_MESSAGE_LIMIT 2}
        (fn []
          (#'transcript/note-prompt-cache-request!
           history
           :openai
           "model"
           {:id "cache-context" :fixed-prefix-weight 0}
           messages
           1000
           0
           1000)
          (let [entry
                (get @history [:openai "model"])

                completed
                (#'transcript/completed-prompt-cache-entry
                 entry
                 messages
                 1
                 []
                 1
                 {:role "assistant" :content "answer"})]

            (expect (empty? (:fingerprints entry)))
            (expect (= messages (:messages completed)))
            (expect (= 5 (count (:weights completed))))
            (expect (empty? (:fingerprints (#'transcript/compact-prompt-cache-entry
                                            completed))))))))))

(defdescribe
  exact-checkpoint-survives-restart-without-live-payload-retention-test
  (it
    "exact checkpoint survives restart without live payload retention"
    (let [dir
          (.toFile (java.nio.file.Files/createTempDirectory
                     "vis-cache-memory"
                     (make-array java.nio.file.attribute.FileAttribute 0)))

          db-path
          (.getPath (java.io.File. dir "vis.mdb"))

          route
          [:openai "model"]

          context
          {:id "cache-context" :fixed-prefix-weight 0}

          stable
          [{:role "system" :content "stable"}]

          request
          (conj stable
                {:role "user" :content "question"}
                {:role "assistant"
                 :content
                 [{:type "thinking" :thinking "reasoning" :signature "exact-provider-signature"}]})

          answer
          {:role "assistant" :content "answer"}

          session-id
          (atom nil)]

      (try
        (let [environment (session/create-environment ::router {:db db-path})]
          (try (reset! session-id (:session-id environment))
               (reset! (:standing-ctx-atom environment) {:block "standing" :baseline {}})
               (#'transcript/note-prompt-cache-request!
                (:prompt-cache-history-atom environment)
                :openai
                "model"
                context
                request
                1000
                0
                (util/now-ms))
               (#'transcript/persist-prompt-cache-state!
                environment
                :openai
                "model"
                {:messages request
                 :turn-position 1
                 :summaries []
                 :stable-message-count 1
                 :assistant-message answer})
               (expect (nil? (get-in @(:prompt-cache-history-atom environment) [route :messages])))
               (expect (nil? (get-in @(:prompt-cache-history-atom environment)
                                     [route :completed-turn])))
               (finally (loop-env/dispose-environment! environment))))
        (let [environment (session/create-environment ::router {:db db-path :session @session-id})]
          (try (let [history @(:prompt-cache-history-atom environment)
                     state (#'transcript/load-prompt-cache-state
                            (:db-info environment)
                            (:session/state-id environment))
                     user [{:role "user" :content "follow-up"}]
                     base (#'transcript/resumable-prompt-message-base
                           state
                           :openai
                           "model"
                           context
                           2
                           []
                           stable
                           user)]

                 (expect (nil? (get-in history [route :messages])))
                 (expect (nil? (get-in history [route :completed-turn])))
                 (expect (= (into (conj request answer) user) (:messages base)))
                 (persistance/db-set-session-prompt-cache-state! (:db-info environment)
                                                                 (:session/state-id environment)
                                                                 nil)
                 (expect (nil? (#'transcript/load-prompt-cache-state
                                (:db-info environment)
                                (:session/state-id environment)))))
               (finally (loop-env/dispose-environment! environment))))
        (finally (doseq [file (reverse (file-seq dir))]
                   (.delete ^java.io.File file)))))))

(defdescribe live-env-lookup-never-builds-an-environment-test
             (it "answers only a cached environment"
                 (let [id
                       (java.util.UUID/randomUUID)

                       built
                       (atom 0)]

                   (with-redefs [loop-env/cache
                                 (atom {})

                                 loop-env/open-env!
                                 (fn [& _]
                                   (swap! built inc)
                                   {:session-id id})]

                     (expect (nil? (lp/live-env-for id)))
                     (expect (nil? (lp/live-env-for (str id))))
                     (expect (zero? @built))
                     (expect (empty? @loop-env/cache))
                     (swap! loop-env/cache assoc id {:environment {:marker :live}})
                     (expect (= {:marker :live} (lp/live-env-for (str id))))))))
