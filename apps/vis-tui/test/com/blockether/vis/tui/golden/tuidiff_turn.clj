(ns com.blockether.vis.tui.golden.tuidiff-turn
  "Record turn streams from the real gateway without a model provider."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [com.blockether.vis.contract.activity :as activity]
            [com.blockether.vis.internal.content :as content]
            [com.blockether.vis.internal.gateway.server :as gateway]
            [com.blockether.vis.internal.loop :as loop]
            [com.blockether.vis.internal.persistance.sqlite.core :as db]
            [com.blockether.vis.internal.session.cancellation :as cancel]
            [com.blockether.vis.tui.golden.tuidiff :as base]))

(def ^:private code "print(2 + 2)")
(def ^:private thinking "Check the sample calculation.")
(def ^:private note "The sample adds two and two.")
(def ^:private markdown
  (str "The answer is **four**.\n\n```python\nprint(2 + 2)\n```\n\n"
       "````vis-image\n[Image #1: sample.png]\n"
       "/tmp/tuidiff-turn/project/sample.png\nimage/png\n1x1\n72 B\n````"))

(defn- fixture [name]
  (json/read-json (slurp (io/resource (str "vis-contract/fixtures/" name ".json")))))

(defn- render-turn!
  "Replace the worker, not the gateway, stream encoder, storage or client."
  [sid request {:keys [session-turn-id cancel-token hooks]}]
  (let [store (loop/db-info)
        tid session-turn-id
        projection (activity/from-wire (get (nth (fixture "activity-shell") 5) "projection"))
        emit! (fn [phase data] ((:on-chunk hooks) (assoc data :phase phase :iteration 1)))
        stop? (= request "Wait for a stop")]
    (db/db-store-session-turn!
      store {:parent-session-id sid :session-turn-id tid :user-request request :status :running})
    (emit! :reasoning {:thinking (if stop? "Waiting for a stop." thinking)})
    (if stop?
      (do (try (while (not (cancel/cancelled? cancel-token)) (Thread/sleep 25))
               (catch InterruptedException _))
          (let [answer (content/with-cancel-notice [] tid (cancel/cancel-reason cancel-token))]
            (when ((:claim-terminal! hooks))
              (db/db-update-session-turn! store tid {:status :cancelled :content answer}))
            {:status :cancelled :answer answer}))
      (do
        (Thread/sleep 2800)
        (emit! :content {:content note})
        (Thread/sleep 2800)
        (emit! :form-start {:position 0 :code code})
        (emit! :form-activity {:position 0 :activity projection})
        (Thread/sleep 2800)
        (let [tokens {"input" 1200 "input_regular" 1200 "output" 240}
              cost {"input_cost" 0.0024 "output_cost" 0.0012 "total_cost" 0.0036}
              answer [(content/prose "sample-result" markdown)]
              picture (->> (get (fixture "app-pictures") "accepted")
                           (some #(when (= "png" (get % "name")) (get % "picture"))))
              iteration (db/db-store-iteration!
                          store {:session-turn-id tid :thinking thinking :assistant-prose note
                                 :code code :duration-ms 1200 :tokens tokens :cost-usd 0.0036
                                 :forms [{:tag :observation :src code :stdout "4" :activity projection}]
                                 :attachments [{:filename "sample.png" :media-type "image/png"
                                                :base64 (get picture "data")}]})]
          (emit! :form-result {:position 0 :code code :stdout "4"})
          (emit! :iteration-final {:done? true :thinking thinking :assistant-prose note
                                   :iteration-id iteration :attachment-count 1})
          (when ((:claim-terminal! hooks))
            (db/db-update-session-turn!
              store tid {:status :done :content answer :iteration-count 1 :duration-ms 8400
                         :tokens tokens :cost cost}))
          {:status :done :answer answer :iteration-count 1 :duration-ms 8400
           :tokens tokens :cost cost})))))

(defn -main
  "Start an isolated test gateway. Set VIS_HOME to an empty folder."
  [port root]
  (when-not (seq (System/getenv "VIS_HOME"))
    (throw (ex-info "Set VIS_HOME to an empty temporary folder" {})))
  (#'base/seed! (.getCanonicalPath (io/file root)))
  (with-redefs [loop/send! render-turn!]
    (let [{:keys [host port]} (gateway/start! {:port (parse-long port)})]
      (println (str "Gateway ready at http://" host ":" port))
      (flush)
      @(promise))))
