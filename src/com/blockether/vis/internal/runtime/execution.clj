(ns com.blockether.vis.internal.runtime.execution
  "Host execution and checkpoint gates for session runtimes."
  (:require [clojure.string :as str]
            [com.blockether.vis.internal.context.loop :as ctx-loop]
            [com.blockether.vis.internal.persistance.core :as persistance]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.util :as util]))

(defn- stage!
  [adapter context sid previous]
  (let [{:keys [source source-file values inventory omissions]} (runtime/capture adapter context)]
    (when (string? source)
      (checkpoint/stage! sid previous (runtime/snapshot adapter) source-file (* 4 1024 1024)
                         (util/utf8 source)
        (fn [dir prior _]
          (when (> (reduce + 0 (map alength (vals values))) (* 128 1024 1024))
            (throw (checkpoint/snapshot-fault :artifact-size)))
          {"values" (into {} (map (fn [[nm raw]]
                                   [nm (checkpoint/stage-blob! dir prior (* 16 1024 1024) raw)])) values)
           "inventory" inventory "omissions" (or omissions {})})))))

(defn run-block!
  [environment source options]
  (let [adapter (runtime/adapter environment)]
    (if (runtime/python-session? environment)
      ;; Python keeps its existing worker rollover, limits and snapshot diagnostics.
      (runtime/eval-block! adapter environment source options)
      (let [_ (when-not (runtime/enterable? environment)
                (throw (ex-info "Session runtime is not enterable" {:runtime-id (:runtime-id environment)})))
            context (runtime/context environment)
            sid (:session-id environment)
            generation (:environment-id environment)
            token (:cancel-token environment)
            turn-id (:session-turn-id (ctx-loop/read-turn-state environment))
            persistent? (contains? (runtime/snapshot adapter) "format_id")
            owner (when (and persistent? (not (cancellation/cancelled? token)))
                    (checkpoint/begin-snapshot! sid (or (:gateway-turn-id environment) turn-id) generation))
            unregister! (cancellation/on-cancel! token #(runtime/cancel! adapter context true))]
        (try
          (let [result (if (cancellation/cancelled? token)
                         {:error {:message "Runtime block cancelled"}}
                         (runtime/eval-block! adapter environment source options))
                discard? (or (:timeout? result) (:error result) (cancellation/cancelled? token))
                save (when persistent?
                       (checkpoint/publish! sid turn-id generation owner
                         (partial cancellation/when-live! token) (not discard?)
                         #(runtime/probe adapter environment) #(stage! adapter context sid %) (fn [] nil)))]
            (when (or discard? (cancellation/cancelled? token))
              (reset! (:runtime/retired? environment) true)
              (runtime/close! adapter environment))
            (when (:first-turn? save)
              (checkpoint/prune-turns! sid
                (conj (mapv (comp str :id) (persistance/db-list-session-turns-meta (:db-info environment) sid))
                      (str turn-id))
                8))
            (cond-> result
              save (assoc :snapshot save)
              (contains? #{:refused :failed :unavailable :partial} (:status save))
              (update :stdout #(str % (when (seq %) "\n") "Runtime snapshot " (name (:status save))
                                    (when-let [omitted (seq (sort (keys (:omissions save))))]
                                      (str ": missing " (str/join ", " omitted)))
                                    ".\n"))))
          (catch Throwable t
            (reset! (:runtime/retired? environment) true)
            (runtime/close! adapter environment)
            (throw t))
          (finally (when unregister! (unregister!))))))))
