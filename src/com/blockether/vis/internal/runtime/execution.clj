(ns com.blockether.vis.internal.runtime.execution
  "Host execution and checkpoint gates for session runtimes."
  (:require [clojure.string :as str]
            [com.blockether.vis.internal.context.loop :as ctx-loop]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.persistance.core :as persistance]
            [com.blockether.vis.internal.runtime.block-execution :as block-execution]
            [com.blockether.vis.internal.sandbox.jail :as jail]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.util :as util]))

(defn- stage-inline!
  [adapter context sid previous]
  (let [{:keys [source source-file values inventory omissions]} (runtime/capture adapter context)]
    (when (string? source)
      (checkpoint/stage! sid previous (runtime/snapshot adapter) source-file (* 4 1024 1024)
                         (util/utf8 source)
        (fn [dir prior _]
          (when (> (reduce + 0 (map #(alength ^bytes %) (vals values))) (* 128 1024 1024))
            (throw (checkpoint/snapshot-fault :artifact-size)))
          {"values" (into {} (map (fn [[nm raw]]
                                   [nm (checkpoint/stage-blob! dir prior (* 16 1024 1024) raw)])) values)
           "inventory" inventory "omissions" (or omissions {})})))))

(defn- stage!
  [adapter context sid previous]
  (if (satisfies? runtime/StagedCheckpoint adapter)
    (runtime/stage-checkpoint! adapter
                               context
                               sid
                               previous
                               #(stage-inline! adapter context sid previous))
    (stage-inline! adapter context sid previous)))

(defn admit-block!
  "Under the turn lock, refresh the worker and admit it at the final grant read.
   A later grant applies to the next block."
  [{:keys [session-id grant-owner]} retired-type refresh! prepare!]
  (if-not grant-owner
    (prepare!)
    (let [current! #(or (jail/worker-grant session-id grant-owner)
                        (throw (ex-info "The environment no longer owns the session grant."
                                        {:type retired-type})))]
      (loop []
        (refresh! (current!))
        (let [grant (current!)]
          (if (:stale? grant)
            (recur)
            (let [entry (prepare!)]
              (if (identical? grant (current!)) entry (recur)))))))))

(defn- admit-guest-block!
  [adapter environment]
  (admit-block! environment :vis/runtime-retired
    (fn [grant]
      (when (:stale? grant)
        (runtime/replace-worker! adapter environment)
        (runtime/context environment)
        (jail/worker-grant-current! (:session-id environment) grant)))
    (fn []
      (when-not (runtime/enterable? environment)
        (throw (ex-info "Session runtime is not enterable" {:runtime-id (:runtime-id environment)})))
      (runtime/context environment))))

(defn- run-runtime-block!
  [environment source options]
  (let [adapter (runtime/adapter environment)]
    (if (runtime/python-session? environment)
      ;; Python keeps its existing worker rollover, limits and snapshot diagnostics.
      (runtime/eval-block! adapter environment source options)
      (let [token (:cancel-token environment)
            context (when-not (cancellation/cancelled? token) (admit-guest-block! adapter environment))
            sid (:session-id environment)
            generation (:environment-id environment)
            turn-id (:session-turn-id (ctx-loop/read-turn-state environment))
            persistent? (contains? (runtime/snapshot adapter) "format_id")
            owner (when (and persistent? (not (cancellation/cancelled? token)))
                    (checkpoint/begin-snapshot! sid (or (:gateway-turn-id environment) turn-id) generation))
            unregister! (when context (cancellation/on-cancel! token #(runtime/cancel! adapter context true)))]
        (try
          (let [result (if (cancellation/cancelled? token)
                         {:error block-execution/interrupted-error}
                         (runtime/eval-block! adapter environment source (assoc options :runtime/context context)))
                discard? (or (:timeout? result)
                             (false? (:settled result))
                             (and (:error result) (not (:settled result)))
                             (= :vis/interrupted (get-in result [:error :type]))
                             (cancellation/cancelled? token))
                publish-mode (cond discard? false
                                   (:error result) :partial
                                   :else true)
                save (when (and persistent? (not (:source-rejected? result)))
                       (checkpoint/publish! sid turn-id generation owner
                         (partial cancellation/when-live! token) publish-mode
                         #(runtime/probe adapter environment) #(stage! adapter context sid %) (fn [] nil)))]
            (when (and context (or discard?
                                   (cancellation/cancelled? token)
                                   (and (= :failed (:status save))
                                        (not (runtime/probe adapter environment)))))
              (runtime/replace-worker! adapter environment))
            (when (:first-turn? save)
              (checkpoint/prune-turns! sid
                (conj (mapv (comp str :id) (persistance/db-list-session-turns-meta (:db-info environment) sid))
                      (str turn-id))
                8))
            (cond-> result
              (cancellation/cancelled? token)
              (assoc :error block-execution/interrupted-error)
              (and discard? context (not (cancellation/cancelled? token)))
              (update-in [:error :message]
                         #(str % (when (seq %) " ") "Vis discarded the changes of this block and restarted "
                               (:display-name (runtime/descriptor adapter)) "."))
              save (assoc :snapshot save)
              (contains? #{:refused :failed :unavailable :partial} (:status save))
              (update :stdout #(str % (when (seq %) "\n") "Runtime snapshot " (name (:status save))
                                    (when-let [omitted (seq (sort (keys (:omissions save))))]
                                      (str ": missing " (str/join ", " omitted)))
                                    ".\n"))))
          (catch Throwable t
            (when context (runtime/replace-worker! adapter environment))
            (throw t))
          (finally (when unregister! (unregister!))))))))

(defn run-block!
  "Run a block in the pinned runtime through its operation hooks."
  [environment source options]
  (if (runtime/babashka-session? environment)
      (let [env
            (dissoc environment :tool-call/provider)

            result
            (extension/invoke-operation
              :bb
              env
              (fn [{:keys [code]}]
                (let [out (run-runtime-block! environment code options)]
                  (if (:error out)
                    (extension/failure {:result out :error (:error out)})
                    (extension/success {:result out}))))
              [{:code source}]
              :run-after?
              #(not (cancellation/cancelled? (:cancel-token environment))))]

        (or (:result result) {:error (:error result) :duration-ms 0}))
      (run-runtime-block! environment source options)))
