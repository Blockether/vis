(ns com.blockether.vis.internal.runtime.execution
  "Host execution and checkpoint gates for session runtimes."
  (:require [clojure.string :as str]
            [com.blockether.vis.internal.context.loop :as ctx-loop]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.persistance.core :as persistance]
            [com.blockether.vis.internal.runtime.block-execution :as block-execution]
            [com.blockether.vis.internal.runtime.worker-lifecycle :as lifecycle]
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

(defn- admit-guest-block!
  [adapter environment]
  (lifecycle/admit-block! environment :vis/runtime-retired
    (fn []
      (runtime/roll-worker! adapter environment (runtime/context-if-built environment))
      (runtime/context environment))
    (fn []
      (when-not (runtime/enterable? environment)
        (throw (ex-info "Session runtime is not enterable" {:runtime-id (:runtime-id environment)})))
      (runtime/context environment))))

(defn- run-runtime-block!
  [environment source options]
  (let [adapter (runtime/adapter environment)
        token (:cancel-token environment)
        context (when-not (cancellation/cancelled? token) (admit-guest-block! adapter environment))
        sid (:session-id environment)
        generation (:environment-id environment)
        turn-id (:session-turn-id (ctx-loop/read-turn-state environment))
        breached? (atom false)
        persistent? (contains? (runtime/snapshot adapter) "format_id")
        owner (when (and persistent? (not (cancellation/cancelled? token)))
                (checkpoint/begin-snapshot! sid (or (:gateway-turn-id environment) turn-id) generation))
        unregister! (when context (cancellation/on-cancel! token #(runtime/cancel! adapter context true)))]
    (try
      (let [ctx (:ctx-atom environment)
            folds-before (long (get (some-> ctx deref) "engine_fold_count" 0))
            result (if (cancellation/cancelled? token)
                     {:error block-execution/interrupted-error}
                     (runtime/eval-block! adapter environment source
                                          (assoc options :runtime/context context :runtime/rss-breached? breached?)))
            folds (- (long (get (some-> ctx deref) "engine_fold_count" 0)) folds-before)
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
        (when context
          (if (or discard? (cancellation/cancelled? token)
                  (and (= :failed (:status save)) (not (runtime/probe adapter environment))))
            (runtime/replace-worker! adapter environment context)
            (lifecycle/rollover! (:worker-pid context) breached? save
              #(runtime/roll-worker! adapter environment context))))
        (when (:first-turn? save)
          (checkpoint/prune-turns! sid
            (conj (mapv (comp str :id) (persistance/db-list-session-turns-meta (:db-info environment) sid))
                  (str turn-id))
            8))
        (cond-> result
          (pos? folds) (assoc :vis/fold-count folds)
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
        (when context (runtime/replace-worker! adapter environment context))
        (throw t))
      (finally (when unregister! (unregister!))))))

(defn run-block!
  "Run a block in the pinned runtime through its operation hooks."
  [environment source options]
  (let [adapter (runtime/adapter environment)
        op (some-> adapter runtime/provider-tool :name keyword)]
    (cond
      (runtime/direct-block? environment)
      (runtime/run-direct-block! adapter environment source options)

      (contains? extension/host-operations op)
      (let [result (extension/invoke-operation
                     op
                     (dissoc environment :tool-call/provider)
                     (fn [{:keys [code]}]
                       (let [out (run-runtime-block! environment code options)]
                         (if (:error out)
                           (extension/failure {:result out :error (:error out)})
                           (extension/success {:result out}))))
                     [{:code source}]
                     :run-after? #(not (cancellation/cancelled? (:cancel-token environment))))]
        (or (:result result) {:error (:error result) :duration-ms 0}))

      :else
      (run-runtime-block! environment source options))))
