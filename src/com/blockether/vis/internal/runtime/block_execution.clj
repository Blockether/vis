(ns com.blockether.vis.internal.runtime.block-execution
  "Host Activity, views, attachments and deadline for one code block."
  (:require [clojure.string :as str]
            [com.blockether.vis.internal.activity.block :as activity]
            [com.blockether.vis.internal.config.runtime-settings :as settings]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.foundation.mpl-capture :as capture]
            [com.blockether.vis.internal.persistance.core :as persistance]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.task :as task]
            [com.blockether.vis.internal.util :as util]
            [com.blockether.vis.internal.view.core :as view]
            [com.blockether.vis.internal.view.materializer :as live]
            [taoensso.telemere :as tel])
  (:import (java.util.concurrent ExecutionException)))

(defonce ^:private history-owner-fn
  ;; Slot: the gateway wiring sets the process stamp that owns durable Activity history.
  (atom (constantly nil)))

(defn set-history-owner-fn!
  "Set the function that returns this process as owner of durable Activity history."
  [f]
  (reset! history-owner-fn f))

(defn- envelope-with-settled-views
  "Add the final pictures and attachments of views that the block left open."
  [envelope swept]
  (if-not swept
    envelope
    (let [document (str/join "\n\n"
                             (mapv (fn [verdict]
                                     (live/->markdown (:view verdict) {:result verdict}))
                                   (:verdicts swept)))]
      (cond-> envelope
        (seq (:attachments swept))
        (update :attachments (fnil into []) (:attachments swept))

        (not (str/blank? document))
        (update :stdout
                (fn [printed]
                  (if (str/blank? (str printed)) document (str printed "\n\n" document))))))))

(defn- envelope-with-human-stops
  "Append one host line to stdout for each live view that a person stopped in this block.
   The stop and its note go to the extension that drove the view, and the block's own
   prints can drop them. This line makes sure that the model reads them."
  [envelope stops]
  (if-not (seq stops)
    envelope
    (let [notice (str/join "\n" (mapv #(str "[Vis] " (view/human-stop-text %)) stops))]
      (update envelope
              :stdout
              (fn [printed]
                (if (str/blank? (str printed)) notice (str printed "\n\n" notice)))))))

(defn- activity-store
  "Durable Activity history for a block that belongs to a saved conversation."
  [env]
  (let [db
        (:db-info env)

        sid
        (:session-id env)]

    (when (and db sid)
      (let [history-id
            (str (random-uuid))

            owner
            (@history-owner-fn)]

        {:history-id history-id
         :apply! #(persistance/db-activity-apply! db sid history-id (assoc % :history-owner owner))
         :settle! #(persistance/db-activity-settle! db history-id %1 %2 %3)
         :page #(persistance/db-activity-page db sid history-id {})}))))

(def interrupted-error {:message "Code execution was interrupted" :type :vis/interrupted})

(defn- sweep-views!
  [owner ending]
  (let [sink (atom [])]
    (try (when-let [verdicts (seq (binding [capture/*attachment-sink* sink]
                                    (view/close-abandoned! owner ending)))]
           {:verdicts (vec verdicts) :attachments (capture/drain sink)})
         (catch Throwable t
           (tel/log! {:level :warn
                      :id ::abandoned-live-sweep-failed
                      :error t
                      :msg "Could not close the live views this block abandoned"})
           nil))))

(defn- settle!
  [block owner timeout-ms envelope]
  (let [result
        (activity/settle! block envelope)

        ending
        (cond (:timeout? envelope) {:reason :timeout
                                    :error (str "the run watching this view was stopped at its "
                                                (/ timeout-ms 1000)
                                                "s wall")}
              (:error envelope) {:reason :failed
                                 :error (or (get-in envelope [:error :message])
                                            "the run that opened this view ended")})]

    (-> result
        (envelope-with-settled-views (when ending (sweep-views! owner ending)))
        (envelope-with-human-stops (view/take-human-stops! owner)))))

(defn run-block!
  "Run `evaluate` on a worker with block bindings. `on-timeout` takes the Future.
   `on-error` takes the Future and the error. Both return result maps.
   `cancel!` and `recover-output` can take the Future. `watch!` can take the
   deadline atom and return a function that stops the monitor. `park-deadline`
   can set a hard deadline that also applies when the eval wall is lifted."
  [environment
   {:keys [timeout-ms worker-name tool-event-fn attachment-reader evaluate on-timeout on-error
           cancel! watch! recover-output park-deadline]}]
  (let [start
        (util/now-ms)

        {:keys [deadline park hold]}
        (settings/parkable-wall start timeout-ms)

        block
        (activity/start! {:store (activity-store environment)
                          :on-snapshot (:activity/on-snapshot environment)
                          :on-late-snapshot (:activity/on-late-snapshot environment)
                          :on-event tool-event-fn})

        owner
        (atom false)

        attachments
        (atom [])

        reinspections
        (atom [])

        token
        (:cancel-token environment)

        expired
        (Object.)

        worker
        (cancellation/worker-future
          worker-name
          (bound-fn []
                    ;; The provider belongs to this call, not to callbacks that keep the environment.
                    (extension/with-context
                      {:env (dissoc environment :tool-call/provider)}
                      (binding [extension/*tool-call-provider*
                                (:tool-call/provider environment)

                                extension/*tool-event-sink*
                                #(activity/record! block task/*task* %)

                                extension/*tool-event-context*
                                (:context block)

                                extension/*activity-history-id*
                                (:history-id block)

                                capture/*attachment-reader*
                                attachment-reader

                                capture/*attachment-sink*
                                attachments

                                capture/*attachment-reinspection-sink*
                                reinspections

                                view/*block-owner*
                                owner

                                view/*task-view-home*
                                (:task-view-home environment)

                                task/*hold-activity*
                                (partial activity/hold! block)

                                settings/*blocking-wall-park*
                                park

                                settings/*blocking-wall-hold*
                                hold]

                        (evaluate)))))

        dispose-cancel!
        (when cancel! (cancellation/on-cancel! token #(cancel! worker)))

        stop-monitor!
        (when watch! (watch! deadline))]

    (try
      (let [result
            (try (settings/await-wall worker deadline expired park-deadline)
                 (catch ExecutionException e (on-error worker (.getCause e)))
                 (catch Throwable e (on-error worker e))
                 (finally (when stop-monitor! (stop-monitor!))
                          (when dispose-cancel! (try (dispose-cancel!) (catch Throwable _ nil)))))

            result
            (if (identical? expired result) (on-timeout worker) result)

            result
            (cond-> result
              (and (cancellation/cancelled? token) (not (:timeout? result)))
              (assoc :error interrupted-error))

            result
            (if (and recover-output
                     (:error result)
                     (not (:timeout? result))
                     (str/blank? (str (:stdout result))))
              (if-let [out (recover-output worker)]
                (assoc result :stdout out)
                result)
              result)

            artifacts
            (capture/take-attachments! attachments)

            shown
            (capture/drain-reinspections reinspections)

            finish
            (util/now-ms)

            result
            (cond-> (assoc result
                      :execution-started-at-ms start
                      :execution-finished-at-ms finish
                      :duration-ms (- finish start)
                      :timeout? (boolean (:timeout? result)))
              artifacts
              (update :attachments (fnil into []) artifacts)

              shown
              (assoc :reinspect-attachments shown))]

        (settle! block owner timeout-ms result))
      (finally (reset! owner true) (view/take-human-stops! owner)))))
