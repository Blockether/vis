(ns com.blockether.vis.internal.runtime.guest-wait
  "Batch observations of tasks owned by the active session."
  (:require [com.blockether.vis.internal.config.runtime-settings :as settings]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.task :as task]))

(defn- fail!
  ([text] (fail! "ValueError" text))
  ([kind text] (throw (ex-info text {:file/error-type kind}))))

(defn- task-entry!
  [session handle]
  (let [bash
        (get handle "__vis_shell_task__")

        ref
        (get handle "__vis_handle__")

        id
        (if ref (when (= "task" (get ref "kind")) (get ref "id")) (get (or bash handle) "id"))

        entry
        (when (string? id) (task/guest-task session id))

        cap
        (when (= :bash (:kind entry)) (task/shell-capability session id "tool"))]

    (when-not (and entry
                   (if (= :bash (:kind entry))
                     (and cap (or ref (and bash (= (get bash "token") (:token cap)))))
                     (not bash)))
      (fail! "The Task does not belong to this session."))
    (assoc entry :capability cap)))

(defn- observe-first
  [{:keys [session cancel-token closed?]} entries millis]
  (let [ids
        (mapv :id entries)

        started
        (System/nanoTime)]

    (loop []

      (when (or (cancellation/cancelled? cancel-token)
                (some-> closed?
                        deref))
        (fail! "RuntimeError" "The block was cancelled."))
      (let [left
            (if (some? millis) (max 0 (- millis (quot (- (System/nanoTime) started) 1000000))) 250)

            result
            (task/await-first! session ids (min 250 left) settings/*blocking-wall-park*)]

        (if (and (empty? (:done result)) (seq (:pending result)) (pos? left)) (recur) result)))))

(defn- entries!
  [{:keys [session]} handles]
  (when-not (and (vector? handles) (seq handles))
    (fail! "TypeError" "wait takes a host handle or a nonempty list of host handles"))
  (mapv #(task-entry! session %) handles))

(defn- require-bash-timeout!
  [entries timeout]
  (when (and (nil? timeout) (some #(= :bash (:kind %)) entries))
    (fail! "TypeError" "wait needs a timeout for a bash handle: wait(sh, timeout=seconds)")))

(defn wait-first
  "Return the original handles, partitioned by readiness, without reading results."
  [ctx handles & [millis]]
  (when-not (or (nil? millis) (and (integer? millis) (<= 0 millis Long/MAX_VALUE)))
    (fail! "Give a time limit in milliseconds or nil."))
  (let [entries (if (= [] handles) [] (entries! ctx handles))]
    (require-bash-timeout! entries millis)
    (update-vals (observe-first ctx entries millis) #(mapv handles %))))

(defn- timeout-ms
  [seconds]
  (when (some? seconds)
    (let [n (if (number? seconds) (double seconds) Double/NaN)]
      (when-not (and (Double/isFinite n) (not (neg? n)))
        (fail! "timeout must be a finite, nonnegative number of seconds"))
      (long (Math/ceil (* n 1000.0))))))

(defn- finished-info
  [session {:keys [id readiness capability]}]
  (task/observed! session id)
  (cond capability (let [{shell-id :id token :token origin :origin} capability]
                     {"snapshot" (task/shell-snapshot session id token origin shell-id)})
        (= readiness :view) {"view" (:value (task/await! session id {:timeout-ms 0}))}))

(defn wait-seconds
  "Return original indices and any settled shell snapshot or view readiness."
  [{:keys [session] :as ctx} handles seconds]
  (let [millis
        (timeout-ms seconds)

        entries
        (entries! ctx handles)]

    (require-bash-timeout! entries millis)
    (let [{:keys [done pending]} (observe-first ctx entries millis)]
      {"done" done "pending" pending "finished" (mapv #(finished-info session (entries %)) done)})))
