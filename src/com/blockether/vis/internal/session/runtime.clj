(ns com.blockether.vis.internal.session.runtime
  "The session runtime catalog. The gateway offers only the bundled Python runtime."
  (:require [com.blockether.vis-python-runtime :as python]))

(def python-id "python")

(defn descriptors
  "Public descriptors for the runtimes this gateway knows about."
  []
  [{:id python-id
    :display-name "Python"
    :language "python"
    :version python/version
    :guest-protocol 1
    :tool-name "py3"
    :persistence "persistent"
    :available true}])

(defn require-available!
  "Refuse a runtime ID that cannot start a session."
  [id]
  (let [runtime (some #(when (= id (:id %)) %) (descriptors))]
    (cond (nil? runtime)
          (throw (ex-info (str "Unknown session runtime: " (pr-str id))
                          {:status 400 :type :unknown-runtime :runtime-id id}))
          (not (:available runtime))
          (throw (ex-info (str "Session runtime is not available: " (pr-str id))
                          {:status 400 :type :runtime-unavailable :runtime-id id})))))
