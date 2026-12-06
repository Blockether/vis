(ns com.blockether.vis.internal.gateway.replay-helpers
  (:require [com.blockether.vis.internal.gateway.event-store :as store]
            [com.blockether.vis.internal.gateway.state :as state]))

(defn events-since [sid cursor]
  (let [lock (store/lock-for sid)]
    (locking lock (#'state/read-replay! sid cursor))))

(defn attachment-snapshot [sid sub-id]
  (let [capture (volatile! nil)]
    (with-redefs [state/session-exists? (constantly true)]
      (state/subscribe-attach! sid sub-id (fn [_]) (constantly true)
                               (fn [item] (vreset! capture item) true)
                               "epoch" {"session_id" (str sid) "attach_id" 1}))
    (state/attach-frame @capture identity)))

(defn replay-floor [sid]
  (:evicted-through (#'state/session-entry sid) 0))
