(ns com.blockether.vis.internal.runtime.guest-pages
  "Keep page requests on the gateway, separate from the data the guest reads."
  (:import (java.util UUID)))

(defn new-store
  "Start an empty store for one guest context."
  []
  (atom {:order clojure.lang.PersistentQueue/EMPTY :requests {}}))

(def ^:private ^:const max-pages 256)

(defn seal
  "Replace each replay request in a page with one token for its owner.
   Store both directions as one entry so they expire together."
  [store owner reply]
  (if-let [{:strs [next all] :as page} (get reply "__vis_page__")]
    (if (contains? all "replay")
      (let [token (str (UUID/randomUUID))]
        (swap! store (fn [{:keys [order requests]}]
                       (let [full? (>= (count order) (long max-pages))]
                         {:order (conj (if full? (pop order) order) token)
                          :requests (assoc (if full? (dissoc requests (peek order)) requests)
                                      token {:owner owner
                                             :next (get next "replay")
                                             :all (get all "replay")})})))
        (assoc reply
          "__vis_page__" (assoc page
                           "next" (when next {"door" "page.next" "token" token})
                           "all" {"door" "page.all" "token" token})))
      reply)
    reply))

(defn replay!
  "Return the saved request for the admitted owner and direction."
  [store owner {:strs [door token] :as request}]
  (let [{held :owner :as page}
        (when (string? token) (get-in @store [:requests token]))

        replay
        (case door
          "page.next"
          (:next page)

          "page.all"
          (:all page)

          nil)]

    (when-not (and replay (= held owner) (not (contains? request "replay")))
      (throw (ex-info "The page is not available in this session. Start the tool again."
                      {:file/error-type "ValueError"})))
    replay))
