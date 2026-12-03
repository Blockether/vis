(ns com.blockether.vis.internal.runtime.guest-pages
  "Keep page requests on the gateway, separate from the data the guest reads."
  (:import (java.math BigInteger)
           (java.util UUID)))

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
                           "next" (when next {"door" "page_next" "token" token})
                           "all" {"door" "page_all" "token" token})))
      reply)
    reply))

(defn- admit!
  [store owner {:strs [token] :as request}]
  (let [{held :owner :as page}
        (when (and store (string? token)) (get-in @store [:requests token]))]
    (when-not (and page (= held owner) (not (contains? request "replay")))
      (throw (ex-info "The page is not available in this session. Start the tool again."
                      {:file/error-type "ValueError"})))
    page))

(defn replay!
  "Return the saved request for the admitted owner and direction."
  [store owner {:strs [door] :as request}]
  (let [page (admit! store owner request)
        replay
        (case door
          "page_next"
          (:next page)

          "page_all"
          (:all page)

          nil)]

    (when-not replay
      (throw (ex-info "The page is not available in this session. Start the tool again."
                      {:file/error-type "ValueError"})))
    replay))

(defn walk!
  "Return the pages after a page the guest already has. Resolve each replay on the host."
  [store owner {:strs [max_pages] :as request} render-next]
  (let [page (admit! store owner request)
        ^BigInteger n (cond (nil? max_pages) BigInteger/TEN
                            (integer? max_pages) (biginteger max_pages))]
    (when-not (and n (not (neg? (.signum n))))
      (throw (ex-info "The page count must be a non-negative integer." {:file/error-type "ValueError"})))
    (loop [results []
           pending (:next page)
           remaining (.subtract n BigInteger/ONE)]
      (if (and pending (pos? (.signum remaining)))
        (let [reply (render-next pending)]
          (recur (conj results (seal store owner reply))
                 (get-in reply ["__vis_page__" "next" "replay"])
                 (.subtract remaining BigInteger/ONE)))
        results))))
