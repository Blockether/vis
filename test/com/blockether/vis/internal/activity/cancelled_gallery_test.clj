;; The engine writes the cancelled Activity rows of the shared fixture, so each client shows real rows.
(ns com.blockether.vis.internal.activity.cancelled-gallery-test
  "Cancelled Activity rows that the engine makes.

   Each entry names one tool call and how it stopped: `task` when its Task was
   cancelled (the block settles the running row), `call` when the call itself
   threw an interrupt. The engine makes the `projection` of each entry. Companion
   stories and TUI captures show these projections.

     (require (quote com.blockether.vis.internal.activity.cancelled-gallery-test) :reload)
     (com.blockether.vis.internal.activity.cancelled-gallery-test/regenerate!)"
  (:require [charred.api :as json]
            [clojure.string :as str]
            [com.blockether.vis.contract.activity :as contract]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.activity.core :as activity]
            [com.blockether.vis.internal.activity.event :as event]
            [lazytest.core :refer [defdescribe expect it]]))

(def ^:private fixture-path
  "packages/vis-contract/resources/vis-contract/fixtures/activity-cancelled.json")

(defn- row-id [name] (str "cancelled-" (str/replace (str/lower-case name) #"[^a-z0-9]+" "-")))

(defn- projection
  "The wire projection that the engine makes for ENTRY."
  [{:strs [name operation extension headline classification args task cancel]}]
  (let [ctx (event/context)
        invocation (event/invocation ctx nil)
        details {:operation (keyword operation)
                 :presenter :generic
                 :classification classification
                 :extension extension
                 :activity {:headline headline}
                 :args args
                 :workspace-root "/home/dev/vis"}
        start (cond-> (event/start-event ctx invocation details)
                task (update :resources #(vec (cons {:type :task :id task} %))))
        state (activity/replay
                (cond-> [start]
                  (= "call" cancel)
                  (conj (event/terminal-event ctx invocation
                                              (assoc details
                                                :started-at-ms (System/currentTimeMillis)
                                                :outcome :cancelled
                                                :error (InterruptedException. "interrupted"))))))
        state (if (= "task" cancel) (activity/settle-running state :cancelled "Task cancelled") state)]
    (-> (activity/presentation state)
        wire/->wire
        json/write-json-str
        json/read-json
        (update "rows"
                (partial mapv
                         #(cond-> (assoc % "id" (row-id name))
                            (contains? % "argument_key") (assoc "argument_key" (format "%064x" (hash name)))
                            (contains? % "duration_ms") (assoc "duration_ms" 4200)))))))

(defn- stored [] (json/read-json (slurp fixture-path)))

(defn- gallery [entries] (mapv #(assoc % "projection" (projection %)) entries))

(defn regenerate!
  "Write the projection of each fixture entry again. Returns the entry names."
  []
  (let [entries (gallery (mapv #(dissoc % "projection") (stored)))]
    (spit fixture-path (str (json/write-json-str entries :indent-str "  " :escape-slash false) "\n"))
    (mapv #(get % "name") entries)))

(defdescribe cancelled-gallery-test
             (it "stores the projections that the engine makes now"
                 (let [entries (stored)]
                   (expect (= (gallery (mapv #(dissoc % "projection") entries)) entries)
                           (str fixture-path " is stale; run cancelled-gallery-test/regenerate!"))
                   (doseq [{:strs [name projection]} entries]
                     (expect (contract/valid-projection? projection) name)
                     (expect (= "cancelled" (get-in projection ["rows" 0 "state"])) name)))))
