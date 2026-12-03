;; The engine writes the Bash Activity rows of the shared fixture, so each client shows real rows.
(ns com.blockether.vis.internal.activity.shell-gallery-test
  "Bash Activity rows that the engine makes from real command results.

   Each entry of the fixture holds a `run()` result that a real command gave, or
   only a command that is still in progress. The engine presenter makes the
   `projection` of each entry. Companion stories and TUI captures show these
   projections, so a picture of a Bash row is always the row that the engine sends.

   Add an entry with a real result, or change the presenter, then write the
   projections again:

     (require (quote com.blockether.vis.internal.activity.shell-gallery-test) :reload)
     (com.blockether.vis.internal.activity.shell-gallery-test/regenerate!)"
  (:require [charred.api :as json]
            [clojure.string :as str]
            [com.blockether.vis.contract.activity :as contract]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.activity.core :as activity]
            [com.blockether.vis.internal.activity.event :as event]
            [com.blockether.vis.internal.activity.presenter :as presenter]
            [lazytest.core :refer [defdescribe expect it]]))

(def ^:private fixture-path
  "packages/vis-contract/resources/vis-contract/fixtures/activity-shell.json")

(def ^:private home
  "The home directory of the fixture results. The presenter writes it as `~`."
  "/home/dev")

(defn- row-id [name] (str "shell-" (str/replace (str/lower-case name) #"[^a-z0-9]+" "-")))

(defn- fixed-key
  "A SHA-256 hex key of NAME, in the shape of an argument key."
  [^String name]
  (format "%064x"
          (BigInteger. 1
                       (.digest (java.security.MessageDigest/getInstance "SHA-256")
                                (.getBytes name "UTF-8")))))

(defn- projection
  "The wire projection that the engine makes for the call of ENTRY: a `bash` call, or the
   call on a bash handle that `operation` names."
  [{:strs [name command result operation]}]
  (let [ctx
        (event/context)

        invocation
        (event/invocation ctx nil)

        operation
        (keyword (or operation "bash"))

        common
        {:operation operation
         :presenter :bash
         :activity (presenter/for-tool operation)
         :args [(if (= :bash operation) command {"id" (get result "id")})]
         :workspace-root (str home "/vis")}

        events
        (cond-> [(event/start-event ctx invocation common)]
          result
          (conj (event/terminal-event ctx
                                      invocation
                                      (assoc common
                                        :started-at-ms (System/currentTimeMillis)
                                        :outcome :succeeded
                                        :result result))))]

    (-> (activity/presentation (activity/replay events))
        wire/->wire
        json/write-json-str
        json/read-json
        ;; Identity, the per-process argument key and timing change on each run; the fixture
        ;; keeps fixed values.
        (update "rows"
                (partial mapv
                         #(cond-> (assoc %
                                    "id" (row-id name)
                                    "argument_key" (fixed-key name)) (contains? % "duration_ms")
                            (assoc "duration_ms" 1200)))))))

(defn- gallery
  "The stored entries, each with the projection that the presenter makes now."
  [entries]
  (let [user-home (System/getProperty "user.home")]
    (try (System/setProperty "user.home" home)
         (mapv #(assoc % "projection" (projection %)) entries)
         (finally (System/setProperty "user.home" user-home)))))

(defn- stored [] (json/read-json (slurp fixture-path)))

(defn regenerate!
  "Write the projection of each fixture entry again. Returns the entry names."
  []
  (let [entries (gallery (mapv #(dissoc % "projection") (stored)))]
    (spit fixture-path
          (str (json/write-json-str entries :indent-str "  " :escape-slash false) "\n"))
    (mapv #(get % "name") entries)))

(defdescribe shell-gallery-test
             (it "stores the projections that the presenter makes now"
                 (let [entries (stored)]
                   (expect (= (gallery (mapv #(dissoc % "projection") entries)) entries)
                           (str fixture-path " is stale; run shell-gallery-test/regenerate!"))
                   (doseq [{:strs [name projection]} entries]
                     (expect (contract/valid-projection? projection) name)
                     (expect (some? (contract/from-wire projection)) name)))))
