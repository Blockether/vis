(ns com.blockether.vis.internal.view.materializer-test
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.view.materializer :as live]
            [com.blockether.vis.contract.view :as hs]
            [com.blockether.vis.internal.util :as util]
            [lazytest.core :refer [defdescribe expect it]]))

(defdescribe
  tagged-json-test
  (it "keeps the previous JSON order without converting values twice"
      (let [value {:image {:media-type "image/png" :size-bytes 24}
                   :items [{:visible? true :kind :ui/image} #{:a :b :c} "<!-- vis:code 2 -->"]
                   :wide (into {} (map #(vector (str "key-" %) %) (range 20)))}
            canonical (wire/->wire value)
            expected (str "image " (wire/json-str
                                     (walk/postwalk #(if (map? %) (into (sorted-map) %) %) canonical)))
            normalize wire/->wire
            visits (atom 0)]

        (with-redefs [wire/->wire (fn [x] (swap! visits inc) (normalize x))]
          (normalize value)
          (let [once (inc @visits)]
            (reset! visits 0)
            (expect (= expected (#'live/tagged-json "image" value)))
            (expect (= once @visits)))))))

(defdescribe
  presentation-redaction-test
  (it
    "redacts all human text while keeping keys, IDs, enums and ordering stable"
    (let [id
          "password=stable-identity"

          raw
          {:id id
           :session-id id
           :seq 7
           :nodes [{:id id
                    :type :table
                    :selected-ids [id]
                    :order :keyed
                    :columns [{:id id :label "password=fixture-column"}]
                    :groups [{:id id :label "token=fixture-group"}]
                    :rows [{:id id
                            :parent "token=fixture-parent"
                            :cells ["private_key=fixture-cell" "unchanged"]}]}
                   {:id "stats"
                    :type :stat
                    :stats [{:id id :label "Result" :value-text "secret=fixture-stat"}]}]}

          public
          (live/redact-presentation raw)]

      (expect (= id (:id public)))
      (expect (= id (:session-id public)))
      (expect (= 7 (:seq public)))
      (expect (= id (get-in public [:nodes 0 :id])))
      (expect (= id (get-in public [:nodes 0 :columns 0 :id])))
      (expect (= [id] (get-in public [:nodes 0 :selected-ids])))
      (expect (= :keyed (get-in public [:nodes 0 :order])))
      (expect (= "unchanged" (get-in public [:nodes 0 :rows 0 :cells 1])))
      (doseq [secret ["fixture-column" "fixture-group" "fixture-parent" "fixture-cell"
                      "fixture-stat"]]
        (expect (not (str/includes? (pr-str public) secret))))
      (expect (= "secret=fixture-stat" (get-in raw [:nodes 1 :stats 0 :value-text])))
      (expect (= public (live/redact-presentation public))))))

(defn- view
  "A materialized view carrying `nodes`; everything else is what the engine
   stamps on one."
  [& nodes]
  (live/materialize {:id "v"
                     :title "Watching a CI run"
                     :session-id "s"
                     :channel-ids [:tui]
                     :nodes (vec nodes)
                     :timeout-ms 0
                     :seq 0
                     :created-at 1}))

(defn- patched
  "`v` after one patch carrying `ops`. Every patch advances `:seq`, exactly as
   the engine stamps it."
  [v & ops]
  (live/apply-patch v {:view-id "v" :seq (inc (long (:seq v))) :ops (vec ops)}))

(defn- node "The node `id` addresses." [v id] (first (filter #(= id (:id %)) (:nodes v))))

(defn- refusal
  "The one line the engine refused with, or nil when it accepted."
  [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))

(defn- table-node
  [order]
  {:id "t"
   :type :table
   :columns [{:id "name" :label "Name"} {:id "n" :label "N" :align :right}]
   :rows []
   :max-rows 8
   :order order})

(defn- row [id name n] {:id id :cells [name n]})

(defn- row-ids
  "The row ids of table `t` in the order the table DECLARED — what every
   surface paints."
  [v]
  (mapv :id (live/ordered-rows (node v "t"))))

(defn- log-node
  ([] (log-node 4))
  ([window] {:id "log" :type :log :label "Output" :lines [] :window-lines window}))

(defdescribe
  retained-structure-test
  (it "retains only the visible log window and its corresponding tones"
      (let [v
            (reduce (fn [v chunk]
                      (patched v {:op :append :node-id "log" :lines (mapv str chunk) :tone :warn}))
                    (view (log-node 50))
                    (partition-all 100 (range 20000)))

            log
            (node v "log")]

        (expect (= (mapv str (range 19950 20000)) (:lines log)))
        (expect (= (vec (repeat 50 :warn)) (:line-tones log)))
        (expect (= 20000 (:total-lines log)))
        ;; SubVector equality hides its retained prefix; require independent storage.
        (expect (instance? clojure.lang.PersistentVector (:lines log)))
        (expect (instance? clojure.lang.PersistentVector (:line-tones log)))))
  (it "bounds an added log before another patch arrives"
      (let [v (patched (view)
                       {:op :add-node
                        :node-spec (assoc (log-node 2) :lines (mapv str (range 40)))})]
        (expect (= ["38" "39"] (:lines (node v "log"))))
        (expect (= 40 (:total-lines (node v "log"))))))
  (it "releases removed nodes, including the last sibling"
      (let [v
            (view (log-node)
                  (assoc (log-node)
                    :id "removed"
                    :lines ["old payload"]))

            remaining
            (patched v {:op :remove-node :node-id "removed"})]

        (expect (= ["log"] (mapv :id (:nodes remaining))))
        (expect (instance? clojure.lang.PersistentVector (:nodes remaining)))))
  (it "copies budgeted picture collections instead of retaining the omitted items"
      (let [v
            (view (assoc (log-node 50) :lines (mapv str (range 50)))
                  (assoc (table-node :insertion) :rows (mapv #(row (str %) "row" "1") (range 8))))

            picture
            (:view (live/picture v {:log-tail-lines 2 :table-rows 2}))]

        (expect (= ["48" "49"] (:lines (node picture "log"))))
        (expect (= 2 (count (:rows (node picture "t")))))
        (expect (instance? clojure.lang.PersistentVector (:lines (node picture "log"))))
        (expect (instance? clojure.lang.PersistentVector (:rows (node picture "t")))))))

(defdescribe
  materializer-test
  (it "refuses an op that names a node the view has not got, listing the ones it has"
      (let [v
            (view (log-node) {:id "run" :type :status :text "queued" :tone :idle})

            why
            (refusal #(patched v {:op :append :node-id "nope" :lines ["x"]}))]

        (expect (str/includes? why "log"))
        (expect (str/includes? why "run"))))
  (it "refuses a patch that does not advance the view's seq, so a replay cannot land twice"
      (let [v
            (patched (view (log-node)) {:op :append :node-id "log" :lines ["one"]})

            why
            (refusal #(live/apply-patch
                        v
                        {:view-id "v" :seq 1 :ops [{:op :append :node-id "log" :lines ["one"]}]}))]

        (expect (str/includes? why "must be greater than the view seq"))
        (expect (= ["one"] (:lines (node v "log"))))))
  (it "refuses a patch addressed to another view"
      (expect (str/includes? (refusal #(live/apply-patch (view (log-node))
                                                         {:view-id "other"
                                                          :seq 1
                                                          :ops [{:op :clear :node-id "log"}]}))
                             "names view other")))
  (it "is all or nothing: a patch whose second op refuses leaves the view it was handed"
      (let [v
            (view (log-node))

            before
            (patched v {:op :append :node-id "log" :lines ["kept"]})]

        (expect (refusal #(patched before
                                   {:op :append :node-id "log" :lines ["lost"]}
                                   {:op :append :node-id "gone" :lines ["lost"]})))
        (expect (= ["kept"] (:lines (node before "log"))))))
  (it "refuses a set carrying a key the node type has not got"
      (let [why (refusal #(patched (view {:id "run" :type :status :text "queued" :tone :idle})
                                   {:op :set :node-id "run" :value 0.5}))]
        (expect (= (str "node run /value - the set op on a node of type status does not take"
                        " this property (op_key)")
                   why))))
  (it "refuses appending rows to a log and lines to a table, naming both"
      (let [v (view (log-node) (table-node :insertion))]
        (expect
          (str/includes?
            (refusal #(patched v {:op :append :node-id "log" :rows [(row "a" "A" "1")]}))
            "node log /rows - the append op on a node of type log does not take this property"))
        (expect (str/includes?
                  (refusal #(patched v {:op :append :node-id "t" :lines ["x"]}))
                  "node t /lines - the append op on a node of type table does not take"))))
  (it "treats removing an absent row and clearing an empty table as no-ops that still advance seq"
      (let [v (-> (view (table-node :insertion))
                  (patched {:op :remove :node-id "t" :item-ids ["never-there"]})
                  (patched {:op :clear :node-id "t"}))]
        (expect (= [] (row-ids v)))
        (expect (= 2 (:seq v)))))
  (it "adds a node mid-run after the one it names, and refuses a second node with the same id"
      (let [v (-> (view (log-node) (table-node :insertion))
                  (patched {:op :add-node
                            :after "log"
                            :node-spec
                            {:id "extra" :type :status :text "scanning" :tone :running}}))]
        (expect (= ["log" "extra" "t"] (mapv :id (:nodes v))))
        (expect (nil? (hs/live-view-error v)))
        (expect (str/includes? (refusal #(patched
                                           v
                                           {:op :add-node
                                            :node-spec
                                            {:id "extra" :type :status :text "again" :tone :idle}}))
                               "view /nodes - two nodes have the id \"extra\" (unique)"))))
  (it "drops a node idempotently but refuses a WRITE to one that is gone"
      (let [v (-> (view (log-node) (table-node :insertion))
                  (patched {:op :remove-node :node-id "t"})
                  (patched {:op :remove-node :node-id "t"}))]
        (expect (= ["log"] (mapv :id (:nodes v))))
        (expect (str/includes? (refusal
                                 #(patched v {:op :append :node-id "t" :rows [(row "a" "A" "1")]}))
                               "no such node"))))
  (it "keeps the reason of a missing node refusal when Vis hides secret text"
      ;; #453: `for node token: <reason>` read as a secret, so Vis hid the reason.
      (let [why (refusal #(patched (view (log-node)) {:op :append :node-id "token" :lines ["x"]}))]
        (expect (str/includes? (util/redact-secret-text why) "the view has no such node"))))
  (it "clears a status' detail with a blank one, the way a declaration leaves it out"
      ;; Issue #255: a `set` carrying detail "" refused the whole patch, so a
      ;; poller with nothing to add this round could not take the line away.
      (let [v
            (view {:id "state" :type :status :text "queued" :tone :idle :detail "attempt 1"})

            cleared
            (patched v {:op :set :node-id "state" :text "polling" :detail ""})]

        (expect (= "attempt 1" (:detail (node v "state"))))
        (expect (nil? (:detail (node cleared "state"))))
        (expect (= "polling" (:text (node cleared "state"))))
        (expect (nil? (hs/live-view-error cleared)))))
  (it
    "grows and drops a node inside a ROW, because a group is layout — not another address space"
    (let [v
          (view {:id "state" :type :status :text "queued" :tone :idle}
                {:id "reading"
                 :type :flex
                 :direction :row
                 :children [(log-node) (table-node :insertion)]})

          beside
          (fn [w]
            (mapv :id (:children (second (:nodes w)))))

          grown
          (patched v
                   {:op :add-node
                    :after "log"
                    :node-spec {:id "extra" :type :status :text "scanning" :tone :running}})

          written
          (patched grown {:op :append :node-id "t" :rows [(row "a" "A" "1")]})

          cut
          (patched v {:op :remove-node :node-id "reading"})]

      (expect (= ["log" "extra" "t"] (beside grown))
              "`after` names a SIBLING, so the node lands in that sibling's own row")
      (expect (nil? (hs/live-view-error grown)))
      (expect (= ["a"] (mapv :id (:rows (last (:children (second (:nodes written)))))))
              "and a patch reaches a nested node by its id alone")
      (expect (= ["state"] (mapv :id (:nodes cut)))
              "dropping a row takes the nodes it was holding with it")
      (expect (str/includes? (refusal
                               #(patched cut {:op :append :node-id "t" :rows [(row "b" "B" "2")]}))
                             "no such node"))))
  (it "refuses a table past its bound with the bound and the node named — and trims nothing"
      (let [v
            (patched (view (table-node :insertion))
                     {:op :append
                      :node-id "t"
                      :rows (mapv #(row (str %) (str "row " %) (str %)) (range 8))})

            why
            (refusal #(patched v {:op :append :node-id "t" :rows [(row "9" "one too many" "9")]}))]

        (expect (= "node t /rows - the table has 9 rows, its max_rows is 8 (max_rows)" why))
        (expect (= 8 (count (:rows (node v "t")))))))
  (it "refuses a patch over the contract line limit"
      (let [why (refusal #(patched (view (log-node 100000))
                                   {:op :append
                                    :node-id "log"
                                    :lines (mapv str
                                                 (range (inc (long (:max-patch-lines
                                                                     hs/log-defaults)))))}))]
        (expect (str/includes? why "maxItems"))
        (expect (str/includes? why "500"))))
  ;; Regression, session a64d44c2-8228-455f-926e-b3381f19a93b: a cleared log kept counting the
  ;; lines it had dropped, so a surface offered to load earlier lines the RECORD no longer
  ;; serves — `live-sink/log-range` starts its own count again at every `clear`.
  (it "keeps a log's WINDOW while counting the record, and clearing starts that count again"
      (let [v (-> (view (log-node 4))
                  (patched {:op :append :node-id "log" :lines ["1" "2" "3"]})
                  (patched {:op :append :node-id "log" :lines ["4" "5" "6"]}))]
        (expect (= ["3" "4" "5" "6"] (:lines (node v "log"))))
        (expect (= 6 (:total-lines (node v "log"))))
        (let [cleared (patched v {:op :clear :node-id "log"})
              rewritten (patched cleared {:op :append :node-id "log" :lines ["a" "b"]})]

          (expect (= [] (:lines (node cleared "log"))))
          (expect (= 0 (:total-lines (node cleared "log"))))
          (expect (= ["a" "b"] (:lines (node rewritten "log"))))
          (expect (= 2 (:total-lines (node rewritten "log")))))))
  (it "keeps the materialized view legal after every patch"
      (let [v (-> (view (log-node)
                        (table-node :insertion)
                        {:id "p" :type :progress :label "Jobs"}
                        {:id "s" :type :stat :label "Score" :stats []}
                        {:id "k" :type :steps :label "Steps" :steps []}
                        {:id "l" :type :link :label "Links" :links []})
                  (patched
                    {:op :set :node-id "p" :value 0.5 :done 9 :total 18}
                    {:op :append
                     :node-id "s"
                     :stats [{:id "ok" :label "passed" :value-text "9" :tone :ok}]}
                    {:op :append :node-id "k" :steps [{:id "one" :label "Set up job" :tone :ok}]}
                    {:op :append
                     :node-id "l"
                     :links [{:id "run"
                              :label "Run"
                              :target-kind :url
                              :target "https://example.com/run"}]}))]
        (expect (nil? (hs/live-view-error v))))))

;; Regression, session a64d44c2-8228-455f-926e-b3381f19a93b: CI job rows painted
;; selection as inert text, so choosing a job could not change the steps or log below it.
(defdescribe
  selected-table-test
  (it
    "accepts selected rows only on a selectable table, and keeps selection inside the rows that remain"
    (let [selectable
          (assoc (table-node :insertion)
            :rows [(row "a" "A" "1") (row "b" "B" "2")]
            :is-selectable true
            :selected-ids ["a"])

          selected
          (patched (view selectable) {:op :set :node-id "t" :selected-ids ["a" "b"]})

          removed
          (patched selected {:op :remove :node-id "t" :item-ids ["a"]})

          cleared
          (patched removed {:op :clear :node-id "t"})]

      (expect (nil? (hs/live-node-error selectable)))
      (expect (some? (hs/live-node-error (assoc (table-node :insertion) :selected-ids []))))
      (expect (some? (hs/live-node-error (assoc (table-node :insertion) :is-focusable true))))
      (expect (some? (hs/live-node-error (assoc (table-node :insertion) :focused-ids []))))
      (expect (= ["a" "b"] (:selected-ids (node selected "t"))))
      (expect (= ["b"] (:selected-ids (node removed "t"))))
      (expect (= [] (:selected-ids (node cleared "t"))))
      (expect (str/includes?
                (refusal #(patched (view selectable)
                                   {:op :set :node-id "t" :selected-ids ["missing"]}))
                "node t /selected_ids - a selected id names no row of the table (selection)"))
      (expect
        (str/includes?
          (refusal #(patched (view (assoc (table-node :insertion) :rows [(row "a" "A" "1")]))
                             {:op :set :node-id "t" :selected-ids ["a"]}))
          "node t /selected_ids - only a selectable table, card, canvas or board takes this property (selection)")))))

;; Regression, issue #428: a table refreshed with clear and upsert lost the person's
;; selection, because clear prunes it before the new rows arrive.
(defdescribe
  replace-table-test
  (it "makes the given rows the whole table and keeps selection only for rows that remain"
      (let [selected
            (view (assoc (table-node :insertion)
                    :rows [(row "a" "A" "1") (row "b" "B" "2")]
                    :is-selectable true
                    :selected-ids ["a" "b"]))

            replaced
            (patched selected
                     {:op :replace :node-id "t" :rows [(row "c" "C" "3") (row "b" "B*" "2")]})

            emptied
            (patched replaced {:op :replace :node-id "t" :rows []})]

        (expect (= ["c" "b"] (row-ids replaced)))
        (expect (= ["B*" "2"] (:cells (second (:rows (node replaced "t"))))))
        (expect (= ["b"] (:selected-ids (node replaced "t"))))
        (expect (= [] (row-ids emptied)))
        (expect (= [] (:selected-ids (node emptied "t"))))))
  (it "refuses a node that is not a table and a row set over the table's bound"
      (expect (str/includes? (refusal #(patched (view (log-node))
                                                {:op :replace :node-id "log" :rows []}))
                             "the replace op does not apply to a node of type log"))
      (expect (str/includes? (refusal #(patched (view (table-node :insertion))
                                                {:op :replace
                                                 :node-id "t"
                                                 :rows (mapv (fn [i]
                                                               (row (str i) "x" "1"))
                                                             (range 9))}))
                             "the table has 9 rows, its max_rows is 8 (max_rows)"))))

;; A table is the one node whose shape the human keeps reading while it moves,
;; so the same script is asserted row by row under each declared order.
(def ^:private script
  "add a, add b, add c, update b, remove a, re-add a, clear, add d."
  [{:op :append :node-id "t" :rows [(row "a" "Alpha" "3")]}
   {:op :append :node-id "t" :rows [(row "b" "Bravo" "1")]}
   {:op :append :node-id "t" :rows [(row "c" "Charlie" "2")]}
   {:op :append :node-id "t" :rows [(row "b" "Bravo (running)" "1")]}
   {:op :remove :node-id "t" :item-ids ["a"]}
   {:op :append :node-id "t" :rows [(row "a" "Alpha again" "3")]}])

(defn- run-script
  "The view after each step of [[script]], so a stage can be asserted by index."
  [order]
  (reductions (fn [v op]
                (patched v op))
              (view (table-node order))
              script))

(defdescribe
  table-order-test
  (it "in insertion order an update keeps the row's slot and a re-add arrives at the END"
      (let [stages (vec (run-script :insertion))]
        (expect (= ["a"] (row-ids (nth stages 1))))
        (expect (= ["a" "b" "c"] (row-ids (nth stages 3))))
        (expect (= ["a" "b" "c"] (row-ids (nth stages 4))))
        (expect (= "Bravo (running)"
                   (first (:cells (first (filter #(= "b" (:id %))
                                                 (:rows (node (nth stages 4) "t"))))))))
        (expect (= ["b" "c"] (row-ids (nth stages 5))))
        (expect (= ["b" "c" "a"] (row-ids (nth stages 6))))))
  (it "newest-first is the mirror of insertion, from the same record"
      (let [stages (vec (run-script :newest-first))]
        (expect (= ["c" "b" "a"] (row-ids (nth stages 3))))
        (expect (= ["a" "c" "b"] (row-ids (nth stages 6))))))
  (it
    "a declared column order sorts numerically when every cell is a number, ties keeping insertion order"
    (let [stages (vec (run-script {:by "n" :dir :asc}))]
      (expect (= ["b" "c" "a"] (row-ids (nth stages 3))))
      (expect (= ["b" "c" "a"] (row-ids (nth stages 6))))))
  (it "a descending order reverses it and still keeps blanks last"
      (let [v (-> (view (table-node {:by "n" :dir :desc}))
                  (patched {:op :append
                            :node-id "t"
                            :rows [(row "a" "Alpha" "3") (row "blank" "Blank" "")
                                   (row "b" "Bravo" "10")]}))]
        (expect (= ["b" "a" "blank"] (row-ids v)))))
  (it "sorts as text when the column is not numeric, case-insensitively"
      (let [v (-> (view (table-node {:by "name"}))
                  (patched
                    {:op :append :node-id "t" :rows [(row "a" "beta" "1") (row "b" "Alpha" "2")]}))]
        (expect (= ["b" "a"] (row-ids v)))))
  (it "refuses an order naming a column the table does not declare, at declaration"
      (expect (some? (hs/live-node-error (table-node {:by "nope"}))))))

(def ^:private ci-view
  "The shape an extension watching a CI run declares: what is happening, how far
   it has got, the score, one row per job, the failing step's output, and the
   pointer the human opens."
  (->
    (view {:id "run"
           :type :status
           :text "3 of 18 jobs failed"
           :tone :error
           :detail "workflow CI on main"}
          {:id "jobs" :type :progress :label "Jobs" :value 1.0 :done 18 :total 18}
          {:id "score"
           :type :stat
           :label "Score"
           :stats [{:id "passed" :label "passed" :value-text "15" :tone :ok}
                   {:id "failed" :label "failed" :value-text "3" :tone :error}]}
          {:id "steps"
           :type :steps
           :label "Failing job"
           :steps [{:id "1" :label "Set up job" :tone :ok}
                   {:id "2" :label "Run tests" :tone :error :detail "181 assertions, 2 failed"}
                   {:id "3" :label "Upload artifacts" :tone :idle}]}
          (assoc (table-node :insertion)
            :id "t"
            :label "Jobs"
            :columns [{:id "job" :label "Job"} {:id "took" :label "Took" :align :right}])
          {:id "log" :type :log :label "Failing step" :lines [] :window-lines 2000}
          {:id "links"
           :type :link
           :label "Links"
           :links [{:id "run"
                    :label "Run on GitHub"
                    :target-kind :url
                    :target "https://github.com/Blockether/vis/actions/runs/1"}
                   {:id "log-file" :label "Saved log" :target-kind :path :target "target/ci.log"}]})
    (patched {:op :append
              :node-id "t"
              :rows [{:id "1" :cells ["tests / ubuntu-latest" "13m0s"] :tone :error}
                     {:id "2" :cells ["classpath / vis-channel-tui" "21s"] :tone :ok}]}
             {:op :append :node-id "log" :lines ["FAIL in (live-view-test)" "expected: 2 rows"]})))

;; The model's surface is DATA. The human watches the stream and reads the
;; document; the model is handed the picture as values, so nothing it acts on has
;; to be recovered from a sentence.

(defdescribe
  picture-test
  (it "hands the model the ids it declared, so a node it read is a node it can patch"
      (expect (= ["run" "jobs" "score" "steps" "t" "log" "links"]
                 (mapv :id (:nodes (:view (live/picture ci-view)))))))
  (it "hands over values, not prose: a tone is a keyword and a stat is its own number"
      (let [score (node (:view (live/picture ci-view)) "score")]
        (expect (= :error (:tone (node (:view (live/picture ci-view)) "run"))))
        (expect (= [{:id "passed" :label "passed" :value-text "15" :tone :ok}
                    {:id "failed" :label "failed" :value-text "3" :tone :error}]
                   (:stats score)))))
  (it "gives every node back as a node the engine would accept"
      (expect (every? nil? (map hs/live-node-error (:nodes (:view (live/picture ci-view)))))))
  (it "gives the model the log's TAIL and counts what stayed in the record"
      (let [v
            (patched (view (log-node 100000))
                     {:op :append :node-id "log" :lines (mapv #(str "line " %) (range 300))})

            {:keys [view elided]}
            (live/picture v)]

        (expect (= 120 (count (:lines (node view "log")))))
        (expect (= "line 180" (first (:lines (node view "log")))))
        (expect (= 300 (:total-lines (node view "log"))))
        (expect (= [{:node-id "log" :items 180}] elided))))
  (it "budgets a table the same way, and says how many rows it left"
      (let [v
            (patched (view (table-node :insertion))
                     {:op :append
                      :node-id "t"
                      :rows [(row "a" "A" "1") (row "b" "B" "2") (row "c" "C" "3")]})

            {:keys [view elided]}
            (live/picture v {:table-rows 2})]

        (expect (= ["a" "b"] (mapv :id (:rows (node view "t")))))
        (expect (= [{:node-id "t" :items 1}] elided))))
  (it "FLATTENS the rows a surface arranges, because the model reads content, not layout"
      (let [v
            (view {:id "state" :type :status :text "queued" :tone :idle}
                  {:id "reading"
                   :type :flex
                   :direction :row
                   :children [(log-node) (table-node :insertion)]})

            md
            (live/->markdown v)]

        (expect (= ["state" "log" "t"] (mapv :id (:nodes (:view (live/picture v)))))
                "a group is not a node the model reads — its children are")
        (expect (not (str/includes? md "reading")))
        (expect (= md (live/->markdown (:view (live/parse-markdown md))))
                "so the document read back renders identically, flat")))
  ;; Regression, session c6473f43-3b3b-48f0-b309-64b7b37e8a21: a row's PARENT — the group
  ;; the producer declared it into, and the one thing the surfaces fold by — never reached
  ;; the document, so a view reopened from markdown lost the grouping the panes paint.
  (it "carries a row's parent into the document and back out of it"
      (let [v
            (patched (view (table-node :insertion))
                     {:op :append
                      :node-id "t"
                      :rows [(assoc (row "a" "3.13" "1") :parent "python-package")
                             (assoc (row "b" "3.14" "2") :parent "python-package")
                             (row "c" "Lint" "3")]})

            md
            (live/->markdown v)

            back
            (:view (live/parse-markdown md))

            t
            (first (filter #(= :table (:type %)) (:nodes back)))]

        (expect (str/includes? md "| / |"))
        (expect (= ["python-package" "python-package" nil] (mapv :parent (:rows t))))
        (expect (= md (live/->markdown back)) "so a grouped table read back renders identically")))
  (it "carries a declared group's label, tone, order and open state into the document and back"
      (let [v
            (patched
              (view (table-node :insertion))
              {:op :append
               :node-id "t"
               :groups
               [{:id "python-package" :label "Python package" :order 0 :tone :ok :is-open true}]
               :rows [(assoc (row "a" "3.13" "1") :parent "python-package") (row "c" "Lint" "3")]})

            md
            (live/->markdown v)

            back
            (:view (live/parse-markdown md))

            t
            (first (filter #(= :table (:type %)) (:nodes back)))]

        (expect (str/includes? md "_/ python-package !ok #0 +open = Python package_"))
        (expect (= [{:id "python-package" :label "Python package" :order 0 :tone :ok :is-open true}]
                   (:groups t)))
        (expect (= md (live/->markdown back)) "so a declared group read back renders identically")))
  (it "re-tones a declared group without dropping the label it was declared with"
      (let [v (-> (view (table-node :insertion))
                  (patched {:op :append
                            :node-id "t"
                            :groups [{:id "tests" :label "Tests"}]
                            :rows [(assoc (row "a" "unit" "1") :parent "tests")]})
                  (patched {:op :append :node-id "t" :groups [{:id "tests" :tone :error}]}))]
        (expect (= [{:id "tests" :label "Tests" :tone :error}] (:groups (node v "t"))))))
  (it
    "applies the order the table declared and then says `insertion`, so mounting the picture again cannot sort it twice"
    (let [v
          (patched (view (table-node :newest-first))
                   {:op :append
                    :node-id "t"
                    :rows [(row "a" "A" "1") (row "b" "B" "2") (row "c" "C" "3")]})

          t
          (node (:view (live/picture v)) "t")]

      (expect (= ["c" "b" "a"] (mapv :id (:rows t))))
      (expect (= :insertion (:order t))))))

(defdescribe picture-control-state-test
             (it "leaves table selection controls out of the model picture and its markdown inverse"
                 (let [selectable
                       (assoc (table-node :insertion)
                         :rows [(row "a" "A" "1")]
                         :is-selectable true
                         :selected-ids ["a"])

                       table
                       (node (:view (live/picture (view selectable))) "t")]

                   (expect (not (contains? table :is-selectable)))
                   (expect (not (contains? table :selected-ids))))))

(defdescribe
  markdown-test
  (it "gives the model the log's TAIL and says how many lines it left in the record"
      (let [v
            (patched (view (log-node 100000))
                     {:op :append :node-id "log" :lines (mapv #(str "line " %) (range 100))})

            md
            (live/->markdown v {:log-tail-lines 3})]

        (expect (str/includes? md "line 97\nline 98\nline 99"))
        (expect (not (str/includes? md "line 96")))))
  (it "gives the model a window of a long table and says how many rows it left"
      (let [v
            (patched (view (assoc (table-node :insertion) :max-rows 100))
                     {:op :append
                      :node-id "t"
                      :rows (mapv #(row (str %) (str "row " %) (str %)) (range 30))})

            md
            (live/->markdown v {:table-rows 2})]

        (expect (str/includes? md "| row 1 | 1 |"))
        (expect (not (str/includes? md "| row 2 | 2 |")))))
  (it "keeps a cell that carries a pipe or a newline inside its own row"
      (let [v (patched (view (table-node :insertion))
                       {:op :append :node-id "t" :rows [(row "a" "a | b\nc" "1")]})]
        (expect (str/includes? (live/->markdown v) "| a \\| b c | 1 |"))))
  (it "fences a log around whatever backticks its lines carry"
      (let [v (patched (view (log-node 10))
                       {:op :append :node-id "log" :lines ["```" "still the log"]})]
        (expect (str/includes? (live/->markdown v) "````\n```\nstill the log\n````"))))
  (it "counts a progress that declared its parts, instead of calling it indeterminate"
      (let [md (live/->markdown (view {:id "p" :type :progress :label "Jobs" :done 15 :total 18}))]
        (expect (str/includes? md "**83%** · 15/18 done"))
        (expect (not (str/includes? md "_working_")))
        ;; and the law holds for it: a document that says 83% parses back to a
        ;; view that renders 83% again.
        (expect (= md (live/->markdown (:view (live/parse-markdown md))))))))

;; The model's surface is TWO-WAY. Everything below leans on one law: a picture
;; that elided nothing renders back exactly, so `->markdown` and
;; `parse-markdown` cannot drift apart without a test here going red.

(defn- rich-view
  "One view painting every node type, carrying what breaks a naive render: a pipe
   and a separator inside a cell, a fence inside a log, two nodes sharing a
   label, and a row that stops before the last column."
  []
  (view {:id "run" :type :status :label "Run" :text "completed" :tone :ok :detail "18 jobs"}
        {:id "pace" :type :progress :label "Jobs" :value 0.5 :done 9 :total 18}
        {:id "score"
         :type :stat
         :label "Score"
         :stats [{:id "p" :label "passed" :value-text "18" :tone :ok}
                 {:id "f" :label "failed" :value-text "0 · none" :tone :warn}]}
        {:id "phases"
         :type :steps
         :label "Phases"
         :steps [{:id "a" :label "checkout" :tone :ok :detail "12s"}
                 {:id "b" :label "test" :tone :running :value 0.42}]}
        {:id "out"
         :type :log
         :label "Output"
         :window-lines 2000
         :lines ["$ clojure -M:test" "``` fenced inside" "done"]}
        {:id "jobs"
         :type :table
         :label "Jobs"
         :max-rows 5000
         :order :insertion
         :columns [{:id "job" :label "Job"} {:id "took" :label "Took" :align :right}]
         :rows [{:id "r1" :cells ["tests | ubuntu\nlatest" "13m0s"] :tone :ok}
                {:id "r2" :cells ["lint"] :tone :warn}]}
        {:id "links"
         :type :link
         :label "Links"
         :links
         [{:id "l1" :label "run" :target-kind :url :target "https://example.com/run" :tone :ok}
          {:id "l2" :label "output" :target-kind :path :target "/tmp/out.txt"}
          {:id "l3" :label "artifact" :target-kind :attachment :target "att-1"}]}))

(defn- repainted
  "`view` rendered, read back, and rendered again — the two pictures, so a test
   compares what the model would actually be handed."
  ([v] (repainted v nil))
  ([v result]
   (let [md
         (live/->markdown v {:result result})

         back
         (live/parse-markdown md)]

     {:md md :again (live/->markdown (:view back) {:result (:result back)}) :back back})))

(defdescribe
  markdown-round-trip-test
  (it "reads its own picture back as the view that painted it, node for node"
      (let [{:keys [md again back]} (repainted (rich-view)
                                               {:view-id "v"
                                                :is-completed false
                                                :reason :interrupted
                                                :summary "the human stopped watching"
                                                :error "gh exited 1"})]
        (expect (= md again))
        (expect (empty? (:elided back)))
        (expect (= [:status :progress :stat :steps :log :table :link]
                   (mapv :type (:nodes (:view back)))))
        (expect (= ["Run" "Jobs" "Score" "Phases" "Output" "Jobs" "Links"]
                   (mapv :label (:nodes (:view back)))))
        ;; Two nodes share a label, so the second earns a numbered address rather
        ;; than colliding with the first.
        (expect (= ["run" "jobs" "score" "phases" "output" "jobs-2" "links"]
                   (mapv :id (:nodes (:view back)))))
        (expect (= "Watching a CI run" (:title (:view back))))))
  (it "gives every parsed node back to the engine as a node the engine accepts"
      (let [{:keys [back]} (repainted (rich-view))]
        (expect (every? nil? (map hs/live-node-error (:nodes (:view back)))))))
  (it
    "carries the verdict both ways, telling the summary from what went wrong"
    (let [{:keys [back]} (repainted (rich-view)
                                    {:view-id "v"
                                     :is-completed false
                                     :reason :failed
                                     :summary "3 of 18 jobs failed"
                                     :error "gh exited 1"})]
      (expect
        (= {:is-completed false :reason :failed :summary "3 of 18 jobs failed" :error "gh exited 1"}
           (:result back)))))
  (it "paints an empty state that names its own type, and a table keeps its columns"
      (let [{:keys [md again back]} (repainted (view
                                                 {:id "s" :type :stat :label "Score" :stats []}
                                                 {:id "t" :type :steps :label "Phases" :steps []}
                                                 (log-node)
                                                 (table-node :insertion)
                                                 {:id "k" :type :link :label "Links" :links []}
                                                 {:id "p" :type :progress :label "Scanning"}))]
        (expect (= md again))
        (expect (= [:stat :steps :log :table :link :progress] (mapv :type (:nodes (:view back)))))
        ;; A table with no rows still says what it is watching: the header is the
        ;; declaration, and `_no rows yet_` goes UNDER it.
        (expect (= ["Name" "N"] (mapv :label (:columns (nth (:nodes (:view back)) 3)))))
        (expect (= [:right] (keep :align (:columns (nth (:nodes (:view back)) 3)))))))
  (it "keeps a pipe inside a cell and flattens the newline that would end the row"
      (let [{:keys [back]}
            (repainted (rich-view))

            table
            (nth (:nodes (:view back)) 5)]

        (expect (= ["tests | ubuntu latest" "13m0s"] (:cells (first (:rows table)))))
        ;; The row that stopped short is painted to the full width, so it reads back that way.
        (expect (= ["lint" ""] (:cells (second (:rows table)))))
        (expect (= [:ok :warn] (mapv :tone (:rows table))))))
  (it "repaints a truncated log exactly, because the count of what scrolled past is stamped"
      (let [{:keys [md again back]}
            (repainted (view (assoc (log-node 300) :lines (mapv #(str "line " %) (range 300)))))

            node
            (first (:nodes (:view back)))]

        (expect (= md again))
        (expect (= 300 (:total-lines node)))
        (expect (= 120 (count (:lines node))))
        (expect (= [{:node-id "output" :items 180}] (:elided back)))))
  (it "says which rows a budget left behind rather than pretending it holds them"
      (let [{:keys [back]} (repainted (view (assoc (table-node :insertion)
                                              :label "Jobs"
                                              :max-rows 5000
                                              :rows (mapv (fn [i]
                                                            (row (str "r" i) (str i) "1"))
                                                          (range 60)))))]
        (expect (= [{:node-id "jobs" :items 10}] (:elided back)))
        (expect (= 50 (count (:rows (first (:nodes (:view back)))))))))
  (it "hands a hand-written picture to the engine, addressed by what its labels earn"
      (let
        [authored
         (str
           "# Deploying\n_three hosts_\n\n" "### Progress\n**0%** · 0/3 done\n\n"
           "### Hosts\n| Host | State |\n| --- | --- |\n| alpha | queued |\n| beta | queued |\n\n"
           "### Output\n_no output yet_")

         declared
         (:view (live/parse-markdown authored))

         running
         (live/apply-patch (merge (view) declared)
                           {:view-id "v"
                            :seq 1
                            :ops [{:op :append
                                   :node-id "hosts"
                                   :rows [{:id "alpha" :cells ["alpha" "done"] :tone :ok}]}
                                  {:op :append :node-id "output" :lines ["alpha: ok"]}]})]

        (expect (= ["progress" "hosts" "output"] (mapv :id (:nodes declared))))
        (expect (= "three hosts" (:description declared)))
        ;; A row is addressed by the cell the eye reads first, so the patch lands
        ;; ON the row it names instead of appending a second `alpha`.
        (expect (= ["alpha" "beta"] (mapv :id (:rows (node running "hosts")))))
        (expect (str/includes? (live/->markdown running) "| ok | alpha | done |"))
        (expect (str/includes? (live/->markdown running) "alpha: ok"))))
  (it "refuses a picture no view could have painted, naming the line to fix"
      (expect (= "a view opens with `# <title>`" (refusal #(live/parse-markdown "not a title"))))
      (expect (= "no live node paints this: \"not a node at all\""
                 (refusal #(live/parse-markdown "# T\n\n### X\nnot a node at all"))))
      (expect (= "a heading with nothing under it paints no node"
                 (refusal #(live/parse-markdown "# T\n\n### X\n"))))
      (expect (= "a log's code fence is never closed"
                 (refusal #(live/parse-markdown "# T\n\n### Out\n```\nstill going"))))
      (expect (= "a row paints more cells than the table declares: 2 against 1"
                 (refusal #(live/parse-markdown "# T\n\n### X\n| A |\n| --- |\n| a | b |"))))
      (expect (str/starts-with? (str (refusal #(live/parse-markdown
                                                 "# T\n\n> **exploded**\n\n### X\n[ok] **hi**")))
                                "no view ends \"exploded\""))))

(defn- canvas-node
  []
  {:id "g"
   :type :canvas
   :is-selectable true
   :selected-ids ["build"]
   :cards [{:id "plan" :title "Plan" :tone :ok}
           {:id "build"
            :title "Build"
            :tone :running
            :meta "2 m"
            :edges [{:from "plan" :label "spec" :tone :ok :is-active true}]}]})

(defdescribe
  canvas-test
  (it "replaces a whole card by id and adds a new card after the cards before it"
      (let [v (patched (view (canvas-node))
                       {:op :append
                        :node-id "g"
                        :cards [{:id "build" :title "Build" :tone :ok}
                                {:id "ship" :title "Ship" :edges [{:from "build"}]}]})]
        (expect (= [{:id "plan" :title "Plan" :tone :ok} {:id "build" :title "Build" :tone :ok}
                    {:id "ship" :title "Ship" :edges [{:from "build"}]}]
                   (:cards (node v "g"))))))
  (it "drops a removed card from the selection, so no surface marks a card that is gone"
      (let [removed
            (patched (view (canvas-node)) {:op :remove :node-id "g" :item-ids ["build"]})

            cleared
            (patched (view (canvas-node)) {:op :clear :node-id "g"})]

        (expect (= [] (:selected-ids (node removed "g"))))
        (expect (= {:cards [] :selected-ids []}
                   (select-keys (node cleared "g") [:cards :selected-ids])))))
  (it "refuses a selection that names no card, and a selection on a canvas that is not selectable"
      (expect (str/includes?
                (refusal #(patched (view (canvas-node))
                                   {:op :set :node-id "g" :selected-ids ["missing"]}))
                "node g /selected_ids - a selected id names no card of the canvas (selection)"))
      (expect (some? (refusal #(patched (view (dissoc (canvas-node) :is-selectable :selected-ids))
                                        {:op :set :node-id "g" :selected-ids ["plan"]})))))
  (it "lets the owner move the camera and lock it"
      (let [v (patched (view (canvas-node))
                       {:op :set :node-id "g" :zoom 1.5 :focus "plan" :is-locked true})]
        (expect (= {:zoom 1.5 :focus "plan" :is-locked true}
                   (select-keys (node v "g") [:zoom :focus :is-locked])))))
  (it "reads its markdown back to the same cards, arrows and camera"
      (let [v
            (view (assoc (canvas-node)
                    :zoom 1.0
                    :focus "build"))

            back
            (live/parse-markdown (live/->markdown v))]

        (expect (= (dissoc (node v "g") :id) (dissoc (first (:nodes (:view back))) :id))))))

(defn- scene-node
  []
  {:id "s"
   :type :scene
   :width 10.0
   :height 5.0
   :background "#000000"
   :fov 40.0
   :is-wrapping true
   :tick-ms 100
   :meshes []
   :objects [{:id "rock"
              :mesh "icosahedron"
              :x 1.0
              :y 2.0
              :z 0.0
              :rx 0.0
              :ry 0.0
              :rz 0.0
              :scale 2.0
              :color "#c8a26b"
              :is-emissive false}]})

(defdescribe
  scene-test
  (it "keeps every key that a change leaves out, so a moved rock keeps its mesh, size and colour"
      (let [v (patched (view (scene-node))
                       {:op :append :node-id "s" :objects [{:id "rock" :x 3.5 :rz 45.0}]})]
        (expect (= {:id "rock"
                    :mesh "icosahedron"
                    :x 3.5
                    :y 2.0
                    :z 0.0
                    :rx 0.0
                    :ry 0.0
                    :rz 45.0
                    :scale 2.0
                    :color "#c8a26b"
                    :is-emissive false}
                   (first (:objects (node v "s")))))))
  (it "starts a new object from the defaults of the contract"
      (let [v (patched (view (scene-node))
                       {:op :append :node-id "s" :objects [{:id "shot" :mesh "sphere" :x 4.0}]})]
        (expect (= (merge (:object hs/scene-defaults) {:id "shot" :mesh "sphere" :x 4.0})
                   (second (:objects (node v "s")))))))
  (it "refuses an object that names no mesh or an unknown one, because no surface can draw it"
      (expect (some? (refusal #(patched
                                 (view (scene-node))
                                 {:op :append :node-id "s" :objects [{:id "shot" :x 1.0}]}))))
      (expect (str/includes? (str (refusal #(patched (view (scene-node))
                                                     {:op :append
                                                      :node-id "s"
                                                      :objects [{:id "ufo" :mesh "saucer"}]})))
                             "unknown mesh")))
  (it "lets a mesh and the objects that use it arrive in one patch"
      (let [shard
            {:id "shard" :vertices [[0.0 1.0 0.0] [-1.0 -1.0 0.0] [1.0 -1.0 0.0]] :faces [[0 1 2]]}

            v
            (patched
              (view (scene-node))
              {:op :append :node-id "s" :meshes [shard] :objects [{:id "bit" :mesh "shard"}]})]

        (expect (= ["rock" "bit"] (mapv :id (:objects (node v "s")))))))
  (it "refuses a face that names a missing vertex, which a renderer would read past the end"
      (expect (str/includes? (str (refusal #(patched (view (scene-node))
                                                     {:op :append
                                                      :node-id "s"
                                                      :meshes [{:id "bad"
                                                                :vertices [[0.0 0.0 0.0]
                                                                           [1.0 0.0 0.0]
                                                                           [0.0 1.0 0.0]]
                                                                :faces [[0 1 3]]}]})))
                             "missing vertex"))))

(defn- lane
  ([id label tone start] {:id id :label label :tone tone :start start})
  ([id label tone start end] (assoc (lane id label tone start) :end end)))

(defn- timeline-node [& lanes] {:id "tl" :type :timeline :label "Timeline" :lanes (vec lanes)})

(defdescribe
  timeline-patch-test
  (it "appends lanes by id like steps: a known id is replaced in place, a new id goes last"
      (let [v (patched (view (timeline-node (lane "a" "Build" :running 0)
                                            (lane "b" "Lint" :ok 0 5)))
                       {:op :append
                        :node-id "tl"
                        :lanes [(lane "a" "Build" :ok 0 9) (lane "c" "Test" :idle 3)]})]
        (expect (= [(lane "a" "Build" :ok 0 9) (lane "b" "Lint" :ok 0 5) (lane "c" "Test" :idle 3)]
                   (:lanes (node v "tl"))))))
  (it "sets the lane list as a whole, removes lanes by id, and clears them"
      (let [v (view (timeline-node (lane "a" "Build" :running 0) (lane "b" "Lint" :ok 0 5)))]
        (expect (= [(lane "c" "Test" :idle 3)]
                   (:lanes (node
                             (patched v {:op :set :node-id "tl" :lanes [(lane "c" "Test" :idle 3)]})
                             "tl"))))
        (expect (= ["b"]
                   (mapv :id
                         (:lanes (node (patched v {:op :remove :node-id "tl" :item-ids ["a"]})
                                       "tl")))))
        (expect (= [] (:lanes (node (patched v {:op :clear :node-id "tl"}) "tl"))))))
  (it "refuses a set or an append that would hold more lanes than the contract allows"
      (let [bound
            (long (:max-lanes hs/lane-defaults))

            lanes
            (mapv #(lane (str "l" %) (str "Lane " %) :idle 0) (range bound))

            v
            (view (apply timeline-node lanes))

            more
            (conj lanes (lane "extra" "Extra" :idle 0))]

        (expect (str/includes? (str (refusal #(patched v
                                                       {:op :append
                                                        :node-id "tl"
                                                        :lanes [(lane "extra" "Extra" :idle 0)]})))
                               (str "the maximum is " bound " (maxItems)")))
        (expect (str/includes? (str (refusal #(patched v {:op :set :node-id "tl" :lanes more})))
                               (str "the maximum is " bound " (maxItems)"))))))

(defdescribe
  timeline-markdown-test
  (it "prints one bullet per lane with UTC times, `now` for a running lane, and reads it back"
      (let [v
            (view (timeline-node (lane "build" "Build" :ok 1767225600000 1767225680000)
                                 (assoc (lane "run-tests" "Run tests" :running 1767225620000)
                                   :detail "12 of 40")))

            {:keys [md again back]}
            (repainted v)]

        (expect (str/includes?
                  md
                  (str "- [ok] Build · 2026-01-01T00:00:00.000Z → 2026-01-01T00:01:20.000Z\n"
                       "- [running] Run tests — 12 of 40 · 2026-01-01T00:00:20.000Z → now")))
        (expect (= md again))
        (expect (= (:lanes (node v "tl")) (:lanes (first (:nodes (:view back))))))))
  (it "keeps an empty timeline a timeline through the round trip"
      (let [{:keys [md again back]} (repainted (view (timeline-node)))]
        (expect (= md again))
        (expect (= {:type :timeline :lanes []}
                   (select-keys (first (:nodes (:view back))) [:type :lanes]))))))

(defdescribe
  badge-list-chart-markdown-test
  (it "reads badges, list items and chart series back with their ids, tones and values"
      (let [nodes
            [{:id "bd"
              :type :badge
              :badges [{:id "a" :label "Alpha" :tone :ok} {:id "b" :label "Beta · next"}]}
             {:id "ls"
              :type :list
              :is-ordered true
              :items [{:id "x" :text "First" :detail "Soon — or later" :tone :warn}
                      {:id "y" :text "Second"}]}
             {:id "ch"
              :type :chart
              :kind :line
              :categories ["Mon" "Tue"]
              :series [{:id "api" :label "API" :tone :ok :values [1 2.5]}]}]

            {:keys [md again back]}
            (repainted (apply view nodes))]

        (expect (= md again))
        (expect (= (mapv #(dissoc % :id) nodes) (mapv #(dissoc % :id) (:nodes (:view back)))))))
  (it "keeps an empty badge row, list and chart through the round trip"
      (let [{:keys [md again back]} (repainted (view
                                                 {:id "bd" :type :badge :badges []}
                                                 {:id "ls" :type :list :is-ordered false :items []}
                                                 {:id "ch" :type :chart :kind :bar :series []}))]
        (expect (= md again))
        (expect (= [{:type :badge :badges []} {:type :list :is-ordered false :items []}
                    {:type :chart :kind :bar :series []}]
                   (mapv #(dissoc % :id) (:nodes (:view back)))))))
  (it
    "appends chart series by id and holds the series bound of the contract"
    (let [series
          (fn [id & values]
            {:id id :label (str "S " id) :values (vec values)})

          v
          (patched (view {:id "ch" :type :chart :kind :bar :series [(series "a" 1) (series "b" 2)]})
                   {:op :append :node-id "ch" :series [(series "a" 9) (series "c" 3)]})

          bound
          (long (:max-series hs/chart-defaults))

          full
          (view {:id "ch"
                 :type :chart
                 :kind :bar
                 :series (mapv #(series (str "s" %) %) (range bound))})]

      (expect (= [(series "a" 9) (series "b" 2) (series "c" 3)] (:series (node v "ch"))))
      (expect (str/includes?
                (str (refusal #(patched full {:op :append :node-id "ch" :series [(series "x" 1)]})))
                (str "the maximum is " bound " (maxItems)"))))))

(defdescribe datetime-markdown-test
             (it "prints the mode and the bounds in the domain line and reads the field back"
                 (let [field
                       {:id "due"
                        :name "due"
                        :type :datetime
                        :label "Due"
                        :is-required false
                        :is-secret false
                        :mode :date
                        :min "2026-01-01"
                        :max "2026-12-31"
                        :value "2026-03-14"}

                       {:keys [md again back]}
                       (repainted (view field))]

                   (expect (str/includes? md "Due: 2026-03-14"))
                   (expect (= md again))
                   (expect (= (dissoc field :id :name)
                              (dissoc (first (:nodes (:view back))) :id :name))))))


(defdescribe
  shared-component-round-trip-test
  (it "reads a tally, a comparison and numbered code back as the nodes that painted them"
      (let [v
            (view {:id "t"
                   :type :tally
                   :label "Tests"
                   :segments [{:label "passed" :count 41 :tone :ok}
                              {:label "failed" :count 1 :tone :error}]
                   :total 44}
                  {:id "c"
                   :type :compare
                   :label "Check"
                   :rows [{:label "expected" :text ":success" :tone :ok}
                          {:label "actual" :text "nil\n  more" :tone :error :language "clojure"}]}
                  {:id "k"
                   :type :code
                   :label "Source"
                   :text "a\nb"
                   :language "clojure"
                   :start-line 102
                   :marks [103]})

            {:keys [md again back]}
            (repainted v)]

        (expect (= md again))
        (expect (= [{:segments [{:label "passed" :count 41 :tone :ok}
                                {:label "failed" :count 1 :tone :error}]
                     :total 44}
                    {:rows [{:label "expected" :text ":success" :tone :ok}
                            {:label "actual" :text "nil\n  more" :tone :error :language "clojure"}]}
                    {:text "a\nb" :start-line 102 :marks [103]}]
                   (mapv #(select-keys % [:segments :total :rows :text :start-line :marks])
                         (:nodes (:view back))))))))

(defdescribe
  live-patch-policy-test
  (it "refuses a timeline lane that ends before it starts"
      (let [v (view {:id "timeline" :type :timeline :lanes []})]
        (expect (str/includes?
                  (refusal #(patched v {:op :append :node-id "timeline"
                                        :lanes [{:id "bad" :label "Bad" :tone :ok
                                                 :start 20 :end 10}]}))
                  "the lane ends before it starts"))))
  (it "refuses a diff thread without an anchor"
      (let [v (view {:id "diff" :type :diff :patch "" :threads []})]
        (expect (some? (refusal #(patched v {:op :thread :node-id "diff"
                                             :thread {:id "t9" :messages []}}))))))
  (it "refuses an agent note on a view that is not an app"
      (expect (some? (refusal #(patched (view (log-node)) {:op :agent-note :text "Note"}))))))
