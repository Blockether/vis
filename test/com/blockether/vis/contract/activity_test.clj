(ns com.blockether.vis.contract.activity-test
  "The same Activity receipt is consumed by Python, Companion and TUI."
  (:require [clojure.data.json :as json]
            [com.blockether.vis.contract.document :as document]
            [clojure.java.io :as io]
            [com.blockether.vis.contract.activity :as activity]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.contract.gateway :as gateway]
            [lazytest.core :refer [defdescribe describe expect it]]))

(defdescribe shared-activity-copy-test
             (it "shared activity copy"
                 (doseq [{:strs [name projection text]}
                         (json/read-str (slurp (io/resource
                                                 "vis-contract/fixtures/activity-copy.json")))]
                   (let [receipt (activity/from-wire projection)]
                     (expect (some? receipt) name)
                     (expect (= text (activity/copy-text receipt)) name)))))

(defdescribe
  portable-activity-contract-test
  (it "portable activity contract"
      (let [fixture (json/read-str (slurp (io/resource "vis-contract/fixtures/activity.json")))]
        (expect (nil? (io/resource "vis-contract/activity.json")))
        (expect (document/valid? "activity" fixture))
        (expect (document/valid-json? "activity" "projection" fixture))
        (doseq [old-key ["anchor" "schema_version" "view_id"]]
          (expect (not (document/valid-json? "activity" "projection" (assoc fixture old-key 1)))))
        (doseq [show-start [true false]]
          (expect (document/valid-json?
                    "activity"
                    "declaration"
                    {"presenter" "tests" "label" "Check components" "show_start" show-start})))
        (doseq [show-start [nil 0 1 "false"]]
          (expect (not (document/valid-json? "activity"
                                             "declaration"
                                             {"presenter" "tests" "show_start" show-start}))))
        (expect (not (document/valid-json? "activity"
                                           "declaration"
                                           {"presenter" "tests" "state" "succeeded"}))))))

(defdescribe result-summary-fixture-test
             (it "validates retained result summaries as Activity text"
                 (let [read-fixture
                       (fn [name]
                         (json/read-str (slurp (io/resource (str "vis-contract/fixtures/" name)))))

                       results
                       (read-fixture "activity-results.json")

                       read-session
                       (read-fixture "activity-read-session.json")]

                   (doseq [projection [results read-session]]
                     (expect (document/valid-json? "activity" "projection" projection)))
                   (expect (string? (json/read-str (get-in read-session
                                                           ["rows" 0 "result_summary"])))))))

(defdescribe persistent-handle-id-contract-test
             (it "persistent handle id contract"
                 (let [fixture
                       (json/read-str (slurp (io/resource "vis-contract/fixtures/activity.json")))

                       view
                       {"headline" "Checking visual differences" "summary" "Done" "content" []}]

                   (doseq [id ["comparison-1" (apply str (repeat 256 "é"))]]
                     (expect (activity/valid-handle-id? id))
                     (expect (activity/valid-presentation? (assoc view "handle_id" id)))
                     (expect (activity/valid-projection?
                               (assoc-in fixture ["rows" 0 "handle_id"] id))))
                   (doseq [id ["" "  " (apply str (repeat 257 "é")) (apply str (repeat 171 "界"))
                               "line\nbreak" (str "line" (char 8232) "break") true]]
                     (expect (not (activity/valid-handle-id? id)))
                     (expect (not (activity/valid-presentation? (assoc view "handle_id" id))))
                     (expect (not (activity/valid-projection?
                                    (assoc-in fixture ["rows" 0 "handle_id"] id))))))))

(defdescribe
  shared-activity-admission-test
  (it "shared activity admission"
      (doseq [{:strs [name valid projection]}
              (json/read-str (slurp (io/resource "vis-contract/fixtures/activity-cases.json")))]
        (expect (= valid (boolean (activity/from-wire projection))) name)
        (when valid (expect (= projection (wire/->wire (activity/from-wire projection))) name)))))

(defdescribe
  shared-operation-groups-test
  (it "shared operation groups"
      ;; Regression #201: extension labels must agree with Companion without changing receipts.
      (doseq [{:strs [name projection groups]}
              (json/read-str (slurp (io/resource "vis-contract/fixtures/activity-groups.json")))]
        (let [receipt (activity/from-wire projection)
              group-rows (ns-resolve 'com.blockether.vis.contract.activity 'operation-groups)]

          (expect (some? receipt) name)
          (expect (= projection (wire/->wire receipt)) name)
          (expect (some? group-rows) "The contract owns chronological grouping")
          (when group-rows
            (expect (= groups
                       (mapv (fn [{:keys [id label rows]}]
                               {"id" id "label" label "rows" (mapv :id rows)})
                             (group-rows (:rows receipt))))
                    name))))))

(defdescribe
  shared-argument-groups-test
  (it "shared argument groups"
      (doseq [{:strs [name projection groups]}
              (json/read-str (slurp (io/resource "vis-contract/fixtures/activity-arguments.json")))]
        (let [receipt (activity/from-wire projection)
              group-rows (ns-resolve 'com.blockether.vis.contract.activity 'argument-groups)]

          (expect (some? receipt) name)
          (expect (= projection (wire/->wire receipt)) name)
          (expect (some? group-rows))
          (when group-rows
            (expect (= groups
                       (mapv (fn [{:keys [id rows]}]
                               {"id" id "rows" (mapv :id rows)})
                             (group-rows (:rows receipt))))
                    name))))))

(defdescribe
  complete-presentation-content-test
  (it "complete presentation content"
      ;; Regression #218: retain full result bodies rather than failing size admission.
      (let [text
            (apply str (repeat 20000 "界"))

            block
            {"type" "code" "text" text}

            table
            {"type" "table"
             "columns" (vec (repeat 17 (apply str (repeat 300 "C"))))
             "rows" (vec (repeat 201 (vec (repeat 17 (apply str (repeat 300 "x"))))))}

            content
            (conj (vec (repeat 40 block)) table)

            section
            {"headline" "Results" "summary" "Complete" "content" content}

            presentation
            (assoc section "sections" (vec (repeat 9 section)))]

        (expect (activity/valid-presentation? presentation))
        (expect (not (activity/valid-presentation? (assoc presentation "headline" "two\nlines"))))
        (expect (not (activity/valid-presentation?
                       (assoc presentation
                         "content" [{"type" "table" "columns" ["A"] "rows" [["A" "B"]]}])))))))

(defdescribe table-row-paths-test
             (it "table row paths"
                 ;; BLO-172: a table row may NAME the file it lists, so a reader can open it from
                 ;; the row. One path per row or none at all — a shorter list presses the wrong row.
                 (let [table
                       {"type" "table" "columns" ["Name"] "rows" [["a.clj"] ["b.clj"]]}

                       presentation
                       {"headline" "Listed directory"
                        "summary" "2 files"
                        "content" [(assoc table "paths" ["/w/a.clj" ""])]}]

                   (expect (activity/valid-presentation? presentation))
                   (expect (activity/valid-presentation? (assoc presentation "content" [table])))
                   (expect (not (activity/valid-presentation?
                                  (assoc presentation
                                    "content" [(assoc table "paths" ["/w/a.clj"])])))))))

(defdescribe
  presentation-summary-format-test
  (it "presentation summary format"
      ;; Regression #254: only explicitly marked summaries opt into inline Markdown.
      (let [summary
            "Issues: [#252](https://github.com/Blockether/vis/issues/252)"

            section
            {"headline" "Matches" "summary" summary "content" []}]

        (expect (activity/valid-presentation? section))
        (doseq [format ["inline" "markdown"]]
          (let [formatted (assoc section "summary_format" format)
                presentation (assoc formatted "sections" [formatted])]

            (expect (activity/valid-presentation? presentation))
            (expect (not (activity/valid-presentation? (assoc presentation
                                                         "summary" "two\nlines")))))
          (expect (not (activity/valid-presentation? (assoc section
                                                       "summary_format" format
                                                       "summary" (apply str (repeat 257 "é")))))))
        (doseq [format [nil "" "html" true 7 []]]
          (expect (not (activity/valid-presentation? (assoc section "summary_format" format))))))))

(defdescribe single-oversized-invocation-page-test
             (it "single oversized invocation page"
                 ;; Regression #218: page bytes are a target; one complete invocation always fits.
                 (let [fixture
                       (json/read-str (slurp (io/resource "vis-contract/fixtures/activity.json")))

                       row
                       (assoc (first (get fixture "rows"))
                         "presentation" {"headline" "Result"
                                         "summary" "Complete"
                                         "content" [{"type" "code"
                                                     "text" (apply str (repeat 400000 "界"))}]})

                       page
                       (assoc fixture
                         "rows" [row]
                         "history" {"id" "00000000-0000-4000-8000-000000000218"
                                    "revision" 1
                                    "total" 1
                                    "after" 0
                                    "next_after" nil})]

                   (expect (activity/valid-projection? page))
                   (expect (= page (wire/->wire (activity/from-wire page))))
                   (expect (not (activity/valid-projection? (update page
                                                                    "rows"
                                                                    conj
                                                                    (assoc row
                                                                      "id" "second"
                                                                      "sequence" 2))))))))

(defn- run-stream
  "Fold `step` over `events` with fresh stream state, keeping each output event."
  [step events]
  (second (reduce (fn [[forms out] event]
                    (let [[forms event] (step forms event gateway/turn-terminal-event-types)]
                      [forms (conj out event)]))
                  [{} []]
                  events)))

(defdescribe
  activity-stream-test
  (let [{:strs [events frames]}
        (json/read-str (slurp (io/resource "vis-contract/fixtures/activity-stream.json")))]
    (describe "the shared stream fixture"
              (it "encodes whole events into the fixture frames"
                  (expect (= frames (run-stream activity/encode-stream-event events))))
              (it "decodes the fixture frames back into whole events"
                  (expect (= events (run-stream activity/decode-stream-event frames)))))
    (describe "decoding"
              (it "leaves out a row id that the stream never received"
                  (let [first-frame (first frames)
                        frame (assoc first-frame
                                "seq" 9
                                "row_ids" ["a" "lost" "b"]
                                "activity" (assoc (get first-frame "activity") "rows" []))]

                    (expect (= ["a" "b"]
                               (map #(get % "id")
                                    (get-in (last (run-stream activity/decode-stream-event
                                                              [first-frame frame]))
                                            ["activity" "rows"]))))))
              (it "starts again with whole receipts on a new connection"
                  (expect (contains? (second frames) "row_ids"))
                  (expect (= (second events)
                             (first (run-stream activity/encode-stream-event [(second events)]))))
                  (expect (= (second events)
                             (first (run-stream activity/decode-stream-event [(second events)])))))
              (it "remembers at most 256 forms and resets on both sides together"
                  (let [forms (map #(assoc (first events)
                                      "form_index" %
                                      "seq" (inc %))
                                   (range 300))
                        again (assoc (first events) "seq" 301)
                        encoded (run-stream activity/encode-stream-event (concat forms [again]))]

                    (expect (not (contains? (last encoded) "row_ids")))
                    (expect (= (concat forms [again])
                               (run-stream activity/decode-stream-event encoded))))))))
