(ns com.blockether.vis.internal.gateway.transcript-export-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.gateway.server.transcripts :as transcripts]
            [com.blockether.vis.internal.gateway.state :as state]
            [com.blockether.vis.internal.gateway.transcript-export :as transcript-export]
            [com.blockether.vis.internal.loop :as lp]
            [com.blockether.vis.internal.persistance.core :as ps]
            [com.blockether.vis.internal.persistance.sqlite.test-helpers :as h]
            [com.blockether.vis.test-temp :as test-temp]
            [lazytest.core :refer [defdescribe describe expect it]]))

(defdescribe unavailable-html-test
  (it "returns an alternative when the Vis web app is missing"
    (with-redefs [transcript-export/html (fn [_]
                                          (throw (ex-info "Technical build instructions"
                                                          {:type :transcript-export/no-template})))]
      (let [response (#'transcripts/transcript-html-handler
                       {:path-params {:sid "12345678-1234-1234-1234-123456789012"}})
            body (wire/parse-json (:body response))]
        (expect (= 503 (:status response)))
        (expect (document/valid-json? "gateway" "error_response" body))
        (expect (= {"type" "web_app_missing"
                    "message" "HTML export needs the Vis web app. Export Markdown or a snapshot."
                    "is_public" true}
                   (get body "error")))))))

(def ^:private template
  (str "<html><head>" transcript-export/data-element "<script>app()</script></head></html>"))

(defn- data-json
  "The text inside the data element of the filled page `page`."
  [page]
  (second (re-find #"<script id=\"vis-transcript-data\" type=\"application/json\">(.*?)</script>"
                   page)))

(defn- chunk-text
  "The text of the chunk element `id` of the filled page `page`."
  [page id]
  (second (re-find (re-pattern
                     (str "<script type=\"application/octet-stream\" id=\"" id "\">(.*?)</script>"))
                   page)))

(defn- inflate
  "The UTF-8 text of `base64`, raw DEFLATE in base64, as the page reads a chunk of steps."
  [^String base64]
  (with-open [in (java.util.zip.InflaterInputStream.
                   (io/input-stream (.decode (java.util.Base64/getDecoder) base64))
                   (java.util.zip.Inflater. true))]
    (slurp in :encoding "UTF-8")))

(defdescribe
  fill-test
  (describe "a transcript that holds HTML end tags"
            (it "keeps the data element whole, so the page still reads the transcript"
                (let [data
                      {"turns" [{"text" "</script><script>alert(1)</script><!-- x"}]}

                      page
                      (transcript-export/fill template data)]

                  (expect (= 2 (count (re-seq #"</script>" page))))
                  (expect (= data (wire/parse-json (data-json page))))
                  (expect (str/ends-with? page "<script>app()</script></head></html>")))))
  (describe "a page that is not an export page"
            (it "refuses a page without a data element"
                (expect (= :transcript-export/bad-template
                           (try (transcript-export/fill "<html></html>" {})
                                nil
                                (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))))
            (it "refuses a page with two data elements"
                (expect
                  (= :transcript-export/bad-template
                     (try (transcript-export/fill (str template transcript-export/data-element) {})
                          nil
                          (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))))))

(defn- spawn!
  "Store a subagent session of `parent` that its turn `turn` started, and answer its id."
  [db parent turn task]
  (str (h/fork-session-at-turn! db
                                parent
                                {:through-turn-id turn
                                 :title task
                                 :agent {:parent_id parent
                                         :leader_id parent
                                         :team_id (str turn)
                                         :task task
                                         :status "completed"
                                         :iteration_budget 4
                                         :spawn_key (str (random-uuid))
                                         :spawn_fingerprint "f"
                                         :checkpoint [{:role :user :content "Context"}]}})))

;; Issue #483: the page held only the conversation of the leader, so a subagent row of the page
;; had nothing to open.
(defdescribe
  subagent-conversations-test
  (it
    "puts the conversation of each subagent session below the leader into the page, at any depth"
    (let [db
          (ps/db-create-connection! :memory)

          page
          (io/file (test-temp/temp-dir "transcript-export") transcript-export/page-name)]

      (try
        (spit page template)
        (with-redefs [lp/db-info
                      (constantly db)

                      transcript-export/template-file
                      (constantly page)]

          (let [turn!
                (fn [sid request]
                  (ps/db-store-session-turn! db {:parent-session-id sid :user-request request}))

                leader
                (str (h/store-session! db {:channel :api}))

                child
                (spawn! db leader (turn! leader "Ship the parser") "Fix the parser")

                child-turn
                (turn! child "Fix the parser")

                iteration
                (h/store-iteration! db
                                    {:session-turn-id child-turn
                                     :status :done
                                     :code "attach(png, 'chart.png')"
                                     :attachments [{:tool-call-id "call_A"
                                                    :media-type "image/png"
                                                    :base64 "AQID"
                                                    :filename "chart.png"
                                                    :size 3}]})

                grandchild
                (spawn! db child child-turn "Read the logs")

                _
                (turn! grandchild "Read the logs")

                exported
                (transcript-export/html leader)

                data
                (wire/parse-json (data-json exported))

                documents
                (get data "descendants")

                ;; Contract fixture `transcript-export.json`: the document that the Companion
                ;; suite draws. The page reads these keys.
                fixture
                (get (wire/parse-json (slurp (io/resource
                                               "vis-contract/fixtures/transcript-export.json")))
                     "export")

                last-request
                (fn [sid]
                  (get (peek (get-in documents [sid "turns"])) "request"))]

            (expect (= (set (keys fixture)) (set (keys data))))
            (expect (= #{(set (keys (get-in fixture ["descendants" "child"])))}
                       (into #{} (map (comp set keys)) (vals documents))))
            (expect (= #{child grandchild} (set (keys documents))))
            (expect (= "Fix the parser" (last-request child)))
            (expect (= "Read the logs" (last-request grandchild)))
            ;; The page draws the row of the nested subagent from the document of its parent.
            (expect (= [grandchild]
                       (mapv #(get % "session_id") (get-in documents [child "agents"]))))
            (let [attachment (get-in documents [child "attachments" (str iteration "/0")])]
              (expect (= #{"media_type" "chunk"} (set (keys attachment))))
              (expect (= "image/png" (get attachment "media_type")))
              (expect (= "AQID" (chunk-text exported (get attachment "chunk")))))
            ;; A large export was one JSON string that the browser parsed whole before it drew
            ;; anything. The steps of a turn now wait in a chunk until the reader comes near.
            (let [turn (peek (get-in documents [child "turns"]))]
              (expect (not (contains? turn "iterations")))
              (expect (= ["attach(png, 'chart.png')"]
                         (mapv #(get % "code")
                               (wire/parse-json (inflate (chunk-text
                                                           exported
                                                           (get turn "iterations_chunk"))))))))))
        (finally (ps/db-dispose-connection! db))))))

(defdescribe council-wake-export-test
  (it "keeps one agent and the same Council note in history, forks, search and export"
      (let [db (ps/db-create-connection! :memory)]
        (try
          (with-redefs [lp/db-info (constantly db)]
            (let [leader (str (h/store-session! db {:channel :api}))
                  first-turn (str (ps/db-store-session-turn! db {:parent-session-id leader
                                                                 :user-request "Fix the parser"}))
                  child (spawn! db leader first-turn "Check the parser")
                  body "**Zebracanvas** is ready.\n\nThe full report follows."
                  entry (-> (ps/db-council-insert! db
                                                  {:author_sid child :activation_id "child-turn"
                                                   :content body :source "sdk" :title "Parser check" :created_at 1
                                                   :idempotency_key "review" :fingerprint "review"}
                                                  [] false)
                            :entry)
                  wake (str (ps/db-store-session-turn! db {:parent-session-id leader
                                                           :request-kind :council
                                                           :council-entry-id (:entry_id entry)
                                                           :user-request "Read the Council input"}))
                  export (transcript-export/export-data leader)
                  search (wire/canonical (state/search-session-matches "Zebracanvas"))
                  expected (get-in export ["turns" 1 "council"])]
              (expect (= body (get expected "content")))
              (expect (str/ends-with? (get expected "note") ": Zebracanvas is ready."))
              (expect (= [expected expected expected]
                         [(get-in (state/stored-turn leader wake) ["council"])
                          (get-in (peek (state/fork-points leader)) ["council"])
                          (get-in search [0 "hits" 0 "council"])]))
              (expect (= [child] (mapv #(get % "session_id") (get export "agents"))))))
          (finally (ps/db-dispose-connection! db))))))

(defdescribe council-batch-reload-test
  (it "keeps each Council entry note when the transcript reloads"
      (let [db (ps/db-create-connection! :memory)]
        (try
          (with-redefs [lp/db-info (constantly db)]
            (let [leader (str (h/store-session! db {:channel :api}))
                  first-turn (str (ps/db-store-session-turn! db {:parent-session-id leader
                                                                  :user-request "Fix the parser"}))
                  child (spawn! db leader first-turn "Check the parser")
                  publish! (fn [text]
                             (:entry (ps/db-council-insert! db
                                       {:author_sid child :activation_id "child-turn"
                                        :content text :source "sdk" :title "Parser check" :created_at 1
                                        :idempotency_key text :fingerprint text}
                                       [] false)))
                  entry (publish! "The parser is ready.")
                  later (publish! "The tests passed.")
                  _ (ps/db-store-session-turn! db {:parent-session-id leader
                                                   :request-kind :council
                                                   :council-entry-id (:entry_id entry)
                                                   :council-later-entry-ids [(:entry_id later)]
                                                   :user-request "Read the Council input"})
                  council (get (peek (:turns (state/transcript-page leader {}))) "council")]
              (expect (str/ends-with? (get council "note" "") ": The parser is ready. (+1 more)"))
              (expect (= ["The parser is ready." "The tests passed."]
                         (mapv #(some-> (get % "note") (str/split #": " 2) last)
                               (get council "entries"))))))
          (finally (ps/db-dispose-connection! db))))))

;; A page with many request images held their bytes in the JSON, so the page parsed megabytes of
;; base64 before it drew anything.
(defdescribe
  request-image-test
  (it
    "puts the bytes of each request image in a chunk, and equal bytes in one chunk"
    (let [page
          (io/file (test-temp/temp-dir "transcript-export") transcript-export/page-name)

          image
          {"id" "a1" "filename" "shot.png" "media_type" "image/png" "base64" "iVBORw0K"}]

      (spit page template)
      (with-redefs [transcript-export/template-file
                    (constantly page)

                    transcript-export/export-data
                    (constantly {"session" {"id" "s1"}
                                 "turns" [{"turn_id" "t1" "attachments" [image]}
                                          {"turn_id" "t2" "attachments" [(assoc image "id" "a2")]}]
                                 "child_session_ids" []
                                 "attachments" {}})]

        (let [exported
              (transcript-export/html "s1")

              attachments
              (mapcat #(get % "attachments") (get (wire/parse-json (data-json exported)) "turns"))]

          (expect (= ["a1" "a2"] (mapv #(get % "id") attachments)))
          (expect (not-any? #(contains? % "base64") attachments))
          (expect (= 1 (count (into #{} (map #(get % "chunk")) attachments))))
          (expect (= "iVBORw0K" (chunk-text exported (get (first attachments) "chunk")))))))))

(defn- form
  "A form of a finished step with Activity rows of `signals` in `state`."
  [signals & {:keys [state error duration-ms] :or {state "succeeded"}}]
  (cond-> {"src" "print(1)"
           "activity" {"rows" (mapv (fn [signal]
                                      {"signal" signal "state" state "summary" signal})
                                    signals)}}
    error
    (assoc "error" error)

    duration-ms
    (assoc "duration_ms" duration-ms)))

;; User report: the Markdown export did not look like the session screen. Its digest rows must
;; say what the Compact mode rows of the web app say, word for word.
(defdescribe
  digest-summary-test
  (it "counts mutations before observations, verifications and external actions, in plurals"
      (expect (= "2 mutations · 1 observation · 1 verification · 1 external action"
                 (transcript-export/digest-summary [(form ["observation" "mutation" "external"])
                                                    (form ["verification" "mutation"])]))))
  (it "counts a row still running in a finished turn as failed after an error, else cancelled"
      (expect (= "1 observation · 1 failed"
                 (transcript-export/digest-summary
                   [(form ["observation"] :state "running" :error "boom")])))
      (expect (= "1 observation · 1 cancelled"
                 (transcript-export/digest-summary [(form ["observation"] :state "running")]))))
  (it "counts an error that no Activity row reports once"
      (expect (= "1 observation · 1 failed"
                 (transcript-export/digest-summary [(form ["observation"] :error "boom")])))
      (expect (= "1 observation · 1 failed"
                 (transcript-export/digest-summary
                   [(form ["observation"] :state "failed" :error "boom")]))))
  (it "adds the measured time, rounded as the page rounds it"
      (expect (= "1 mutation · 20.1s"
                 (transcript-export/digest-summary [(form ["mutation"] :duration-ms 20000)
                                                    (form [] :duration-ms 150)])))
      (expect (= "RAW EXECUTION · 1m 15s"
                 (transcript-export/digest-summary [{"duration_ms" 75500}])))))

(defn- summaries [markdown] (mapv second (re-seq #"<summary>▸ (.*?)</summary>" markdown)))

(defdescribe
  markdown-test
  (describe "the steps of a turn"
            (let [doc
                  {"session" {"id" "s1" "title" "Fix"}
                   "turns" [{"request" "Fix it"
                             "content" [{"type" "prose" "markdown" "Fixed."}]
                             "iterations"
                             [{"assistant_prose" "Reading." "forms" [(form ["observation"])]}
                              {"thinking" "Hmm." "forms" [(form ["observation"])]}
                              {"assistant_prose" "Editing." "forms" [(form ["mutation"])]}
                              {"assistant_prose" "Fixed." "forms" [(form ["verification"])]}]}]}

                  out
                  (transcript-export/markdown doc)]

              (it "fold under the note before them into one digest each, as Compact mode shows them"
                  (expect (= ["2 observations" "1 mutation · 1 verification"] (summaries out)))
                  (expect (str/includes? out "Reading.\n\n<details>")))
              (it "show a note that repeats the answer only once, as the answer"
                  (expect (= 1 (count (re-seq #"Fixed\." out)))))))
  (describe "a wake from a subagent of the session"
            ;; User report 2026-11-26: a leader turn that a child's Council entry started showed no
            ;; request, so it read as an answer to nothing.
            (it
              "shows its request as one line that names the subagent, as the session screen does"
              (let [doc
                    {"session" {"id" "s1"}
                     "turns" [{"request_kind" "council"
                               "council" {"content" "Subagent child — completed\nTask: # Goal"
                                          "note" "IMPLEMENT | Fix parser: linked [text](url)"}}
                              {"request_kind" "council"
                               "council" {"content" "Please read.\n\n**Second paragraph.**"}}]}

                    out
                    (transcript-export/markdown doc)]

                (expect (str/includes? out (str "## Council\n\nIMPLEMENT \\| Fix parser\\: linked "
                                                "\\[text\\]\\(url\\)\n\n")))
                (expect (str/includes? out "## Council\n\nPlease read.\n\n**Second paragraph.**"))
                (expect (not (str/includes? out "## You")))
                (expect (not (str/includes? out "# Goal")))))
            (it "shows each entry of a turn that took several, as its note or its text"
                (let [out (transcript-export/markdown
                            {"session" {"id" "s1"}
                             "turns" [{"request_kind" "council"
                                       "council" {"content" "Started."
                                                  "note" "VERIFY | #2: Started. (+2 more)"
                                                  "entries" [{"content" "Started." "note" "VERIFY | #2: Started."}
                                                             {"content" "Subagent fix — completed\nTask: # Goal"
                                                              "note" "IMPLEMENT | Fix parser: completed"}
                                                             {"content" "Peer text."}]}}]})]
                  (expect (str/includes? out (str "## Council\n\nVERIFY \\| \\#2\\: Started\\.\n\n"
                                                  "IMPLEMENT \\| Fix parser\\: completed\n\nPeer text.\n\n")))
                  (expect (not (str/includes? out "# Goal")))
                  (expect (not (str/includes? out "(+2 more)")))))))

(defn- metric
  "The value of the row `label` in the Metrics table of `markdown`."
  [markdown label]
  (second (re-find (re-pattern (str "(?m)^\\| " label " \\| (.*?) \\|$")) markdown)))

;; User report: the export must show the session metrics of the web panel on top: tokens, cost,
;; turns and tool failures, in the words and number formats of that panel.
(defdescribe
  metrics-markdown-test
  (it "writes the totals with the formats of the metrics panel"
      (let [out (transcript-export/markdown {"session" {"id" "s1" "model_pref" {"model" "pinned"}}
                                             "usage" {"input_tokens" 2089615
                                                      "output_tokens" 85000
                                                      "cost_usd" 4.2
                                                      "turn_count" 3
                                                      ;; JavaScript `toFixed(1)` of 8.45 is "8.4".
                                                      "iteration_count" 8450
                                                      "tool_call_count" 41
                                                      "tool_failure_count" 2
                                                      "cache_read_share_percent" 61
                                                      "duration_ms" 5400000}
                                             "turns" []})]
        (expect (str/includes? out "<details>\n<summary>Metrics</summary>\n\n| Metric | Value |"))
        (expect (= ["2.1M" "85k" "$4.20" "3" "8.4k" "41" "2" "61%" "—" "pinned" "1.5h"]
                   (mapv #(metric out %)
                         ["Total input" "Total output" "Cost" "Turns" "Calls" "Tools"
                          "Tool failures" "Cached input" "Reuse coverage" "Model" "Active"])))))
  (it "adds the subagent rows and the total cost when the session has subagents"
      (let [out (transcript-export/markdown
                  {"session" {"id" "s1"}
                   "usage" {"cost_usd" 0.004
                            "total_cost_usd" 1250.4
                            "model" "ran"
                            "subagents" {"agent_count" 2 "active_count" 1 "cost_usd" 1250.396}}
                   "turns" []})]
        (expect (= ["<$0.01" "2 · 1 active" "$1,250" "$1,250" "ran"]
                   (mapv #(metric out %)
                         ["Session cost" "Subagents" "Subagent cost" "Total cost" "Model"]))))))

;; User report: the export counts tool failures, so it must also list them, closed like Metrics.
;; The list names the same calls that `tool_failure_count` counts: a tool call with an error.
(defdescribe
  failed-tools-markdown-test
  (it "lists each failed tool call under a closed Failed tools section"
      (let [out (transcript-export/markdown
                  {"session" {"id" "s1"}
                   "turns" [{"iterations" [{"forms" [{"tool_name" "python_execution"
                                                      "scope" "t1/i2"
                                                      "src" "raw()"
                                                      "display_code" "patch(path, edits)\n"
                                                      "error" {"message"
                                                               "\npatch | refused\nedit 3/3"}}
                                                     {"tool_name" "python_execution" "stdout" "ok"}
                                                     {"scope" "t1/i3" "error" "no tool"}]}]}
                            {"iterations" [{"forms" [{"tool_name" "python_execution"
                                                      "src" "sleep(9)"
                                                      "error" "timed out"}]}]}]})]
        (expect (str/includes?
                  out
                  (str "<details>\n<summary>Failed tools (2)</summary>\n\n"
                       "**t1/i2** · patch | refused\n\n```python\npatch(path, edits)\n```\n\n"
                       "**t2** · timed out\n\n```python\nsleep(9)\n```\n\n</details>"))))))
