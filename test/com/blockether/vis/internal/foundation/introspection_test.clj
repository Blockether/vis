(ns com.blockether.vis.internal.foundation.introspection-test
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.activity :as activity-contract]
            [com.blockether.vis.internal.activity.core :as activity]
            [com.blockether.vis.internal.config.toggles :as toggles]
            [com.blockether.vis.internal.foundation.introspection :as introspection]
            [com.blockether.vis.internal.foundation.transcript :as transcript]
            [com.blockether.vis.internal.loop.environment :as loop-env]
            [com.blockether.vis.internal.loop.transcript :as loop-transcript]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.python.env :as env-python]
            [com.blockether.vis.internal.persistance.sqlite.test-helpers :as h]
            [com.blockether.vis.internal.persistance.core :as persistance]
            [com.blockether.vis.internal.context.prompt]
            [com.blockether.vis.internal.foundation.core :as foundation]
            [com.blockether.vis.internal.session.goals :as goals]
            [com.blockether.vis.internal.gateway.resources :as resources]
            [com.blockether.vis.test-python-context :as tpc]
            [com.blockether.vis.internal.gateway.journal :as journal]
            [com.blockether.vis.internal.gateway.diagnostics :as gateway-diagnostics]
            [com.blockether.vis.internal.paths :as paths]
            [lazytest.core :refer [around-each defdescribe expect it set-ns-context!]])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

;; Direct session reads need the registration normally supplied by the manifest.
(set-ns-context! [(around-each [f]
                               (let [registered? (some #(= "foundation-core" (:ext/name %))
                                                       (extension/registered-extensions))]
                                 (when-not registered? (foundation/register!))
                                 (try (f)
                                      (finally (when-not registered?
                                                 (extension/deregister-extension!
                                                   "foundation-core"))))))])

(defdescribe
  patch-diagnosis-contract-test
  (let
    [classify
     @#'introspection/classify-expression-failure

     changed-refusal
     (str
       "patch refused at edit 2 of 5 — nothing was written.\n"
       "  src/app.py: lines 120..122 of @3f9a1c2b changed since that read. The file is now @7a0b11c4.\n"
       "  cat(\"src/app.py\", 117, 125)")

     unknown-refusal
     (str "patch refused — nothing was written.\n"
          "  src/app.py: version @3f9a1c2b is not known here. The file is now @7a0b11c4.\n"
          "  cat(\"src/app.py\", 1, 8)")

     overlap-refusal
     (str "patch refused — edits 1 and 2 overlap; nothing was written.\n"
          "  src/app.py: lines 10..14 and 12..18.")

     unshown-refusal
     (str "patch refused at edit 1 of 1 — nothing was written.\n"
          "  src/app.py: no cat, grep or patch result showed lines 40..42 of @3f9a1c2b. "
          "The file is now @3f9a1c2b.\n" "  cat(\"src/app.py\", 37, 45)")

     shape-refusal
     (str "patch refused — nothing was written.\n" "  src/app.py: edit 1/2 missing `new`.")]

    (it "classifies changed lines and an unusable version apart"
        (expect (= :patch-lines-changed (classify changed-refusal)))
        (expect (= :patch-version-invalid (classify unknown-refusal))))
    (it "classifies lines that the named version never showed"
        (expect (= :patch-lines-not-shown (classify unshown-refusal))))
    ;; https://github.com/Blockether/vis/issues/265 - every refusal shares the
    ;; `patch refused` head, so the cause line under it picks the advice.
    (it "separates overlapping edits and unusable edit shapes from changed lines"
        (expect (= :patch-overlapping-edits (classify overlap-refusal)))
        (expect (= :patch-invalid-edit (classify shape-refusal))))))

(defdescribe scoped-session-read-test
  (it "pages saved stdout without loading it into the index"
      (let [db (persistance/db-create-connection! :memory)]
        (try
          (let [sid (h/store-session! db {:channel :tui :title "Large output"})
                turn (persistance/db-store-session-turn!
                       db {:parent-session-id sid :user-request "Read output" :status :running})
                stdout (str "a😀bc" (apply str (repeat 120000 "x")))
                _ (h/store-iteration! db {:session-turn-id turn :code "print(text)"
                                          :forms [{:src "print(text)" :stdout stdout}]})
                env {:session-id sid :db-info db}
                index (:result (introspection/read-session env))
                scoped (:result (introspection/read-session
                                  env {"view" "blocks" "turn" 1 "iteration" 1 "block" 1
                                       "offset" 1 "limit" 2}))
                block (get-in scoped ["transcript" "turns" 0 "iterations" 0 "blocks" 0])]
            (expect (< (alength (.getBytes ^String (pr-str index) "UTF-8")) 2048))
            (expect (= "Read output" (get-in index ["turns" 0 "request_preview"])))
            (expect (= "😀b" (get block "stdout")))
            (expect (= 3 (get block "stdout_next_offset"))))
          (finally (persistance/db-dispose-connection! db)))))
  (it "continues the index after the last ID without repeating rows"
      (let [db (persistance/db-create-connection! :memory)]
        (try
          (dotimes [n 3] (h/store-session! db {:channel :tui :title (str "Page " n)}))
          (let [env {:db-info db}
                all (:result (introspection/list-sessions env))
                page (:result (introspection/list-sessions env {"limit" 2}))
                next-page (:result (introspection/list-sessions
                                     env {"limit" 2 "cursor" (str (get (peek page) "id"))}))
                invalid (try (introspection/list-sessions env {"cursor" "missing"})
                             (catch clojure.lang.ExceptionInfo e (ex-message e)))]
            (expect (= 2 (count page)))
            (expect (= all (into page next-page)))
            (expect (and (string? invalid) (str/includes? invalid "cursor"))))
          (finally (persistance/db-dispose-connection! db))))))

(def ^:private session-read-fixture
  (json/read-json (slurp (io/resource "vis-contract/fixtures/session-read.json"))))

(defdescribe session-turn-drill-down-test
  (it "finds the saved answer and lists the steps of one turn"
      (let [db (persistance/db-create-connection! :memory)]
        (try
          (let [sid (h/store-session! db {:channel :tui :title "Release review"})
                tid (persistance/db-store-session-turn!
                      db {:parent-session-id sid :user-request "Check the release." :status :running})
                _ (h/store-iteration! db {:session-turn-id tid :code "print('check')"
                                          :forms [{:src "print('check')" :stdout "check"}]})
                _ (persistance/db-update-session-turn!
                    db tid {:status :done :content [{"type" "prose" "markdown" "Approved after review."}]})
                env {:db-info db :session-id sid}
                index (:result (introspection/read-session env))
                data (:result (introspection/read-session env {"turn" 1 "offset" 9 "limit" 12}))
                turn (get data "turn")
                whole (get (:result (introspection/read-session env {"turn" 1})) "turn")
                expected (get session-read-fixture "turn")]
            (expect (= (get expected "answer") (get-in index ["turns" 0 "answer_preview"])))
            (expect (= expected (select-keys whole (keys expected))))
            (expect (= "Check the release." (get turn "user_request")))
            (expect (= "after review" (get turn "answer")))
            (expect (= 22 (get turn "answer_chars")))
            (expect (= 21 (get turn "answer_next_offset")))
            (expect (= 1 (get-in turn ["iterations" 0 "block_count"])))
            ;; A view of one turn names that turn; the index gives it in `turn`.
            (expect (= 1 (get (:result (introspection/read-session env {"view" "events" "turn" 1}))
                              "selected_turn")))
            (expect (not (contains? data "selected_turn")))
            ;; A false selector is an error, not the index.
            (expect (= "turn must be a positive integer."
                       (get (:result (introspection/read-session env {"turn" false})) "error"))))
          (finally (persistance/db-dispose-connection! db)))))
  (it "finds one line of a long answer by its words, with the turn and the offset"
      ;; #520: a child read the turn list, the turn and then all 17,080 characters of the answer
      ;; to find one sentence.
      (let [db (persistance/db-create-connection! :memory)]
        (try
          (let [sid (h/store-session! db {:channel :tui :title "Release review"})
                minute #(str "Release board minute " % ": no objection.")
                fact "The release board approved the transfer value: VIOLET-9231-ORBIT."
                answer (str/join "\n" (concat (map minute (range 90)) [fact] (map minute (range 90 180))))
                tid (persistance/db-store-session-turn!
                      db {:parent-session-id sid :status :running
                          :user-request "Which transfer value did the release board approve?"})
                _ (h/store-iteration! db {:session-turn-id tid :code "print(board)"
                                          :forms [{:src "print(board)"
                                                   :stdout "freight 7\nvalue of freight: 12 crates\n"}]})
                _ (persistance/db-update-session-turn!
                    db tid {:status :done :content [{"type" "prose" "markdown" answer}]})
                read #(:result (introspection/read-session {:db-info db} sid %))
                found (read {"search" "Transfer value APPROVED"})
                expected (get session-read-fixture "search")
                offset (get-in found ["matches" 0 "offset"])
                bindings (extension/builtin-sandbox-bindings (constantly {:session-id sid :db-info db}))]
            (expect (= expected (select-keys found (keys expected))))
            ;; The offset of a match reads the answer from that line.
            (expect (str/starts-with? (get-in (read {"turn" 1 "offset" offset}) ["turn" "answer"]) fact))
            ;; No line has every word: the lines with the most words match.
            (let [most (read {"search" "transfer value orbit crates"})]
              (expect (= [3 [fact]] [(get-in most ["search" "matched_words"])
                                     (mapv #(get % "text") (get most "matches"))])))
            (expect (= [{"turn" 1 "iteration" 1 "block" 1 "part" "stdout" "offset" 10
                         "text" "value of freight: 12 crates"}]
                       (get (read {"view" "blocks" "search" "freight crates"}) "matches")))
            (expect (= "search must have at least one word." (get (read {"search" " "}) "error")))
            (tpc/with-own [ctx bindings nil {:session-id sid}]
              (let [result (env-python/run-python-block
                             ctx "print(await read_session(search='transfer value approved'))")]
                (expect (nil? (:error result)))
                (expect (str/includes? (:stdout result)
                                       (str "t1 answer @" offset ": \"" fact "\""))))))
          (finally (persistance/db-dispose-connection! db)))))
  (it "reads a large block in one call and reports that no slice remains"
      (let [db (persistance/db-create-connection! :memory)]
        (try
          (let [sid (h/store-session! db {:channel :tui :title "Large output"})
                tid (persistance/db-store-session-turn!
                      db {:parent-session-id sid :user-request "Read output" :status :running})
                stdout (str (.repeat "x" 7005102) "last line")
                _ (h/store-iteration! db {:session-turn-id tid :code "print(text)"
                                          :forms [{:src "print(text)" :stdout stdout}]})
                read-block (fn [options]
                             (get-in (:result (introspection/read-session {:db-info db} sid options))
                                     ["transcript" "turns" 0 "iterations" 0 "blocks" 0]))
                scope {"view" "blocks" "turn" 1 "iteration" 1 "block" 1}
                first-slice (read-block scope)
                whole (read-block (assoc scope "limit" (count stdout)))
                bindings (extension/builtin-sandbox-bindings (constantly {:session-id sid :db-info db}))]
            (tpc/with-own [ctx bindings nil {:session-id sid}]
              (let [result (env-python/run-python-block
                             ctx
                             (str "r = await read_session(view='blocks', turn=1, iteration=1, block=1, limit=7005111)\n"
                                  "b = r['transcript']['turns'][0]['iterations'][0]['blocks'][0]\n"
                                  "assert b['stdout_next_offset'] is None\n"
                                  "print(len(b['stdout']), b['stdout'][-9:])"))]
                (expect (nil? (:error result)))
                (expect (= "7005111 last line\n" (:stdout result)))))
            (expect (= (count stdout) (get first-slice "stdout_chars")))
            (expect (= (count stdout) (count (get whole "stdout"))))
            (expect (str/ends-with? (get whole "stdout") "last line"))
            (let [expected (get session-read-fixture "stdout")]
              (expect (= expected (select-keys whole (keys expected))))))
          (finally (persistance/db-dispose-connection! db))))))

(defdescribe replayed-stdout-address-test
  (it "recovers the full output of the second replayed block in one read"
      (let [body (.repeat "saved output " 10000)
            forms [{:scope "t2/i3/f1" :svar/tool-call-id "one" :stdout "First"}
                   {:scope "t2/i3/f2" :svar/tool-call-id "two" :stdout body}]
            calls [{:id "one"} {:id "two"}]
            message (with-redefs [toggles/enabled? #(= "introspection" %)]
                      (#'loop-transcript/iteration-results-message
                        {:forms-vec forms :tool-calls calls :llm-model "glm-5.3"}))
            replayed (get-in message [:content 1 :content])]
        (expect (str/includes? replayed (str "turn=2, iteration=3, block=2, limit=" (count body)))))))

(defdescribe session-scoped-views-test
  (it "shows the verdict of a child verifier in either leader view"
      (let [db (persistance/db-create-connection! :memory)]
        (try
          (let [sid (h/store-session! db {:channel :tui :title "Release review"})
                tid (persistance/db-store-session-turn!
                      db {:parent-session-id sid :user-request "Check the release." :status :running})
                child (str (h/fork-session-at-turn!
                             db sid {:through-turn-id tid
                                     :agent {:parent_id (str sid) :leader_id (str sid) :team_id (str tid)
                                             :task "Check the release" :title "Check release"
                                             :role "verify" :iteration_budget 4 :spawn_key (str tid)
                                             :spawn_fingerprint "fixture" :checkpoint []}}))
                _ (persistance/db-agent-update! db child {:status "completed" :outcome "failed"
                                                          :result "The checks failed."})
                env {:db-info db :session-id sid}
                expected (assoc (get session-read-fixture "child") "session_id" child)
                bindings (extension/builtin-sandbox-bindings (constantly env))]
            (doseq [view ["index" "council"]]
              (expect (= [expected] (get (:result (introspection/read-session env {"view" view}))
                                         "children"))))
            (tpc/with-own [ctx bindings nil {:session-id sid}]
              (let [printed (env-python/run-python-block ctx "print(await read_session(view='council'))")]
                (expect (nil? (:error printed)))
                (expect (str/includes? (:stdout printed) "a1 verify: completed (failed)")))))
          (finally (persistance/db-dispose-connection! db)))))
  (it "does not return other turns or silently ignore a selector"
      (let [db (persistance/db-create-connection! :memory)]
        (try
          (let [sid (h/store-session! db {:channel :tui :title "Release review"})
                ids (mapv (fn [n]
                            (let [tid (persistance/db-store-session-turn!
                                        db {:parent-session-id sid :user-request (str "Check " n)
                                            :status :running})]
                              (h/store-iteration! db {:session-turn-id tid :code "print('check')"
                                                     :forms [{:src "print('check')" :error "Check failed"}]})
                              (persistance/db-update-session-turn! db tid {:status :done})
                              tid))
                          [1 2])
                read-view (fn [view & [opts]]
                            (:result (introspection/read-session {:db-info db} sid
                                       (merge {"view" view "turn" 2} opts))))]
            (expect (= [2] (mapv #(get % "position") (get-in (read-view "usage") ["usage" "turns"]))))
            (expect (= [(str (last ids))] (mapv #(str (get % "turn_id"))
                                           (get-in (read-view "diagnosis") ["diagnosis" "failures"]))))
            (expect (= [2] (mapv #(get % "position") (get-in (read-view "full") ["transcript" "turns"]))))
            (expect (str/includes? (get (read-view "events" {"iteration" 1}) "error") "iteration"))
            (expect (not (contains? (get-in (read-view "blocks" {"iteration" 1})
                                            ["transcript" "turns" 0]) "tokens"))))
          (finally (persistance/db-dispose-connection! db))))))

(defdescribe session-event-window-test
  (it "returns retained Task facts and detects a sequence gap"
      (let [db (persistance/db-create-connection! :memory)
            root (.toFile (Files/createTempDirectory "session-events" (make-array FileAttribute 0)))
            sid (h/store-session! db {:channel :tui :title "Task journal"})
            _ (persistance/db-store-session-turn! db {:parent-session-id sid :user-request "Check"})
            _ (persistance/db-store-session-turn! db {:parent-session-id sid :user-request "Later"})
            file (io/file root "gateway" "events" (str sid ".ndjson"))
            row (fn [n type]
                  (json/write-json-str
                    {"type" type "seq" n "ts" 42 "session_id" (str sid)
                     "task" {"id" "task-1" "kind" "shell" "name" "Check"
                              "state" (if (= type "task.started") "running" "cancelled")
                              "started_at" 40 "detached" true "view_ids" [] "session_id" (str sid)
                              "origin" {"turn" 1 "iteration" 2}
                              "cancel_reason" "user"}}))]
        (try
          (io/make-parents file)
          (spit file (str (row 1 "task.started") "\n" (row 3 "task.ended") "\n"))
          (with-redefs [paths/vis-home (constantly (str root))]
            (let [data (:result (introspection/read-session
                                  {:db-info db :session-id sid} {"view" "events" "turn" 1 "offset" 1 "limit" 1}))
                  other (:result (introspection/read-session
                                   {:db-info db :session-id sid} {"view" "events" "turn" 2}))]
              (expect (= {"first_retained_seq" 1 "last_retained_seq" 3 "is_complete" false}
                         (get data "coverage")))
              (expect (= {"type" "task.ended" "seq" 3 "ts" 42 "session_id" (str sid)
                          "id" "task-1" "kind" "shell" "name" "Check" "state" "cancelled"
                          "cancel_reason" "user" "detached" true "started_at" 40
                          "turn" 1 "iteration" 2}
                         (first (get data "events"))))
              (expect (empty? (get other "events")))
              (let [expected (get session-read-fixture "last_page")]
                (expect (= expected (select-keys other (keys expected)))))))
          (finally
            (doseq [^java.io.File entry (reverse (file-seq root))] (.delete entry))
            (persistance/db-dispose-connection! db))))))

(defdescribe introspection-public-surface-test
             (it "defaults read_session to the current session when no id is passed"
                 (let [inspect-data
                       @#'introspection/foundation-inspect-data

                       data
                       (inspect-data {:session-id "current-session" :db-info nil} nil)]

                   (expect (= "current-session" (:session-id data)))
                   (expect (= [] (:turns data))))))

(defdescribe
  session-usage-ledger-test
  (it
    "returns compact per-turn, per-iteration, per-tool usage, and bounded tool errors in one read"
    (let [s (persistance/db-create-connection! :memory)]
      (try
        (let [sid (h/store-session! s {:channel :tui :title "Usage fixture" :model "gpt-4o"})
              turn (persistance/db-store-session-turn!
                     s
                     {:parent-session-id sid :user-request "measure" :status :running})
              _
              (h/store-iteration!
                s
                {:session-turn-id turn
                 :code "(cat \"fixture\")"
                 :forms
                 [{:vis/tool-name "cat" :success? false :error {:message "fixture is unavailable"}}]
                 :tokens {"input" 100 "output" 20 "reasoning" 3 "cached" 30}
                 :cache-created-tokens 40
                 :cost-usd 0.0042
                 :llm-routing {:selected {:provider :anthropic :model "claude-5"}
                               :actual {:provider :openai :model "gpt-5"}
                               :fallback? true
                               :trace [{:event/type :llm.routing/provider-retry
                                        :status 503
                                        :reason :rate-limit
                                        :attempt 1
                                        :delay-ms 25}
                                       {:event/type :llm.routing/provider-fallback :status 503}]}})
              _ (h/store-iteration! s
                                    {:session-turn-id turn
                                     :code "(py3 \"fixture\")"
                                     :forms [{:vis/tool-name "cat" :success? true}
                                             {:vis/tool-name "py3" :timeout? true}]
                                     :tokens {"input" 80 "output" 10 "reasoning" 2 "cached" 20}
                                     :cache-created-tokens 10
                                     :cost-usd 0.0021
                                     :llm-routing {:selected {:provider :openai :model "gpt-5"}
                                                   :actual {:provider :openai :model "gpt-5"}}})
              _ (persistance/db-update-session-turn! s turn {:status :done})
              _ (persistance/db-create-extension-aggregate!
                  s
                  {:extension-id "vis"
                   :aggregate-key "manual-switch-fixture"
                   :kind :session-model-switch
                   :session-soul-id sid
                   :content {:from {:provider "anthropic" :model "claude-5"}
                             :to {:provider "openai" :model "gpt-5"}
                             :source :tui}})
              inspect @#'introspection/foundation-inspect
              ledger (get (:result (inspect {:session-id sid :db-info s} sid {"view" "usage"})) "usage")
              missing-ledger (get (:result (inspect {:session-id "missing" :db-info s} "missing" {"view" "usage"}))
                                  "usage")
              ;; A valid current session must not answer for an unknown explicit target.
              foreign-ledger (get (:result (inspect {:session-id sid :db-info s} "missing" {"view" "usage"}))
                                  "usage")
              turn-row (first (get ledger "turns"))
              iteration-row (first (get turn-row "iterations"))
              cat-row (first (filter #(= "cat" (get % "tool")) (get ledger "tools")))
              python-row (first (filter #(= "py3" (get % "tool"))
                                        (get ledger "tools")))
              errors (get ledger "tool_errors")
              routing (get ledger "routing")
              selected (get routing "selected")
              actual (get routing "actual")
              transition (first (get routing "transitions"))
              manual-switch (first (get routing "manual_switches"))]

          (expect (= "session_usage" (get ledger "scope")))
          (expect (= 1 (get-in ledger ["totals" "turns"])))
          (expect (= 2 (get-in ledger ["totals" "iterations"])))
          (expect (= 180 (get-in ledger ["totals" "tokens" "input"])))
          (expect (= 50 (get-in ledger ["totals" "tokens" "cached"])))
          (expect (= 130 (get-in ledger ["totals" "tokens" "uncached"])))
          (expect (= 50 (get-in ledger ["totals" "tokens" "cache_created"])))
          (expect (= 30 (get-in ledger ["totals" "tokens" "output"])))
          (expect (= 5 (get-in ledger ["totals" "tokens" "reasoning"])))
          (expect (< (Math/abs (- 0.0063 (double (get-in ledger ["totals" "cost_usd"])))) 1.0E-9))
          (expect (= 3 (get-in ledger ["totals" "tool_calls"])))
          (expect (= 2 (get-in ledger ["totals" "tool_errors"])))
          (expect (= {"done" 1 "error" 1 "timeout" 1} (get-in ledger ["totals" "tool_outcomes"])))
          ;; Routing reports selected-versus-actual service, fallback/retry detail,
          ;; and durable manual picker history without prompts or provider payloads.
          (expect (= 1 (get routing "fallbacks")))
          (expect (= 1 (get routing "retries")))
          (expect (= 2 (count (get routing "events"))))
          (expect (= "llm.routing_provider_retry" (get-in routing ["events" 0 "type"])))
          (expect (= 25 (get-in routing ["events" 0 "delay_ms"])))
          (expect (= 2 (get-in actual [0 "iterations"])))
          (expect (= "openai" (get-in actual [0 "provider"])))
          (expect (= 1 (get-in selected [0 "iterations"])))
          (expect (= {"provider" "anthropic" "model" "claude-5"} (get transition "from")))
          (expect (= {"provider" "openai" "model" "gpt-5"} (get transition "to")))
          (expect (= 1 (get transition "count")))
          (expect (= "tui" (get manual-switch "source")))
          (expect (integer? (get manual-switch "at_ms")))
          ;; Turn totals make per-turn comparisons one read; they must equal the only turn.
          (expect (= 2 (get turn-row "iteration_count")))
          (expect (= 180 (get-in turn-row ["tokens" "input"])))
          (expect (= 50 (get-in turn-row ["tokens" "cached"])))
          (expect (= 130 (get-in turn-row ["tokens" "uncached"])))
          (expect (< (Math/abs (- 0.0063 (double (get turn-row "cost_usd")))) 1.0E-9))
          (expect (= 3 (get turn-row "tool_calls")))
          (expect (= 2 (get turn-row "tool_errors")))
          ;; Per-iteration data retains usage and outcome counts, but never raw errors.
          (expect (= 1 (get iteration-row "tool_call_count")))
          (expect (= 1 (get iteration-row "tool_error_count")))
          (expect (= {"done" 0 "error" 1 "timeout" 0} (get iteration-row "tool_outcomes")))
          (expect (not (contains? iteration-row "tool_call_statuses")))
          ;; Tool rows overlap by iteration: cat receives both costs, python only its own.
          (expect (= 2 (get cat-row "calls")))
          (expect (= 1 (get cat-row "errors")))
          (expect (= {"done" 1 "error" 1 "timeout" 0} (get cat-row "outcomes")))
          (expect (= 2 (get cat-row "iterations")))
          (expect (< (Math/abs (- 0.0063 (double (get cat-row "cost_usd")))) 1.0E-9))
          (expect (= 1 (get python-row "calls")))
          (expect (= 1 (get python-row "errors")))
          (expect (= {"done" 0 "error" 0 "timeout" 1} (get python-row "outcomes")))
          (expect (= 1 (get python-row "iterations")))
          (expect (= 80 (get-in python-row ["tokens" "input"])))
          (expect (= 0.0021 (get python-row "cost_usd")))
          ;; Errors are bounded, positioned, and message-only: no call code or result leaks.
          (expect (= 2 (count errors)))
          (expect (= {"tool" "cat"
                      "turn" 1
                      "iteration" 1
                      "form" 1
                      "status" "error"
                      "message" "fixture is unavailable"}
                     (first errors)))
          (expect (= "timeout" (get (second errors) "status")))
          (expect (= "Tool execution timed out" (get (second errors) "message")))
          (expect (false? (get ledger "tool_errors_truncated")))
          ;; Unknown sessions are a safe, zero-valued ledger rather than an exception.
          (expect (nil? (get missing-ledger "session")))
          (expect (= {"iterations" 0
                      "tokens"
                      {"input" 0 "cached" 0 "uncached" 0 "cache_created" 0 "output" 0 "reasoning" 0}
                      "cost_usd" 0.0
                      "tool_calls" 0
                      "tool_errors" 0
                      "tool_outcomes" {"done" 0 "error" 0 "timeout" 0}
                      "turns" 0}
                     (get missing-ledger "totals")))
          (expect (= [] (get missing-ledger "turns")))
          (expect (= [] (get missing-ledger "tools")))
          (expect (= [] (get missing-ledger "tool_errors")))
          (expect (false? (get missing-ledger "tool_errors_truncated")))
          (expect (= "missing" (get foreign-ledger "session_id")))
          (expect (= 0 (get-in foreign-ledger ["totals" "tokens" "input"])))
          (expect (= [] (get foreign-ledger "turns"))))
        (finally (persistance/db-dispose-connection! s))))))

(defdescribe session-usage-tool-error-cap-test
             (it "bounds error samples while reporting their truncation"
                 (let [summarize
                       @#'introspection/usage-tool-errors

                       result
                       (summarize [{:tool-call-statuses (mapv (fn [index]
                                                                {:tool "cat"
                                                                 :turn 1
                                                                 :iteration 1
                                                                 :form index
                                                                 :status :error
                                                                 :error {:message "excess error"}})
                                                              (range 21))}])]

                   (expect (= 20 (count (:tool-errors result))))
                   (expect (:tool-errors-truncated? result))
                   (expect (= "excess error" (get-in result [:tool-errors 0 :message]))))))

(defdescribe read-session-envelope-test
             (it "returns one canonical envelope with the compact usage ledger embedded"
                 (let [inspect
                       @#'introspection/foundation-inspect

                       result
                       (inspect {:session-id nil :db-info nil} {"view" "usage"})

                       data
                       (:result result)]

                   (expect (extension/tool-result? result))
                   ;; Envelope key stays keyword — internal, unwrapped before the boundary.
                   (expect (= :read-session (:symbol result)))
                   (expect (map? data))
                   (expect (contains? data "usage"))
                   (expect (map? (get data "usage"))))))

(defdescribe
  read-session-python-boundary-test
  ;; Regression, td-ba1627: awaiting `read_session()` inside `py3`
  ;; never resolved, so the following shell call was never reached.
  (it "prints the final answer of turn 2 without the history"
      (let [db (persistance/db-create-connection! :memory)]
        (try
          (let [sid (h/store-session! db {:channel :tui :title "Release review"})
                _ (persistance/db-store-session-turn!
                    db {:parent-session-id sid :user-request "Initial review" :status :done})
                turn (persistance/db-store-session-turn!
                       db {:parent-session-id sid :user-request "Check the release." :status :running})
                _ (persistance/db-update-session-turn! db turn
                    {:status :done :content [{"type" "text" "text" "approved-after-recheck"}]})
                env {:db-info db :session-id sid}
                bindings (extension/builtin-sandbox-bindings (constantly env))]
            (tpc/with-own [ctx bindings nil {:session-id sid}]
              (let [data (env-python/run-python-block ctx (str "print(await read_session('" sid "', turn=2))"))]
                (expect (nil? (:error data)))
                (expect (str/includes? (:stdout data) "Answer: approved-after-recheck"))
                (expect (< (count (:stdout data)) 1000)))))
          (finally (persistance/db-dispose-connection! db)))))
  (it "prints 20 answer previews without printing their full text"
      (let [db (persistance/db-create-connection! :memory)]
        (try
          (let [sid (h/store-session! db {:channel :tui :title "Review history"})
                text (.repeat "漢字" 100)
                _ (dotimes [n 20]
                    (let [turn (persistance/db-store-session-turn!
                                 db {:parent-session-id sid :user-request (str "Request " n " " text)
                                     :status :running})]
                      (persistance/db-update-session-turn! db turn
                        {:status :done :content [{"type" "prose" "markdown" (str "Answer " n " " text)}]})))
                bindings (extension/builtin-sandbox-bindings (constantly {:db-info db :session-id sid}))]
            (tpc/with-own [ctx bindings nil {:session-id sid}]
              (let [data (env-python/run-python-block ctx "print(await read_session(limit=20))")
                    stdout (:stdout data)]
                (expect (nil? (:error data)))
                (expect (= 20 (count (re-seq #"(?m)^t[0-9]+ .*Request .*Answer " stdout))))
                (expect (< (alength (.getBytes ^String stdout "UTF-8")) 2500)))))
          (finally (persistance/db-dispose-connection! db)))))
  (it "settles read_session before running the next host call"
      (let [s (persistance/db-create-connection! :memory)]
        (try (let [sid (h/store-session! s {:channel :tui :title "Await fixture"})
                   env {:session-id sid :db-info s}
                   bindings (extension/builtin-sandbox-bindings (constantly env))
                   {:keys [python-context]} (tpc/new-context bindings nil {:session-id sid})
                   events (atom [])
                   result (binding [extension/*tool-event-sink* #(swap! events conj %)]
                            (env-python/run-python-block
                              python-context
                              (str "s = await read_session()\n"
                                   "sid = s.get('session', {}).get('id') or s.get('id')\n"
                                   "print('sid:', sid)\n"
                                   "sh = await shell('cd " (System/getProperty "user.dir")
                                   " && git branch --show-current')\n"
                                   "print((await sh)['out'])")))]

               (try (expect (nil? (:error result)))
                    (expect (str/includes? (:stdout result) (str "sid: " sid)))
                    (expect (= [:read-session :read-session :shell :shell]
                               (mapv :operation @events)))
                    (expect (= [:start :terminal :start :terminal]
                               (mapv :phase @events)))
                    (finally (resources/stop-all! (str sid))
                             (env-python/dispose-python-context! python-context))))
             (finally (persistance/db-dispose-connection! s))))))

(defdescribe
  read-session-activity-boundary-test
  ;; Regression #230: the real observed read must preserve numeric usage and
  ;; complete evidence without expanding or duplicating it in the overview.
  (it
    "projects a stored multi-turn Python read into compact Activity sections"
    (let [s (persistance/db-create-connection! :memory)]
      (try
        (let [sid (h/store-session! s {:channel :tui :title "Read session integration"})
              request (str "Review requirements.\n"
                           (apply str (repeat 30 "Retain this requirement.\n"))
                           "Complete request marker.")
              message (str "Fixture exception\n"
                           (apply str (repeat 20 "Traceback evidence\n"))
                           "Complete failure marker.")
              code "raise ValueError('fixture')"
              turns (mapv (fn [prompt]
                            (persistance/db-store-session-turn!
                              s
                              {:parent-session-id sid :user-request prompt :status :running}))
                          ["Inspect the session." request "Verify the result."])
              _ (doseq [[n turn] (map-indexed vector turns)]
                  (h/store-iteration!
                    s
                    {:session-turn-id turn
                     :code (if (= n 1) code "print('raw transcript marker')")
                     :forms [(cond-> {:src (if (= n 1) code "print('raw transcript marker')")
                                      :vis/tool-name "py3"}
                               (= n 1)
                               (assoc :error {:message message})

                               (not= n 1)
                               (assoc :stdout "raw transcript marker\n"))]
                     :tokens {"input" 1200 "cached" 700 "output" 90 "reasoning" 12}
                     :cache-created-tokens 100
                     :cost-usd 0.025})
                  (persistance/db-update-session-turn!
                    s
                    turn
                    {:status (if (= n 1) :error :done)
                     :tokens
                     {"input" 1200 "cached" 700 "cache_created" 100 "output" 90 "reasoning" 12}
                     :cost {"total_cost" 0.025}}))
              env {:session-id sid :db-info s}
              bindings (extension/builtin-sandbox-bindings (constantly env))
              {:keys [python-context]} (tpc/new-context bindings)
              events (atom [])]

          (try
            (let [result (binding [extension/*tool-event-sink* #(swap! events conj %)]
                           (env-python/run-python-block
                             python-context
                             (str
                               "s = await read_session(view=\"full\")\n"
                               "assert s['current_turn']['cost'] == {'input_tokens': 1200, "
                               "'input_cache_read_tokens': 700, 'input_cache_write_tokens': 100, "
                               "'input_regular_tokens': 400, 'output_tokens': 90, "
                               "'output_reasoning_tokens': 12, 'total_cost': 0.025}\n"
                               "assert s['usage']['totals']['tokens'] == {'input': 3600, "
                               "'cached': 2100, 'uncached': 1500, 'cache_created': 300, "
                               "'output': 270, 'reasoning': 36}\n"
                               "assert len(s['transcript']['turns']) == 3\n"
                               "assert 'raw transcript marker' in str(s['transcript'])\n"
                               "assert 'Complete request marker.' in str(s['transcript'])\n"
                               "assert 'Complete failure marker.' in str(s['transcript'])\n"
                               "print('complete raw read verified')")))
                  projection (activity/presentation (activity/replay @events))
                  view (:presentation (first (:rows projection)))
                  content (get view "content")
                  sections (into {} (map (juxt #(get % "headline") identity) (get view "sections")))
                  overview (pr-str content)
                  usage (pr-str (get sections "Session details"))
                  requests (pr-str (get sections "Turn details"))
                  failures (pr-str (get sections "Failure details"))]

              (expect (nil? (:error result)))
              (expect (= "complete raw read verified\n" (:stdout result)))
              (expect (= [:start :terminal] (mapv :phase @events)))
              (expect (activity-contract/valid-projection? projection))
              (expect (= "Read session" (get view "headline")))
              (expect (= ["Current turn" "Usage" "Diagnosis" "Turns"]
                         (mapv #(get % "text") (filter #(= "heading" (get % "type")) content))))
              (expect (str/includes? overview "3600"))
              (expect (str/includes? overview "2100"))
              (expect (str/includes? usage "1200"))
              (expect (not (str/includes? usage "[REDACTED]")))
              (expect (not (str/includes? overview "Complete request marker.")))
              (expect (not (str/includes? overview "Complete failure marker.")))
              (expect (str/includes? requests "Complete request marker."))
              (expect (str/includes? failures code))
              (expect (= 1 (count (re-seq #"Complete failure marker\." (pr-str view))))))
            (finally (resources/stop-all! (str sid))
                     (env-python/dispose-python-context! python-context))))
        (finally (persistance/db-dispose-connection! s))))))

(defdescribe
  read-session-strings-only-test
  ;; read_session is a MODEL-FACING verb: its `:result` crosses the strings-only
  ;; Clojure->Python boundary, which throws on any keyword/symbol key OR value.
  ;; The verb stringifies once at egress (deep-stringify), so the whole surface —
  ;; including the embedded diagnosis / failures / transcript sub-maps — reads
  ;; snake_case exactly like the old boundary rendered it.
  (it "returns a fully string-keyed result with no keyword keys/values at any depth"
      (let [inspect
            @#'introspection/foundation-inspect

            data
            (:result (inspect {:session-id nil :db-info nil} {"view" "diagnosis"}))]

        ;; Top-level keys are snake_case strings (`:schema-version` -> "schema_version").
        (expect (every? string? (keys data)))
        (expect (contains? data "schema_version"))
        ;; Keyword enum VALUES stringify (`:session` -> "session").
        (expect (= "session" (get data "scope")))
        ;; Predicate `?` stripped + kebab->snake (`:repetition-loop?` -> "repetition_loop").
        (expect (contains? (get data "diagnosis") "repetition_loop"))
        ;; The strings-only boundary mirror passes it through WITHOUT throwing —
        ;; the exact contract (a keyword anywhere would throw here).
        (expect (map? (env-python/boundary-view data)))))
  (it
    "a POPULATED read_session (turns/calls/timeline/diagnosis + string-keyed llm maps) crosses the boundary with no keyword leak"
    (let [s (persistance/db-create-connection! :memory)]
      (try
        (let [cid (h/store-session!
                    s
                    {:channel :tui :title "Boundary fixture" :provider :openai :model "gpt-4o"})
              turn (persistance/db-store-session-turn!
                     s
                     {:parent-session-id cid :user-request "run a tool" :status :running})
              _ (h/store-iteration!
                  s
                  {:session-turn-id turn
                   :code "(v/tool \"echo hi\")"
                   ;; Nippy `:forms` (keyword-keyed) alongside `<-json` LLM maps
                   ;; (string-keyed) — the mixed shape the verb must fully stringify.
                   :forms [{:scope "t1/i1/f1"
                            :tag :observation
                            :src "print('echo hi')"
                            :op :print
                            :stdout "echo hi\n"}]
                   :answer "done"
                   :llm-messages [{:role "system" :content "SYS"} {:role "user" :content "hi"}]
                   :llm-executable-blocks [{:lang "clojure" :source "(v/tool \"echo hi\")"}]
                   :duration-ms 10})
              _ (persistance/db-update-session-turn! s turn {:status :done :answer-markdown "done"})
              data (:result (@#'introspection/foundation-inspect {:session-id cid :db-info s} cid {"view" "full"}))]

          ;; The whole model-facing surface survives the strings-only boundary
          ;; mirror — keyword enum values like `:op :v/tool`, `:kind :code`,
          ;; `:role :user`, `:status :done` all had to stringify at egress.
          (expect (map? (env-python/boundary-view data)))
          (expect (every? string? (keys data))))
        (finally (persistance/db-dispose-connection! s))))))

(defdescribe list-sessions-envelope-test
             ;; Regression (session 9c829d10): the index verb was the ONE introspection
             ;; verb without the `session-envelope` wrap — it returned the raw vector,
             ;; so `assert-symbol-envelope!` rejected EVERY call ("Symbol 'sessions'
             ;; must return a canonical :envelope map").
             (it "no-arg arity returns a canonical envelope (empty index without a db)"
                 (let [list-sessions
                       @#'introspection/foundation-sessions

                       result
                       (list-sessions {:session-id nil :db-info nil})]

                   (expect (extension/tool-result? result))
                   (expect (= :list-sessions (:symbol result)))
                   (expect (= [] (:result result))))))

(defdescribe
  introspection-toggle-gate-test
  "Session introspection defaults off, except for parent reads by a subagent."
  (it "keeps the session symbols in foundation-core behind per-symbol activation"
      (let [core-symbols (set (get-in foundation/vis-extension [:ext/engine :ext.engine/symbols]))]
        (expect (every? core-symbols introspection/all-symbols))
        (expect (every? :ext.symbol/active-fn introspection/all-symbols))
        (with-redefs [toggles/enabled? (constantly false)]
          (expect (not-any? #(extension/symbol-active? % {}) introspection/all-symbols)))
        (with-redefs [toggles/enabled? (constantly true)]
          (expect (every? #(extension/symbol-active? % {}) introspection/all-symbols)))))
  (it "lets a child read only its parent with introspection off"
      (let [db (persistance/db-create-connection! :memory)]
        (try
          (let [parent (h/store-session! db {:channel :tui :title "Parent"})
                other (h/store-session! db {:channel :tui :title "Unrelated"})
                turn (persistance/db-store-session-turn!
                       db {:parent-session-id parent :user-request "Check the plan." :status :done})
                child (h/fork-session-at-turn!
                        db parent {:through-turn-id turn
                                   :agent {:parent_id (str parent) :leader_id (str parent) :team_id (str turn)
                                           :task "Check" :title "Check" :role "research" :iteration_budget 4
                                           :spawn_key (str turn) :spawn_fingerprint "fixture" :checkpoint []}})
                ext [foundation/vis-extension]
                enabled? toggles/enabled?]
            (with-redefs [toggles/enabled? #(and (not= "introspection" %) (enabled? %))]
              (tpc/with-own [ctx {} nil {:session-id child}]
                (let [env {:db-info db :python-context ctx :extensions (atom ext)}]
                  (loop-env/sync-extension-symbols-into! ctx (assoc env :session-id parent) ext)
                  (expect (false? (tpc/ev ctx "'read_session' in globals()")))
                  (loop-env/sync-extension-symbols-into! ctx (assoc env :session-id child) ext)
                  (expect (= [true false false]
                             (tpc/ev ctx "[name in globals() for name in ('read_session', 'get_session', 'list_sessions')]")))
                  (expect (str/includes? (tpc/ev ctx "str(doc('read_session'))") "parent session ID"))
                  (let [index (env-python/run-python-block
                                ctx (format "print((await read_session('%s'))['session_id'])" parent))
                        selected (env-python/run-python-block
                                   ctx (format "print((await read_session(target='%s', turn=1))['turn']['user_request'])" parent))
                        refusals (mapv #(env-python/run-python-block ctx %)
                                       [(format "await read_session('%s')" other) "await read_session()"])]
                    (expect (= [(str parent "\n") "Check the plan.\n"]
                               (mapv #(or (:error %) (:stdout %)) [index selected])))
                    (expect (every? #(= "With introspection off, read_session requires your parent session ID."
                                        (get-in % [:error :message]))
                                    refusals)))))))
          (finally (persistance/db-dispose-connection! db)))))
  (it "gives a one-shot :cli run the session symbols and prompt when the toggle is on"
      ;; A clipped result tells the model to recover its own stdout with read_session().
      (with-redefs [toggles/enabled? (constantly true)]
        (expect (every? #(extension/symbol-active? % {:channel :cli}) introspection/all-symbols))
        (expect (some? (introspection/prompt {:channel :cli})))
        (expect (every? #(extension/symbol-active? % {:channel :tui}) introspection/all-symbols))
        (expect (some? (introspection/prompt {:channel :tui})))))
  (it "keeps gateway-event and read_session guidance out of the static core prompt"
      (let [text
            (with-redefs [toggles/enabled? (constantly true)]
              (introspection/prompt {}))

            disabled
            (with-redefs [toggles/enabled? (constantly false)]
              (introspection/prompt {}))

            core
            (var-get #'com.blockether.vis.internal.context.prompt/CORE_SYSTEM_PROMPT)]

        (expect (not (str/includes? text "~/.vis/gateway/events/<id>.ndjson")))
        (expect (str/includes? text "view=\"blocks\""))
        (expect (str/includes? text "list_sessions(search="))
        (expect (nil? disabled))
        (expect (not (str/includes? core "gateway/events")))
        (expect (not (str/includes? core "read_session"))))))

(defdescribe
  inspect-other-session-current-turn-test
  ;; Regression (session 227812d4): `read_session("<other-id>")` built
  ;; `:current-turn` from `env` alone, so inspecting ANOTHER session
  ;; answered with the CALLER's own live turn — its user request, its
  ;; attempts and its cost, filed under the other session's id.
  (it "reports the INSPECTED session's latest turn, not the caller's own"
      (let [s (persistance/db-create-connection! :memory)]
        (try
          (let [mine (h/store-session! s {:channel :tui :title "Caller"})
                other (h/store-session! s {:channel :tui :title "Inspected"})
                _ (persistance/db-store-session-turn!
                    s
                    {:parent-session-id mine :user-request "my own live request" :status :running})
                other-turn
                (persistance/db-store-session-turn!
                  s
                  {:parent-session-id other :user-request "their finished request" :status :done})
                _ (h/store-iteration! s
                                      {:session-turn-id other-turn
                                       :code "(+ 1 1)"
                                       :forms [{:src "print(2)" :stdout "2\n"}]
                                       :duration-ms 1})
                data (:result
                       (@#'introspection/foundation-inspect {:session-id mine :db-info s} other {"view" "full"}))
                current (get data "current_turn")]

            (expect (map? current))
            (expect (= "their finished request" (get current "user_request")))
            (expect (= (str other-turn) (str (get current "id"))))
            ;; the live iteration pointer is env-local runtime state:
            ;; it describes the caller, so it must not ride along.
            (expect (not (contains? current "iteration"))))
          (finally (persistance/db-dispose-connection! s)))))
  (it
    "still carries the live iteration pointer when inspecting the CURRENT session"
    (let [s (persistance/db-create-connection! :memory)]
      (try
        (let [cid (h/store-session! s {:channel :tui :title "Caller"})
              turn (persistance/db-store-session-turn!
                     s
                     {:parent-session-id cid :user-request "my own live request" :status :running})
              _ (h/store-iteration! s
                                    {:session-turn-id turn
                                     :code "(+ 1 1)"
                                     :forms [{:src "print(2)" :stdout "2\n"}]
                                     :duration-ms 1})
              env {:session-id cid :db-info s :turn-state-atom (atom {:iteration {:position 3}})}
              current (get (:result (@#'introspection/foundation-inspect env cid {"view" "full"})) "current_turn")]

          (expect (= "my own live request" (get current "user_request")))
          (expect (= 3 (get-in current ["iteration" "current"]))))
        (finally (persistance/db-dispose-connection! s))))))

(defdescribe
  read-session-live-turn-ledger-test
  ;; Regression (session e95e1cb2): `read_session()` removed the live turn from
  ;; `session.turns`, and a foreign live turn reported the turn row's stale zero
  ;; instead of the iteration rows already persisted for it.
  (it "returns the live turn and its persisted iterations consistently"
      (let [s (persistance/db-create-connection! :memory)]
        (try (let [cid (h/store-session! s {:channel :tui :title "Live fixture"})
                   turn (persistance/db-store-session-turn!
                          s
                          {:parent-session-id cid :user-request "still working" :status :running})
                   _ (doseq [position (range 1 3)]
                       (h/store-iteration! s
                                           {:session-turn-id turn
                                            :code (str "(+ " position " 1)")
                                            :forms [{:src (str "print(" (inc position) ")")
                                                     :stdout (str (inc position) "\n")}]
                                            :duration-ms 1}))
                   env {:session-id cid
                        :db-info s
                        :turn-state-atom (atom {:session-turn-id turn :iteration {:position 3}})}
                   data (:result (@#'introspection/foundation-inspect env cid {"view" "full"}))
                   session (get data "session")
                   summary-turn (first (get (:result (introspection/read-session env)) "turns"))
                   transcript-turn (first (get-in data ["transcript" "turns"]))]

               (expect (= 1 (get session "turn_count")))
               (expect (= (str turn) (str (get summary-turn "id"))))
               (expect (= 2 (get summary-turn "iteration_count")))
               (expect (= 2 (get transcript-turn "iteration_count"))))
             (finally (persistance/db-dispose-connection! s))))))

(defdescribe
  iteration-form-error-ledger-test
  ;; Regression (session 227812d4): `:failures`, `:diagnosis` and every
  ;; attempt's `:error` were read off the ITERATION row (`(:error iteration)`),
  ;; a key the projection never produces — errors and results live on the
  ;; iteration's `:forms`. So a session full of blown-up python blocks still
  ;; reported `failure_count 0` and `"error": null` on every attempt.
  (it "surfaces an error carried on an iteration form"
      (let [s (persistance/db-create-connection! :memory)]
        (try (let [cid (h/store-session! s {:channel :tui :title "Failure fixture"})
                   turn (persistance/db-store-session-turn! s
                                                            {:parent-session-id cid
                                                             :user-request "read the palette"
                                                             :status :running})
                   code "mm = r[\"matches\"][\"palettes.ts\"]"
                   _ (h/store-iteration! s
                                         {:session-turn-id turn
                                          :code code
                                          :forms [{:src code
                                                   :vis/tool-name "py3"
                                                   :error {:message "KeyError: 'palettes.ts'"}}]
                                          :duration-ms 5})
                   data (:result
                          (@#'introspection/foundation-inspect {:session-id cid :db-info s} cid {"view" "full"}))
                   failure (first (get-in data ["diagnosis" "failures"]))
                   attempt (first (get-in data ["transcript" "turns" 0 "iterations" 0 "blocks"]))]

               (expect (= 1 (get-in data ["diagnosis" "failure_count"])))
               (expect (= "code" (get failure "source")))
               (expect (= code (get failure "code")))
               (expect (str/includes? (get failure "message") "KeyError"))
               (expect (= "py3" (get failure "tool")))
               ;; and the raw attempt keeps its error, so the documented
               ;; [a for a in attempts if a["error"]] derivation works.
               (expect (some? (get attempt "error")))
               (expect (= code (get attempt "code"))))
             (finally (persistance/db-dispose-connection! s))))))

(defdescribe
  retired-python-diagnostics-test
  ;; Issue #180: a local runtime failure must retain the attempted Council code,
  ;; appear in the failure ledger and never advise switching model providers.
  (it "keeps rejected Council code and its runtime error through persistence and read_session"
      (let [s (persistance/db-create-connection! :memory)]
        (try (let [cid (h/store-session! s {:channel :tui :title "Retired Python fixture"})
                   turn (persistance/db-store-session-turn!
                          s
                          {:parent-session-id cid :user-request "continue" :status :running})
                   code "print(await council.publish('after timeout', title='Timeout regression'))"
                   error {:type ::env-python/context-retired
                          :message "Python environment is disposed or retired"}
                   _ (h/store-iteration!
                       s
                       {:session-turn-id turn
                        :code code
                        :forms [{:src code :vis/tool-name "py3" :error error}]
                        :duration-ms 0})
                   data (:result (introspection/read-session {:session-id cid :db-info s} cid {"view" "full"}))
                   failure (first (get-in data ["diagnosis" "failures"]))
                   attempt (first (get-in data ["transcript" "turns" 0 "iterations" 0 "blocks"]))]

               (expect (= 1 (get-in data ["diagnosis" "failure_count"])))
               (expect (= "runtime" (get failure "source")))
               (expect (= "python_environment_retired" (get failure "classification")))
               (expect (= code (get failure "code") (get attempt "code")))
               (expect (some? (get attempt "error"))))
             (finally (persistance/db-dispose-connection! s)))))
  (it
    "classifies a pre-block iteration error as runtime, not provider"
    (doseq
      [error
       [{:message "Python environment is disposed or retired"
         :data {:type ::env-python/context-retired}}
        "{\"message\":\"Python environment is disposed or retired\",\"data\":{\"type\":\"com.blockether.vis.internal.python.env/context-retired\"}}"]]
      (let [failures (#'introspection/failures-from-iterations
                      [{:id "iteration" :position 1 :error error}])]
        (expect (= [:runtime] (mapv :source failures)))
        (expect (= [:python-environment-retired] (mapv :classification failures)))))))

;; Regression, issues #401-#403: a provider failure in read_session kept only the
;; wrapper message. Status, request id, provider text and the fallback route were
;; only in the SQLite `log` table.
(defdescribe
  provider-failure-cause-test
  (let [error
        (json/write-json-str
          {:message "Exceptional status code: 400"
           :data {:type "svar.core/http-error"
                  :status 400
                  :request-id "req-1"
                  :body "{\"error\":{\"message\":\"text: Extra inputs are not permitted\"}}"
                  :routed/trace [{:event/type "llm.routing/provider-fallback"
                                  :from-provider "token"
                                  :from-model "gpt-6.1-sol"
                                  :to-provider "prod"
                                  :to-model "claude-opus-5-5"
                                  :status 401
                                  :reason "authentication"}]}})

        failure
        (first (#'introspection/failures-from-iterations
                [{:id "iteration"
                  :position 13
                  :llm-selected-provider :token
                  :llm-selected-model "gpt-6.1-sol"
                  :llm-actual-provider :prod
                  :llm-actual-model "claude-opus-5-5"
                  :llm-fallback? true
                  :error error}]))]

    (it "keeps the status, request id and provider message"
        (expect (= 400 (:http-status failure)))
        (expect (= "req-1" (:request-id failure)))
        (expect (= "text: Extra inputs are not permitted" (:provider-message failure))))
    (it "names the model that failed and the fallback route"
        (expect (= "prod/claude-opus-5-5" (:model failure)))
        (expect (= "token/gpt-6.1-sol" (:selected-model failure)))
        (expect (true? (:fallback? failure))))
    (it "explains a persisted declined stream replay"
        (let [dropped (first (#'introspection/failures-from-iterations
                              [{:id "i"
                                :position 18
                                :error (json/write-json-str
                                         {:message "Stream connection error: closed"
                                          :data {:type "svar.core/http-error"
                                                 :stream? true
                                                 :stream-recovery {:attempts 0
                                                                   :declined "output-started"
                                                                   :output-phase "content"
                                                                   :output-chunks 2}}})}]))]
          (expect (str/includes? (:explanation dropped) "Stream connection error: closed"))))))

;; Regression, issue #130: a cancel interrupt was attributed to the form that
;; happened to be on the stack, making a user stop look like broken agent code.
(defdescribe
  cancel-interrupt-classification-test
  (let [classify
        @#'introspection/classify-expression-failure

        next-actions
        @#'introspection/next-actions]

    (it "reports cancellation fallout instead of a code failure"
        (expect (= :turn-cancelled (classify "java.lang.InterruptedException")))
        (expect (= :turn-cancelled (classify "java.util.concurrent.CancellationException"))))
    (it "keeps genuine agent failures classified as code errors"
        (expect (= :code-execution-error (classify "NameError: name 'x'")))
        (expect (= [] (next-actions [{:classification :code-execution-error :message "x"}] []))))
    ;; Project Clojure tooling reports its reader and compiler errors through a
    ;; Python block. They describe the project's code, not a quoting slip in the
    ;; block, so they earn the plain code-error advice.
    (it
      "treats Clojure reader and compiler messages as plain code errors"
      (doseq
        [message
         ["Syntax error compiling at (app.clj:3:9).\nUnable to resolve symbol: foo in this context"
          "Syntax error reading source at (app.clj:1:2).\nUnmatched delimiter: )"
          "Unsupported escape character: \\d"]]
        (expect (= :code-execution-error (classify message)))))))

;; ---------------------------------------------------------------------------
;; The renamed surface's two new behaviours: `list_sessions(search=…)` is the
;; SAME ranked search the TUI and the companion app run, and `get_session` is
;; the single-row read that used to be missing between the index and the
;; whole transcript.
;; ---------------------------------------------------------------------------

(defdescribe
  list-sessions-search-test
  (it
    "answers `search` in the SERVER's own order, tagged with where it hit"
    (let [s (persistance/db-create-connection! :memory)]
      (try (let [titled (h/store-session! s {:channel :tui :title "the needle title"})
                 ;; `created_at` is epoch MILLISECONDS and the fixtures land in
                 ;; one tick otherwise: two rows of the same millisecond tie, and
                 ;; a tie has no freshest. Separate them so the order under test
                 ;; is the server's, not the clock's.
                 _ (Thread/sleep 20)
                 spoken (h/store-session! s {:channel :tui :title "something else"})
                 _ (persistance/db-store-session-turn!
                     s
                     {:parent-session-id spoken :user-request "find the needle" :status :done})
                 _ (h/store-session! s {:channel :tui :title "unrelated"})
                 rows (@#'introspection/foundation-sessions-data {:db-info s} "needle")
                 by-id (into {} (map (juxt #(str (:id %)) identity)) rows)
                 titled-row (get by-id (str titled))
                 spoken-row (get by-id (str spoken))]

             ;; Freshest first, whatever band a row earned: the session that
             ;; just took a turn leads the one whose title matched and has not
             ;; moved since. `:rank` says WHERE the query hit, not how rows sort.
             ;; The third session never matched, so it is simply absent.
             (expect (= [(str spoken) (str titled)] (mapv #(str (:id %)) rows)))
             (expect (= 0 (:rank titled-row)))
             (expect (true? (:is-in-title titled-row)))
             (expect (= 1 (:rank spoken-row)))
             (expect (true? (:is-in-request spoken-row)))
             (expect (false? (:is-in-title spoken-row)))
             ;; A search row is still an INDEX row - same keys, no transcript.
             (expect (= "the needle title" (:title titled-row)))
             (expect (= 1 (:turn-count spoken-row)))
             (expect (not (contains? titled-row :transcript))))
           (finally (persistance/db-dispose-connection! s)))))
  (it "a blank or absent search is the plain newest-first index"
      (let [s (persistance/db-create-connection! :memory)]
        (try (let [_ (h/store-session! s {:channel :tui :title "one"})
                   _ (h/store-session! s {:channel :tui :title "two"})
                   index (@#'introspection/foundation-sessions-data {:db-info s})]

               (expect (= 2 (count index)))
               (expect (= index (@#'introspection/foundation-sessions-data {:db-info s} nil)))
               (expect (= index (@#'introspection/foundation-sessions-data {:db-info s} "   ")))
               ;; No search means no ranking keys to paint.
               (expect (every? #(not (contains? % :rank)) index)))
             (finally (persistance/db-dispose-connection! s))))))

;; The star lives in the gateway's own soul row, and every client of a machine reads
;; that one copy. This index dropped it, so an agent reading the fleet could not tell
;; a session the human pinned from any other row, while the app painted it on top.
(defdescribe list-sessions-favorite-test
             (it "carries the human's star into the index row"
                 (let [s (persistance/db-create-connection! :memory)]
                   (try (let [starred (h/store-session! s {:channel :tui :title "starred"})
                              _ (h/store-session! s {:channel :tui :title "plain"})
                              rank (persistance/db-set-session-favorite! s starred true)
                              by-title (into {}
                                             (map (juxt :title identity))
                                             (@#'introspection/foundation-sessions-data
                                              {:db-info s}))]

                          (expect (some? rank))
                          (expect (= rank (:favorite-rank (get by-title "starred"))))
                          ;; An unstarred row says nothing, instead of claiming a rank it lacks.
                          (expect (not (contains? (get by-title "plain") :favorite-rank))))
                        (finally (persistance/db-dispose-connection! s))))))

(defdescribe
  goal-session-rows-test
  (it "shows the model only the status of a goal that still directs work"
      ;; The objective is in the transcript; a complete or cleared goal leaves the rows.
      (let [s (persistance/db-create-connection! :memory)]
        (try (let [cid (h/store-session! s {:channel :tui :title "Goal fixture"})
                   _ (goals/set-goal! s cid "Secret objective" nil)
                   rows (fn []
                          [(@#'introspection/foundation-session-descriptor {:db-info s} cid)
                           (first (@#'introspection/foundation-sessions-data {:db-info s}))])]

               (expect (= ["active" "active"] (mapv :goal-status (rows))))
               (expect (not (str/includes? (pr-str (rows)) "Secret objective")))
               (goals/control! s cid :pause)
               (expect (= ["paused" "paused"] (mapv :goal-status (rows))))
               (goals/control! s cid :clear)
               (expect (= [nil nil] (mapv :goal-status (rows)))))
             (finally (persistance/db-dispose-connection! s))))))

(defdescribe
  get-session-descriptor-test
  (it "answers ONE row - identity, counts and the last turn - with no transcript"
      (let [s (persistance/db-create-connection! :memory)]
        (try
          (let [cid (h/store-session!
                      s
                      {:channel :tui :title "Descriptor fixture" :provider :openai :model "gpt-4o"})
                _ (persistance/db-store-session-turn!
                    s
                    {:parent-session-id cid :user-request "first ask" :status :done})
                _ (persistance/db-store-session-turn!
                    s
                    {:parent-session-id cid :user-request "second ask" :status :running})
                row
                (@#'introspection/foundation-session-descriptor {:db-info s :session-id cid} cid)]

            (expect (= (str cid) (str (:id row))))
            (expect (= "Descriptor fixture" (:title row)))
            (expect (= 2 (:turn-count row)))
            (expect (true? (:is-current row)))
            (expect (= "openai/gpt-4o" (:provider-model row)))
            (expect (= "second ask" (get-in row [:last-turn :user-request])))
            ;; The whole point of the middle read: no transcript, no per-turn roll-up.
            (expect (not (contains? row :transcript)))
            (expect (not (contains? row :turns))))
          (finally (persistance/db-dispose-connection! s)))))
  (it "names the route that the session runs on now, not the root pair of its creation"
      ;; Issue #443: after a model switch the row kept the router default of the creation.
      (let [s
            (persistance/db-create-connection! :memory)

            slot
            @#'introspection/default-route

            before
            @slot

            routes
            (fn [cid]
              [(select-keys (@#'introspection/foundation-session-descriptor {:db-info s} cid)
                            [:provider :model :provider-model])
               (select-keys (:session (@#'introspection/foundation-inspect-data {:db-info s} cid))
                            [:provider :model])])]

        (try (let [root
                   {:channel :tui :provider :openai :model "gpt-4o"}

                   picked
                   (h/store-session! s (assoc root :title "Picked"))

                   plain
                   (h/store-session! s (assoc root :title "Plain"))

                   pick
                   {:provider "github-copilot"
                    :model "claude-opus-5.5"
                    :provider-model "github-copilot/claude-opus-5.5"}

                   default
                   {:provider "zai" :model "glm-5" :provider-model "zai/glm-5"}]

               (persistance/db-set-session-model-pref! s picked "github-copilot" "claude-opus-5.5")
               (introspection/install-default-route! (fn [_sid]
                                                       {:provider "zai" :model "glm-5"}))
               (expect (= [pick (dissoc pick :provider-model)] (routes picked)))
               ;; Without a pick, the turns use the default pair of the session.
               (expect (= [default (dissoc default :provider-model)] (routes plain))))
             (finally (introspection/install-default-route! before)
                      (persistance/db-dispose-connection! s)))))
  (it "defaults to the current session and answers nil for an unknown target"
      (let [s (persistance/db-create-connection! :memory)]
        (try (let [cid (h/store-session! s {:channel :tui :title "Default fixture"})
                   env {:db-info s :session-id cid}]

               (expect (= (str cid)
                          (str (:id (@#'introspection/foundation-session-descriptor env)))))
               (expect (false? (:is-current (@#'introspection/foundation-session-descriptor
                                             {:db-info s :session-id nil}
                                             cid))))
               (expect (nil? (@#'introspection/foundation-session-descriptor
                              env
                              "00000000-0000-0000-0000-000000000000"))))
             (finally (persistance/db-dispose-connection! s))))))

(defdescribe session-verb-keyword-argument-test
             ;; A Python KEYWORD call crosses as ONE trailing dict whose keys are verbatim
             ;; STRINGS, so `read_session(target=…)` / `list_sessions(search=…)` must bind
             ;; exactly like the positional call rather than treating the dict as an id.
             (let [target-arg
                   @#'introspection/target-arg

                   search-arg
                   @#'introspection/search-arg]

               (it "unwraps the trailing kwargs dict for both reads"
                   (expect (= "abc" (target-arg "abc")))
                   (expect (= "abc" (target-arg {"target" "abc"})))
                   (expect (= "abc" (target-arg {"session_id" "abc"})))
                   (expect (= "abc" (target-arg {"id" "abc"})))
                   (expect (nil? (target-arg nil)))
                   (expect (= "needle" (search-arg "needle")))
                   (expect (= "needle" (search-arg {"search" "needle"})))
                   (expect (= "needle" (search-arg {"query" "needle"}))))
               (it "takes the marked id a copy affordance puts on the clipboard"
                   ;; The TUI header chip and the companion app copy
                   ;; `vis_session_id#<uuid>` so the id says what it addresses;
                   ;; pasting that verbatim must read the session, not miss.
                   (expect (= "abc" (target-arg "vis_session_id#abc")))
                   (expect (= "abc" (target-arg {"target" "vis_session_id#abc"})))
                   (expect (= "abc" (target-arg {"session_id" "vis_session_id#abc"}))))
               (it "binds a keyword search end-to-end through the enveloped verb"
                   (let [s (persistance/db-create-connection! :memory)]
                     (try (let [cid (h/store-session! s {:channel :tui :title "kwarg needle"})
                                rows (:result (@#'introspection/foundation-sessions
                                               {:db-info s}
                                               {"search" "needle"}))]

                            (expect (= [(str cid)] (mapv #(str (get % "id")) rows))))
                          (finally (persistance/db-dispose-connection! s)))))))

;; Regression, issue 81dbadcc-620e-43b8-a3e7-661804a2718f: `read_session` handed the
;; model presentation metadata beside every block's canonical output, and each host
;; Activity receipt arrived as an attachment id whose bytes the sandbox reader refuses.
(defdescribe
  read-session-excludes-presentation-test
  "`read_session` is the MODEL's read of a session: painted card metadata never
   crosses it, while the human transcript retains the metadata needed to paint."
  (it
    "drops block card IR and the Activity receipt, keeping the semantic live record"
    (let [s (persistance/db-create-connection! :memory)]
      (try
        (let [blob (byte-array (mapv unchecked-byte [1 2 3 4]))
              b64 (.encodeToString (java.util.Base64/getEncoder) blob)
              live-media "application/vnd.vis.live+ndjson"
              cid (h/store-session! s {:channel :tui :title "presentation boundary"})
              tid (persistance/db-store-session-turn! s
                                                      {:parent-session-id cid
                                                       :user-request "grep it"})
              _ (h/store-iteration! s
                                    {:session-turn-id tid
                                     :status :done
                                     :idx 0
                                     :code "await grep(...)"
                                     :forms [{:scope "t1/i1"
                                              :tag :observation
                                              :src "await grep(...)"
                                              :op "grep"
                                              :stdout "python-only\n"}]
                                     ;; Protocol 7 files no Activity attachment: the
                                     ;; receipt is a value on the form, so the only
                                     ;; live record here is a semantic one.
                                     :attachments [{:tool-call-id "call_A"
                                                    :kind :live-record
                                                    :media-type live-media
                                                    :filename "ci-run.live.ndjson"
                                                    :view-id "view-ci"
                                                    :base64 b64
                                                    :size (alength blob)}]})
              data (:result (@#'introspection/foundation-inspect {:session-id cid :db-info s} cid {"view" "full"}))
              iterations (mapcat #(get % "iterations") (get-in data ["transcript" "turns"]))
              blocks (vec (mapcat #(get % "blocks") iterations))
              attachments (vec (mapcat #(get % "attachments") iterations))
              human (transcript/transcript s cid)
              human-iteration (first (mapcat :iterations (:turns human)))]

          ;; The model reads facts, never card metadata.
          (expect (= 1 (count blocks)))
          (expect (= "python-only\n" (get (first blocks) "stdout")))
          (expect (empty? (filter #(contains? % "op") blocks)))
          ;; A semantic live record is still model context.
          (expect (= ["ci-run.live.ndjson"] (mapv #(get % "filename") attachments)))
          ;; Human exports retain the operation label and the same canonical stdout.
          (expect (= "grep" (:op (first (:blocks human-iteration)))))
          (expect (= "python-only\n" (:stdout (first (:blocks human-iteration)))))
          (expect (= #{"ci-run.live.ndjson"} (set (map :filename (:attachments human-iteration))))))
        (finally (persistance/db-dispose-connection! s))))))

(defdescribe
  read-session-single-projection-test
  (it
    "reads one transcript without querying the global index or duplicating content"
    (let [index-reads
          (atom 0)

          transcript-reads
          (atom 0)

          form
          {:src "print('value')"
           :stdout "value\n"
           :duration-ms 12
           :svar-tool-call-id "call-fixture"
           :vis-tool-name "py3"
           :scope "t1/i1"
           :error {:message "diagnostic"}
           :op "shell"}

          source
          {:session {:id "fixture"}
           :totals {}
           :dialog [{:content "duplicate"}]
           :timeline [{:code (:src form)}]
           :turns [{:id "turn"
                    :position 1
                    :user-request "inspect"
                    :iterations [{:id "iteration"
                                  :position 1
                                  :forms [form]
                                  :thinking "reasoning"
                                  :assistant-prose "reply"
                                  :blocks [{:code (:src form)
                                            :stdout (:stdout form)
                                            :scope (:scope form)
                                            :error (:error form)
                                            :position 0
                                            :op "shell"}]}]}]}

          data
          (with-redefs-fn {#'introspection/foundation-sessions-data (fn [& _]
                                                                      (swap! index-reads inc)
                                                                      [])
                           #'transcript/transcript (fn [& _]
                                                     (swap! transcript-reads inc)
                                                     source)}
            #(:result (introspection/read-session {:session-id "fixture" :db-info nil} {"view" "full"})))

          model
          (get data "transcript")

          iteration
          (get-in model ["turns" 0 "iterations" 0])

          block
          (get-in iteration ["blocks" 0])]

      (expect (zero? @index-reads))
      (expect (= 1 @transcript-reads))
      (expect (not (contains? data "session_index")))
      (expect (= 3 (get data "schema_version")))
      (expect (= #{"turns"} (set (keys model))))
      (expect (not (contains? iteration "forms")))
      (expect (= "reasoning" (get iteration "thinking")))
      (expect (= "reply" (get iteration "assistant_prose")))
      (expect (= {"code" "print('value')"
                  "stdout" "value\n"
                   "stdout_chars" 6
                   "stdout_offset" 0
                   "stdout_next_offset" nil
                  "duration_ms" 12
                  "svar_tool_call_id" "call-fixture"
                  "vis_tool_name" "py3"
                  "scope" "t1/i1"
                  "error" {"message" "diagnostic"}
                  "position" 0}
                 block))
      (expect (= 1 (count (get-in data ["usage" "turns"]))))
      (expect (contains? source :dialog))
      (expect (= [form] (get-in source [:turns 0 :iterations 0 :forms]))))))

(defdescribe
  compacted-stdout-read-back-test
  (it
    "locates exact saved stdout by scope and call id when blocks share one iteration"
    (let [s
          (persistance/db-create-connection! :memory)

          stdout
          (str (apply str (repeat 9000 "line 🧪\n")) "critical tail")]

      (try
        (let [sid
              (h/store-session!
                s
                {:channel :tui :title "Output recovery" :provider :openai :model "gpt-4o"})

              turn
              (persistance/db-store-session-turn!
                s
                {:parent-session-id sid :user-request "inspect output" :status :running})

              _
              (h/store-iteration! s
                                  {:session-turn-id turn
                                   :code "print('many lines')"
                                   :forms [{:scope "t1/i1"
                                            :svar/tool-call-id "call_A|fc_123"
                                            :src "print('many lines')"
                                            :stdout stdout
                                            :error {:message "ValueError: failed"}}
                                           {:scope "t1/i1"
                                            :svar/tool-call-id "call_B|fc_456"
                                            :src "print('other')"
                                            :stdout "other block"}]})

              data
              (:result (introspection/read-session {:session-id sid :db-info s} {"view" "blocks" "limit" 65536}))

              matches
              (for [t
                    (get-in data ["transcript" "turns"])

                    i
                    (get t "iterations")

                    b
                    (get i "blocks")

                    :when (and (= "t1/i1" (get b "scope"))
                               (= "call_A|fc_123" (get b "svar_tool_call_id")))]

                b)

              full
              (get (first matches) "stdout")]

          (expect (= 2 (count (get-in data ["transcript" "turns" 0 "iterations" 0 "blocks"]))))
          (expect (= 1 (count matches)))
          (expect (= stdout full))
          (expect (= (subs stdout 1000 1100) (subs full 1000 1100)))
          (expect (= "ValueError: failed" (get-in (first matches) ["error" "message"]))))
        (finally (persistance/db-dispose-connection! s))))))

(defdescribe
  hung-turn-diagnosis-test
  ;; Issue #385: a turn wedged in prompt assembly left no iteration rows, so
  ;; read_session(...).diagnosis reported a clean session.
  (it
    "reports watchdog hang reports and running turns without progress"
    (let [s
          (persistance/db-create-connection! :memory)

          dir
          (.toFile (Files/createTempDirectory "vis-hung-turn-test-" (make-array FileAttribute 0)))]

      (try
        (with-redefs [paths/logs-dir
                      #(.getAbsolutePath dir)

                      introspection/STALE_RUNNING_TURN_MS
                      0]

          (let [cid
                (h/store-session! s {:channel :tui :title "Hung fixture"})

                wedged
                (persistance/db-store-session-turn!
                  s
                  {:parent-session-id cid :user-request "wedged turn" :status :running})

                _silent
                (persistance/db-store-session-turn!
                  s
                  {:parent-session-id cid :user-request "silent turn" :status :running})

                _
                (gateway-diagnostics/capture!
                  {:session-id (str cid) :turn-id (str wedged) :reason :turn-stall :phase :prompt})

                diagnose
                (fn [env-session-id]
                  (get (:result (@#'introspection/foundation-inspect
                                 {:session-id env-session-id :db-info s}
                                 cid {"view" "diagnosis"}))
                       "diagnosis"))

                foreign
                (diagnose "other-session")

                [reported silent]
                (get foreign "hung_turns")]

            (expect (= ["wedged turn" "silent turn"]
                       (mapv #(get % "user_request") (get foreign "hung_turns"))))
            (expect (= "hang_report" (get reported "signal")))
            (expect (= ["turn-stall"] (mapv #(get % "reason") (get reported "reports"))))
            (expect (= "prompt" (get-in reported ["reports" 0 "phase"])))
            (expect (= "no_progress" (get silent "signal")))
            (expect (nat-int? (get silent "idle_ms")))
            (expect (some #(str/includes? % "hung in the gateway") (get foreign "next_actions")))
            ;; The caller's own live turn is running, not hung.
            (expect (= ["wedged turn"]
                       (mapv #(get % "user_request") (get (diagnose cid) "hung_turns"))))))
        (finally (persistance/db-dispose-connection! s)
                 (doseq [^java.io.File file (reverse (file-seq dir))]
                   (.delete file)))))))

(defdescribe
  shell-wait-is-not-a-hang-test
  ;; User report: a block that waited 30 minutes on a shell was diagnosed as a hung turn.
  (it
    "skips a turn whose Python block still runs and reports one whose block ended"
    (let [s
          (persistance/db-create-connection! :memory)

          journal
          (java.io.File/createTempFile "vis-journal-" ".ndjson")

          clock
          @@#'introspection/block-clock]

      ;; The gateway wiring fills this slot in a running process.
      (introspection/install-block-clock! #'journal/block-started-ms)
      (try
        (with-redefs [introspection/STALE_RUNNING_TURN_MS
                      0

                      journal/session-file
                      (fn [_]
                        journal)]

          (let [cid
                (h/store-session! s {:channel :tui :title "Shell wait fixture"})

                waiting
                (persistance/db-store-session-turn!
                  s
                  {:parent-session-id cid :user-request "waiting turn" :status :running})

                ended
                (persistance/db-store-session-turn!
                  s
                  {:parent-session-id cid :user-request "ended turn" :status :running})

                started
                (- (System/currentTimeMillis) (* 30 60 1000))

                line
                (fn [type tid]
                  (json/write-json-str {"type" type "turn_id" (str tid) "started_at_ms" started}))]

            ;; Verifier report: Council writes megabytes of other events while a block waits.
            (spit journal
                  (str (str/join "\n"
                                 (concat [(line "block.started" ended) (line "block.output" ended)
                                          (line "block.started" waiting)]
                                         (repeat 1000
                                                 (json/write-json-str
                                                   {"type" "session.team_updated"
                                                    "text" (apply str (repeat 600 "x"))}))))
                       "\n"))
            (expect (= ["ended turn"]
                       (mapv #(get % "user_request")
                             (get-in (:result (@#'introspection/foundation-inspect
                                               {:session-id "other-session" :db-info s}
                                               cid {"view" "diagnosis"}))
                                     ["diagnosis" "hung_turns"]))))))
        (finally (introspection/install-block-clock! clock)
                 (persistance/db-dispose-connection! s)
                 (.delete journal))))))

(defdescribe
  read-session-fork-origin-test
  ;; Regression, user report in this Vis session: `read_session` of a fork called the settled
  ;; copy of a running turn cancelled, and it did not say where the fork came from.
  (it "names the source of a fork and reads the current outcome of the source turn"
      (let [s (persistance/db-create-connection! :memory)]
        (try
          (let [cid (h/store-session! s {:channel :tui :title "Source"})
                _ (persistance/db-store-session-turn!
                    s
                    {:parent-session-id cid :user-request "Q1" :status :done})
                t2 (persistance/db-store-session-turn!
                     s
                     {:parent-session-id cid :user-request "Q2" :status :running})
                fork-id (h/fork-session-at-turn! s cid {:through-turn-id t2})
                read-of (fn [sid]
                          (:result (introspection/read-session {:session-id sid :db-info s} sid {"view" "full"})))
                running (read-of fork-id)]

            (expect (= {"session_id" (str cid) "turn_id" (str t2) "outcome" "running"}
                       (update-vals (get-in running ["session" "forked_from"]) str)))
            ;; Nobody cancelled the copy: every read names it forked.
            (expect (= ["done" "forked"]
                       (mapv #(or (get % "prior_outcome") (get % "status")) (get-in running ["transcript" "turns"]))))
            (expect (= "forked" (get-in running ["transcript" "turns" 1 "prior_outcome"])))
            (expect (= "forked"
                       (get-in (:result (introspection/get-session {:session-id fork-id :db-info s}
                                                                   fork-id))
                               ["last_turn" "outcome"])))
            (expect (not (contains? (get (read-of cid) "session") "forked_from")))
            ;; The source turn ends after the fork, and the fork reads its new outcome.
            (persistance/db-update-session-turn! s t2 {:status :done :prior-outcome :complete})
            (expect (= "complete" (get-in (read-of fork-id) ["session" "forked_from" "outcome"]))))
          (finally (persistance/db-dispose-connection! s))))))

(defdescribe
  council-input-views-test
  (it "keeps each attributed Council entry separate from the model instruction"
      (let [s (persistance/db-create-connection! :memory)
            sid (h/store-session! s {:channel :tui :title "Council input fixture"})
            human (persistance/db-store-session-turn!
                    s {:parent-session-id sid :user-request "Human request" :status :done})
            instruction "Council notification #20. Read the attributed Council input."
            turn (persistance/db-store-session-turn!
                   s {:parent-session-id sid :user-request instruction :status :running})
            _ (h/store-iteration!
                s {:session-turn-id turn :code "x"
                   :forms [{:scope "t2/i1/f1" :src "x" :error {:message "missing value"}}]})
            fixture (json/read-json (slurp (io/resource "vis-contract/fixtures/council-wake.json")))
            batch (some #(when (= "t5" (get % "turn_id")) (get % "council")) (get fixture "turns"))
            entries (get batch "entries")
            entry-data (fn [entry]
                         {:entry-id (get entry "entry_id")
                          :thread-id (get entry "thread_id")
                          :author-session-id (get entry "author_session_id")
                          :content (get entry "content")
                          :source (keyword (get entry "source"))})
            council (assoc (entry-data batch) :entries (mapv entry-data entries))
            council-row (atom {:request-kind :council :council council})
            ;; Supply the batch at the persistence read boundary so this test covers the views.
            read-turns persistance/db-list-session-turns
            env {:session-id sid :db-info s}]
        (try
          (with-redefs [persistance/db-list-session-turns
                        (fn [db id]
                          (mapv #(if (= turn (:id %))
                                   (merge % @council-row)
                                   %)
                                (read-turns db id)))
                        gateway-diagnostics/session-reports
                        (constantly [{:turn-id (str turn) :reason :turn-stall}])]
            (let [result (:result (introspection/read-session env {"view" "full"}))
                  descriptor (:result (introspection/get-session env))
                  data (transcript/transcript s sid)
                  events [(second (:dialog data))
                          (some #(when (= turn (:turn-id %)) %) (:timeline data))]
                  current-diag (@#'introspection/foundation-diagnose env)]
              (expect (= "Human request" (get-in result ["transcript" "turns" 0 "user_request"])))
              (expect (= {:role :user :turn-id human :content "Human request"}
                         (first (:dialog data))))
              (doseq [view [(get-in result ["transcript" "turns" 1])
                            (get result "current_turn")
                            (first (get-in result ["diagnosis" "failures"]))
                            (first (get-in result ["diagnosis" "hung_turns"]))
                            (get descriptor "last_turn")]]
                (expect (= "council" (get view "request_kind")))
                (expect (not (contains? view "user_request")))
                (expect (= (mapv #(select-keys % ["entry_id" "author_session_id" "content"]) entries)
                           (mapv #(select-keys % ["entry_id" "author_session_id" "content"])
                                 (get-in view ["council" "entries"])))))
              ;; The index row of a Council turn shows the attributed input.
              (let [row (get-in (:result (introspection/read-session env {})) ["turns" 0])]
                (expect (= "council" (get row "request_kind")))
                (expect (str/starts-with? (:content council)
                                          (str/replace (get row "request_preview") #"\.\.\.$" ""))))
              (expect (= council (:council current-diag)))
              (expect (not (contains? current-diag :user-request)))
              (expect (= [:council :council-message] (mapv #(or (:role %) (:kind %)) events)))
              (doseq [event events]
                (expect (= council (:council event))))
              (doseq [md [(transcript/transcript->md data)
                          (transcript/transcript->md data {:mode :dialog})
                          (transcript/session->markdown s sid)]]
                (expect (str/includes? md "Council"))
                (expect (not (str/includes? md instruction)))
                (doseq [entry entries]
                  (expect (str/includes? md (str "#" (get entry "entry_id") " · "
                                                (get entry "author_session_id"))))
                  (expect (str/includes? md (get entry "content")))))
              (let [first-entry (entry-data (first entries))]
                (reset! council-row {:council first-entry})
                (let [single (transcript/transcript s sid)]
                  (expect (= (:content first-entry) (-> single :dialog second :content)))
                  (expect (not (str/includes? (transcript/transcript->md single) instruction)))))
              (reset! council-row {:request-kind :council})
              (let [missing (transcript/transcript s sid)]
                (expect (= :council (-> missing :dialog second :role)))
                (expect (not (str/includes? (transcript/transcript->md missing) instruction))))))
          (finally (persistance/db-dispose-connection! s))))))
