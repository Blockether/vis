(ns com.blockether.vis.internal.activity.presenter-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.internal.activity.core :as activity]
            [com.blockether.vis.internal.activity.event :as event]
            [com.blockether.vis.internal.activity.presenter :as presenter]
            [com.blockether.vis.contract.activity :as contract]
            [com.blockether.vis.contract.wire :as wire]
            [charred.api :as json]
            [lazytest.core :refer [defdescribe expect it]]))

(defn- result-view
  "A built-in presentation of `value` in the JSON shape Activity hands presenters."
  [details value]
  (presenter/result-presentation details (wire/->wire value)))

(defn result-fixture
  "Production-generated result views shared by Companion stories and TUI grid tests."
  [& [override-cases]]
  (let
    [path
     "src/com/blockether/vis/internal/activity/presenter.clj"

     cases
     [[:cat path "12:abc│ (defn greeting [name]\n13:def│   (str \"Hello \" name))" nil]
      [:patch path "patched presenter.clj"
       {:metadata
        {:target {:resolved path}
         :diff
         "@@ -12,2 +12,2 @@\n (defn greeting [name]\n-  (str \"Hi \" name))\n+  (str \"Hello \" name))"
         :lines {"added" 1 "removed" 1 "modified" 1}}}]
      [:grep "greeting"
       "grep 'greeting'  2 hits · 2 files\nsrc/greeting.clj  (1)\n  12:abc│ (defn greeting [name]\ntest/greeting_test.clj  (1)\n  8:def│ (is (= \"Hello Ada\" (greeting \"Ada\")))"
       nil]
      [:doc "activity"
       "# Activity\n\nOpen an operation to read its **retained result**.\n\n- Read opens the file.\n- Patch shows the applied changes."
       nil]
      [:council.publish "Activity review"
       {:title "Activity review"
        :entry_id 42
        :thread_id 42
        :ping ["reviewer"]
        :content "Read links to the file; Patch shows its **changes** after one disclosure."} nil]
      [:council.get "Activity review"
       {:title "Activity review"
        :entry_id 42
        :thread_id 42
        :ping ["reviewer"]
        :content "Read links to the file; Patch shows its **changes** after one disclosure."} nil]]

     ctx
     (event/context)

     events
     (mapcat (fn [[operation label result envelope]]
               (let [invocation
                     (event/invocation ctx nil)

                     details
                     {:operation operation
                      :label label
                      :args [label]
                      :activity (presenter/for-tool operation)
                      :presenter (if (= operation :patch) :patch :generic)
                      :classification (if (= operation :patch) :mutation :observation)}]

                 [(event/start-event ctx invocation details)
                  (event/terminal-event ctx
                                        invocation
                                        (assoc details
                                          :outcome :succeeded
                                          :result result
                                          :result-envelope envelope
                                          :started-at-ms (System/currentTimeMillis)))]))
             (or override-cases cases))]

    (-> (activity/replay events)
        (assoc :state :succeeded)
        activity/presentation
        (update :rows
                #(mapv (fn [i row]
                         (-> row
                             (assoc :id (str "result-" i)
                                    :duration-ms 0)
                             (dissoc :argument-key :read-key)))
                       (range)
                       %))
        wire/->wire)))

(defdescribe result-fixture-test
             (it "matches the shared result-view fixture and satisfies the portable contract"
                 (let [actual
                       (result-fixture)

                       expected
                       (json/read-json (slurp (io/resource
                                                "vis-contract/fixtures/activity-results.json")))]

                   (expect (contract/valid-projection? actual))
                   (expect (= expected actual)))))

(defdescribe
  summary-only-read-test
  (it "retains the file and range without copying arguments or file contents into Activity"
      (doseq [[text summary] [["12:abc│ private file content\n13:def│ more file content"
                               "src/example.clj · lines 12–13"] ["" "src/example.clj"]]]
        (let [row (get-in (result-fixture [[:cat "src/example.clj" text nil]]) ["rows" 0])]
          (expect (= {"headline" "Read" "summary" summary "content" []} (get row "presentation")))
          (expect (empty? (get row "evidence")))
          (expect (not (contains? row "result_summary")))
          (expect (not (str/includes? (pr-str row) "file content"))))))
  (it "declares end-only reads while preserving lifecycle, failures and cancellation"
      (let [declared (presenter/for-tool :cat)]
        (expect (true? (:summary-only declared)))
        (expect (false? (:show-start declared)))
        (doseq [outcome [:failed :cancelled]]
          (let [ctx (event/context)
                invocation (event/invocation ctx nil)
                details {:operation :cat
                         :presenter :generic
                         :activity declared
                         :label "src/example.clj"
                         :args ["src/example.clj" 12 13]
                         :classification :observation}
                started (event/start-event ctx invocation details)
                terminal (event/terminal-event ctx
                                               invocation
                                               (assoc details
                                                 :outcome outcome
                                                 :error (ex-info "Read refused" {})
                                                 :started-at-ms (System/currentTimeMillis)))
                row (first (:rows (activity/presentation (activity/replay [started terminal]))))]

            (expect (= :running (:status started)))
            (expect (false? (:show-start started)))
            (expect (not (contains? started :argument-summary)))
            (expect (= outcome (:status terminal)))
            (expect (= (name outcome) (:state row)))
            (expect (some #(= "error" (:kind %)) (:evidence row))))))))

(defdescribe summary-only-search-test
             (it "keeps only the search summary line, without arguments, matches or result evidence"
                 (let [text
                       (str "grep 'greeting'  2 hits · 2 files\n"
                            "src/greeting.clj  (1)\n"
                            "  12:abc│ (defn greeting [name]")

                       row
                       (get-in (result-fixture [[:grep "greeting" text nil]]) ["rows" 0])]

                   (expect (= {"headline" "Searched"
                               "summary" "grep 'greeting'  2 hits · 2 files"
                               "content" []}
                              (get row "presentation")))
                   (expect (empty? (get row "evidence")))
                   (expect (not (contains? row "result_summary")))
                   (expect (not (str/includes? (pr-str row) "defn greeting"))))))

(defdescribe
  fold-session-presentation-test
  (it "shows only the folded key and the removal estimate, never the gist or the budgets"
      (doseq [[text summary]
              [[(str
                  "folded through t1/i2 · estimated removal ~15k tokens · last input 42k measured "
                  "tokens · operating budget 70k · model limit 96k → private gist")
                "through t1/i2 · estimated removal ~15k tokens"]
               [(str "folded t1/i1 · removal estimate unavailable · provider net change pending in "
                     "request health after the next response")
                "t1/i1 · removal estimate unavailable"] ["folded t1/i1 → private gist" "t1/i1"]
               ["fold_session: nothing to fold — the key is a string" "Nothing to fold"]]]
        (let [row (get-in (result-fixture [[:fold_session "t1/i1" text nil]]) ["rows" 0])]
          (expect (= {"headline" "Folded steps" "summary" summary "content" []}
                     (get row "presentation")))
          (expect (not (contains? row "result_summary")))
          (expect (not (str/includes? (pr-str row) "private gist")))))))

(defdescribe
  compact-built-in-results-test
  (it "keeps a routine session outcome on the summary line"
      (doseq [[operation result summary] [[:update_goal {:goal_status "complete"} "Complete"]]]
        (let [view (get-in (result-fixture [[operation "" result nil]]) ["rows" 0 "presentation"])]
          (expect (contract/valid-presentation? view))
          (expect (= summary (get view "summary")))
          (expect (not (re-find #"\"type\" \"table\"" (pr-str view))))
          (expect (empty? (get view "content"))))))
  (it "names absent results instead of showing empty summaries or tables"
      (doseq [result [nil {} []]]
        (let [view (result-view {:operation :update_goal} result)]
          (expect (empty? (get view "content"))))))
  (it
    "keeps binding registration, start policy, failure and cancellation intact"
    (doseq [outcome [:failed :cancelled]]
      (let [ctx
            (event/context)

            invocation
            (event/invocation ctx nil)

            declared
            (presenter/for-tool :update_goal)

            details
            {:operation :update_goal
             :presenter :generic
             :activity declared
             :started-at-ms (System/currentTimeMillis)}

            start
            (event/start-event ctx invocation details)

            terminal
            (event/terminal-event ctx
                                  invocation
                                  (assoc details
                                    :outcome outcome
                                    :error (ex-info "Operation unavailable" {})))

            projection
            (activity/presentation (activity/replay [start terminal]))

            row
            (first (:rows projection))]

        (expect (false? (:show-start declared)))
        (expect (= (name outcome) (:state row)))
        (expect (contract/valid-projection? projection))))))

(defdescribe
  semantic-results-test
  (it "hides transport identifiers and redundant flags recursively"
      (let [view
            (result-view {:operation :council.publish}
                         {:title "Review"
                          :thread_id 258
                          :entry_id "secret-handle"
                          :content "Useful result"
                          :nested {:session_id "uuid" :name "Reviewer"}})

            body
            (pr-str (get view "content"))]

        (expect (not (re-find #"258|secret-handle|uuid|Review\"" body)))
        (expect (re-find #"Useful result" body))))
  (it "shows the command as headline and its output in one terminal block"
      (let [view (result-view {:operation :_bash-wait :label "internal"}
                              {:command "printf 'a b' && false"
                               :out "a\nb"
                               :exit 1
                               :id "handle-123"
                               :log_path "/private/log"
                               :status "exited"})]
        (expect (= "printf 'a b' && false" (get view "headline")))
        (expect (= "" (get view "summary")))
        (expect (not (contains? view "aside")))
        (expect (= "b" (get view "outcome")))
        (expect (= "failed" (get view "verdict")))
        (expect (= [{"type" "terminal"
                     "command" ["printf 'a b'" "&& false"]
                     "lines" [{"text" "a" "stream" "stdout"} {"text" "b" "stream" "stdout"}]
                     "exit" 1}]
                   (get view "content")))
        (expect (contract/valid-presentation? view))
        (expect (not (re-find #"handle-123|/private/log|internal|Exit code" (pr-str view))))))
  (it "shortens a long headline and keeps the whole command in the terminal block"
      (let [command
            (str "clojure -M:test --namespace com.blockether.vis.internal.activity.presenter-test"
                 " --namespace com.blockether.vis.internal.activity.core-test")

            view
            (result-view {:operation :bash} {:command command :exit 0 :status "exited"})]

        (expect (re-matches #".{80}…" (get view "headline")))
        (expect (= [command] (get-in view ["content" 0 "command"])))
        (expect (= "passed" (get view "verdict")))
        (expect (not (contains? view "aside")))))
  (it "shows at the edge only a stop that the verdict mark cannot say"
      ;; User request: the mark shows the exit state, so `exit N` is not repeated at the edge.
      (doseq [[value aside] [[{:exit 0 :status "exited"} nil]
                             [{:exit 1 :status "exited"} nil]
                             [{:exit 143 :status "stopped"} "stopped"]
                             [{:status "stopped" :timed_out true} "timed out"]
                             [{:status "failed"} "failed"]]]
        (expect (= aside (get (result-view {:operation :_bash-wait} (assoc value :command "npm test"))
                              "aside"))
                value))
      ;; A real session showed a passed mark on a server that still ran after its call returned.
      (let [view (result-view {:operation :bash} {:command "npm run dev" :status "running" :exit nil})]
        (expect (= "started" (get view "aside")))
        (expect (not (contains? view "verdict")))))
  (it
    "splits stages at top-level operators and keeps quoted operators inside a stage"
    (let [view (result-view
                 {:operation :bash}
                 {:command "rg 'a|b' src | sort; echo \"x && y\" || echo $(a | b) && 2>&1 cat >| f"
                  :status "exited"
                  :exit 0})]
      (expect (= ["rg 'a|b' src" "| sort" "; echo \"x && y\"" "|| echo $(a | b)" "&& 2>&1 cat >| f"]
                 (get-in view ["content" 0 "command"])))))
  (it "moves leading cd stages into the aside and writes the home directory as ~"
      (let [home
            (System/getProperty "user.home")

            view
            (result-view {:operation :bash}
                         {:command "cd apps/web && cd 'src' && npm test | tail -3"
                          :cwd (str home "/vis")
                          :out "ok\n\n"
                          :status "exited"
                          :exit 2})]

        (expect (= "npm test" (get view "headline")))
        (expect (= ["npm test" "| tail -3"] (get-in view ["content" 0 "command"])))
        (expect (= "~/vis/apps/web/src" (get view "aside")))
        (expect (= "ok" (get view "outcome")))))
  (it "writes the home directory as ~ in the command and its output"
      (let [home
            (System/getProperty "user.home")

            view
            (result-view
              {:operation :bash}
              {:command (str home "/vis-decisions/.venv/bin/python " home "/.vis/tmp/info.py")
               :cwd (str home "/vis-decisions")
               :err (str "  File \"" home "/vis-decisions/x.py\", line 1\nModuleNotFoundError")
               :status "exited"
               :exit 1})]

        (expect (= "~/vis-decisions/.venv/bin/python ~/.vis/tmp/info.py" (get view "headline")))
        (expect (= ["~/vis-decisions/.venv/bin/python ~/.vis/tmp/info.py"]
                   (get-in view ["content" 0 "command"])))
        (expect (= "  File \"~/vis-decisions/x.py\", line 1"
                   (get-in view ["content" 0 "lines" 0 "text"])))
        (expect (= "~/vis-decisions" (get view "aside")))))
  (it "removes terminal escapes, resolves redraws and marks stderr lines"
      (let [view (result-view {:operation :bash}
                              {:command "build"
                               :out "\u001b[32mok\u001b[0m\n10%\r50%\r100%\ttotal"
                               :err "boom\u0007"
                               :status "exited"
                               :exit 0})]
        (expect (= [{"text" "ok" "stream" "stdout"} {"text" "100%\ttotal" "stream" "stdout"}
                    {"text" "boom" "stream" "stderr"}]
                   (get-in view ["content" 0 "lines"])))
        (expect (contract/valid-presentation? view))))
  (it "keeps the end of long output and counts the earlier lines"
      (let [out
            (str/join "\n" (map #(str "line " %) (range 250)))

            view
            (result-view {:operation :bash} {:command "seq" :out out :status "exited" :exit 0})

            block
            (get-in view ["content" 0])]

        (expect (= 50 (get block "omitted_lines")))
        (expect (= 200 (count (get block "lines"))))
        (expect (= "line 50" (get-in block ["lines" 0 "text"])))
        ;; A success with more than one line has no outcome: its mark says that it passed.
        (expect (not (contains? view "outcome")))
        (expect (contract/valid-presentation? view))))
  ;; Every call on one handle reads as the same command, so a wait or a read in a later
  ;; block never looks like a second run.
  (it "gives every call on a handle the same command headline"
      (let [running
            {:command "npm test" :exit nil :status "running" :out "1\n2"}

            exited
            {:command "npm test" :exit 0 :status "exited" :out "1\n2"}

            view
            (fn [op value]
              (select-keys (result-view {:operation op} value) ["headline" "summary" "outcome"]))]

        (doseq [op [:bash :_bash-logs :_bash-wait :_bash-type]]
          (expect (= {"headline" "npm test" "summary" ""} (view op running))))
        (doseq [op [:_bash-wait :_bash-logs :_bash-stop]]
          (expect (= {"headline" "npm test" "summary" ""} (view op exited))))))
  (it "names the command without output plumbing and keeps it in the terminal block"
      (let [command
            "GH_PAGER=cat gh run list --limit 5 2>&1 | head -12"

            view
            (result-view {:operation :bash} {:command command :out "a\nb" :status "exited" :exit 0})]

        (expect (= "gh run list --limit 5" (get view "headline")))
        (expect (= ["GH_PAGER=cat gh run list --limit 5 2>&1" "| head -12"]
                   (get-in view ["content" 0 "command"])))))
  (it "takes an echoed exit code as the verdict and names the first error as the outcome"
      ;; A command that echoes its exit code exits 0 itself; the echoed code is what it reports.
      (let [view
            (result-view {:operation :bash}
                         {:command "npx tsc bad.ts 2>&1 | tail -15; echo EXIT=${PIPESTATUS[0]}"
                          :out "warning: slow\nbad.ts(1,7): error TS2322: no\nEXIT=1\n"
                          :status "exited"
                          :exit 0})]

        (expect (= "npx tsc bad.ts" (get view "headline")))
        (expect (= "failed" (get view "verdict")))
        (expect (not (contains? view "aside")))
        (expect (= "bad.ts(1,7): error TS2322: no" (get view "outcome")))
        (expect (= 0 (get-in view ["content" 0 "exit"])))
        (expect (contract/valid-presentation? view))))
  (it "names a running command by its command, not by a generic verb"
      (let [view ((:start (presenter/for-tool :bash)) {} ["cd web && npm test 2>&1 | tail -3"])]
        (expect (= "npm test" (get view "headline")))
        (expect (= "web" (get view "aside")))
        (expect (not (contains? view "verdict")))
        (expect (contract/valid-presentation? view))))
  (it "shows the output of a success only when it is one line, and says when a failure has none"
      (let [outcome
            (fn [value]
              (get (result-view {:operation :bash} (merge {:command "run" :status "exited"} value))
                   "outcome"))]

        (expect (= "656c76e82" (outcome {:exit 0 :out "656c76e82\n"})))
        (expect (nil? (outcome {:exit 0})))
        (expect (nil? (outcome {:exit 0 :out "a\nb\n"})))
        (expect (= "no output" (outcome {:exit 1})))))
  (it "shows the directory only away from the workspace root, as a path from that root"
      ;; User request: the same root directory on each row is noise.
      (let [aside
            (fn [command cwd]
              (get (result-view {:operation :bash :workspace-root "/work/vis"}
                                {:command command :cwd cwd :status "exited" :exit 0})
                   "aside"))]

        (expect (nil? (aside "npm test" "/work/vis")))
        (expect (= "apps/web" (aside "cd apps/web && npm test" "/work/vis")))
        (expect (= "/work/vis-docs" (aside "npm test" "/work/vis-docs")))))
  (it "does not invent an exit code that the command did not report"
      (let [view (result-view {:operation :_bash-wait}
                              {:command "sleep 10" :exit nil :status "exited"})]
        (expect (= "sleep 10" (get view "headline")))
        (expect (not (contains? (get-in view ["content" 0]) "exit")))
        (expect (not (contains? view "verdict")))))
  (it "does not turn a publish receipt identifier into expandable content"
      (expect (= [] (get (result-view {:operation :council.publish} 279) "content")))))

(defdescribe
  council-activity-test
  (it "shows both IDs and the complete Council publication"
      (let [body
            (apply str (repeat 200 "Full **message**.\n"))

            entry
            {:title "Internal title"
             :content body
             :entry_id 42
             :thread_id 42
             :group_id "internal-group"
             :author_session_id "internal-author"
             :created_at 1789503371213
             :source "host"
             :source_ref {:session_id "internal-author"}
             :ping ["internal-recipient"]
             :reply_required true
             :replies [{:session_id "internal-recipient" :state "pending"}]}]

        (doseq [value [entry (wire/->wire entry)]]
          (let [view (result-view {:operation :council.publish} value)]
            (expect (= {"headline" "Published Council message"
                        "summary" "Message 42 · Thread 42"
                        "content" [{"type" "markdown" "text" body}]}
                       view))
            (expect (contract/valid-projection? (result-fixture [[:council.publish "" value
                                                                  nil]])))))))
  (it "distinguishes a reply ID from its thread with native and wire keys"
      (let [entry {:entry_id 43 :thread_id 42 :content "Reply"}]
        (doseq [value [entry (wire/->wire entry)]
                operation [:council.publish :council.get :council.read]]

          (let [view (result-view {:operation operation}
                                  (if (= operation :council.read) {:entries [value]} value))]
            (expect (= "Message 43 · Thread 42"
                       (if (= operation :council.read)
                         (get-in view ["sections" 0 "summary"])
                         (get view "summary"))))))))
  (it "keeps both IDs when a message has no body"
      (doseq [operation [:council.publish :council.get]]
        (let [view (result-view {:operation operation} {:entry_id 43 :thread_id 42 :content ""})]
          (expect (empty? (get view "content"))))))
  (it "shows both IDs and the Council message body"
      (let [view (result-view
                   {:operation :council.get}
                   {:title "Review"
                    :content "Tests **passed**."
                    :entry_id 42
                    :thread_id 42
                    :group_id "internal-group"
                    :created_at 1789470180407
                    :source "host"
                    :source_ref {:session_id "internal-author"}
                    :ping ["internal-recipient"]
                    :reply_required true
                    :replies [{:session_id "internal-recipient" :state "pending"}
                              {:session_id "internal-other" :state "replied" :reply_entry_id 43}]})]
        (expect (= {"headline" "Read Council message"
                    "summary" "Message 42 · Thread 42"
                    "content" [{"type" "markdown" "text" "Tests **passed**."}]}
                   view))))
  (it
    "summarizes pages and keeps each read message behind its own disclosure"
    (let [value
          {:entries
           [{:title "Review" :content "Full **message**." :created_at 1 :entry_id 42 :thread_id 41}]
           :after 42
           :has_more true}

          view
          (result-view {:operation :council.read} value)]

      (expect (empty? (get view "content")))
      (expect (= [{"headline" "Review"
                   "summary" "Message 42 · Thread 41"
                   "content" [{"type" "markdown" "text" "Full **message**."}]}]
                 (get view "sections")))))
  (it "uses one compact table for member and thread lists"
      (doseq [[operation value summary columns rows]
              [[:council.members
                [{:session_id "internal-member" :title "Reviewer" :state "running"}] "1 member"
                ["Member" "State"] [["Reviewer" "Running"]]]
               [:council.threads
                {:entries [{:thread_id 42 :title "Review" :created_at 1}] :after 42 :has_more false}
                "1 thread" ["Thread"] [["Review"]]]]]
        (let [view (result-view {:operation operation} value)]
          (expect (= summary (get view "summary")))
          (expect (= [{"type" "table" "columns" columns "rows" rows}] (get view "content"))))))
  (it "names empty Council results instead of exposing empty envelopes"
      (doseq [[operation value _]
              [[:council.members [] "No active members"]
               [:council.threads {:entries [] :after 0 :has_more false} "No threads"]
               [:council.read {:entries [] :after 0 :has_more false} "No messages"]]]
        (let [view (result-view {:operation operation} value)]
          (expect (empty? (get view "content")))
          (expect (empty? (get view "sections"))))))
  (it "retains full message bodies without reply metadata with wire keys"
      (let [body
            (apply str (repeat 200 "Full **message**.\n"))

            value
            {"content" body
             "reply_to" 42
             "replies" [{"state" "delivered"} {"state" "interrupted"} {"state" "unavailable"}]}

            view
            (result-view {:operation :council.get} value)]

        (expect (= "" (get view "summary")))
        (expect (= [{"type" "markdown" "text" body}] (get view "content")))
        (expect (contract/valid-projection? (result-fixture [[:council.get "" value nil]]))))))

(defdescribe
  managed-agent-presentation-test
  (it "keeps child answers out of new and historical team presentations"
      (let [record {:session_id "internal-child" :status "completed"
                    :answer "Private child answer" :iterations_used 2}
            projection (result-fixture [[:council.run "" [record] nil]
                                        [:council.wait "" [record] nil]])
            [launch wait] (map #(get % "presentation") (get projection "rows"))]
        (expect (contract/valid-projection? projection))
        (expect (= "1 subagent" (get launch "summary")))
        (expect (empty? (get launch "sections")))
        (expect (= "Completed · 2 iterations" (get-in wait ["sections" 0 "summary"])))
        (expect (not (re-find #"Private child answer|internal-child" (pr-str [launch wait]))))))
  (it "shows meaningful empty and populated status counts"
      (doseq [[value expected]
              [[[] "No subagents"]
               [[{:session_id "a" :status "completed"} {:session_id "b" :status "running"}
                 {:session_id "c" :status "completed"}] "2 completed · 1 running"]]]
        (expect (= expected (get (result-view {:operation :council.wait} value) "summary")))))
  (it
    "keeps all agent result views valid and shows open questions"
    (let [projection
          (result-fixture
            [[:council.wait "" [{:session_id "child" :status "asking" :question "Which file?"}] nil]
             [:council.wait "" [{:session_id "child" :status "failed"}] nil]
             [:council.cancel "" [{:session_id "child" :status "cancelled"}] nil]
             [:council.ask "" "Use the parser file." nil] [:council.ask "" nil nil]
             [:council.extend ""
              [{:session_id "child" :status "completed" :iteration_budget 20 :iterations_used 10}]
              nil]
             [:council.resume ""
              [{:session_id "child"
                :status "asking"
                :question "Budget request"
                :budget_request {:iterations 10 :reason "More files"}}] nil]
             [:council.ask_budget "" {:granted 10 :iteration_budget 20 :reply "Granted"} nil]
             [:council.ask_budget "" {:granted 0 :iteration_budget 10 :reply "Denied: stop."} nil]
             [:council.ask_budget "" nil nil]
             [:council.grant "" [{:session_id "child" :status "running" :files {:write ["/a"]}}]
              nil]
             [:council.ask_files ""
              {:granted true :files {:write ["/a"]} :reply "Granted: write /a."} nil]
             [:council.ask_files ""
              {:granted false
               :files {:write ["/a"]}
               :missing ["/b" "/c"]
               :reply "Granted: write /a."} nil]
             [:council.ask_files "" {:granted false :missing ["/b"] :reply "Denied: no."} nil]
             [:council.ask_files "" {:granted false :missing ["/b"] :reply nil} nil]
             [:council.result "" {:text "All 42 tests pass" :outcome "passed"} nil]
             [:council.result "" {:text "Found the cause"} nil]])]
      (expect (contract/valid-projection? projection))
      (let [views (mapv #(get % "presentation") (get projection "rows"))]
        (expect (= ["1 asking" "1 failed" "Cancelled" "Parent replied" "No reply"
                    "Budget now 20 iterations" "1 asking" "Granted 10 iterations"
                    "No iterations granted" "No reply" "Grant now write 1 rule" "Files granted"
                    "2 files not granted" "1 file not granted" "No reply"
                    "Passed · All 42 tests pass" "Found the cause"]
                   (mapv #(get % "summary") views)))
        ;; A control of one agent is one line: the team rows in the turn show the agent.
        (expect (every? #(empty? (get-in views [% "sections"])) [2 5 10]))
        (expect (= "Which file?" (get-in views [0 "sections" 0 "headline"])))
        (expect (= [] (get-in views [0 "sections" 0 "content"])))
        (expect (= [{"type" "markdown" "text" "Use the parser file."}]
                   (get-in views [3 "content"])))
        (expect (not (re-find #"child|Session|Parent:" (pr-str views)))))))
  (it
    "preserves failures and cancellation across every Council binding"
    (doseq [operation
            [:council.publish :council.get :council.read :council.threads :council.members
             :council.run :council.wait :council.cancel :council.ask :council.resume :council.extend
             :council.deny :council.ask_budget :council.grant :council.ask_files :council.result]

            outcome
            [:failed :cancelled]]

      (let [ctx
            (event/context)

            invocation
            (event/invocation ctx nil)

            details
            {:operation operation
             :presenter :generic
             :activity (presenter/for-tool operation)
             :started-at-ms (System/currentTimeMillis)}

            start
            (event/start-event ctx invocation details)

            terminal
            (event/terminal-event ctx
                                  invocation
                                  (assoc details
                                    :outcome outcome
                                    :error (ex-info "Agent request refused" {})))

            projection
            (activity/presentation (activity/replay [start terminal]))

            row
            (first (:rows projection))]

        (expect (= (name outcome) (:state row)))
        (expect (contract/valid-projection? projection))))))

(defdescribe
  legacy-read-session-activity-test
  (it "decodes the retained Read session projection without a live presenter"
      (let [saved (-> (io/resource "vis-contract/fixtures/activity-read-session.json")
                      slurp
                      json/read-json)
            row (first (:rows (contract/from-wire saved)))]
        (expect (= "read_session" (:operation row)))
        (expect (= (get-in saved ["rows" 0 "presentation"])
                   (wire/->wire (:presentation row)))))))

(defdescribe
  automation-activity-test
  (it
    "keeps the error of a failed or cancelled automation call of an old session"
    (doseq [op
            [:automations.create :automations.list :automations.run]

            outcome
            [:failed :cancelled]]

      (let [ctx
            (event/context)

            invocation
            (event/invocation ctx nil)

            details
            {:operation op
             :presenter :generic
             :activity (presenter/for-tool op)
             :started-at-ms (System/currentTimeMillis)
             :args []
             :classification :observation}

            terminal
            (event/terminal-event ctx
                                  invocation
                                  (assoc details
                                    :outcome outcome
                                    :error (ex-info "Automation a-1 was not found" {})))

            projection
            (activity/presentation (activity/replay [(event/start-event ctx invocation details)
                                                     terminal]))

            row
            (first (:rows projection))]

        (expect (contract/valid-projection? projection))
        (expect (= (name outcome) (:state row)))
        (expect (= "Automation a-1 was not found" (:error-summary row)))))))
