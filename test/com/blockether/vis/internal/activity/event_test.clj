(ns com.blockether.vis.internal.activity.event-test
  (:require [com.blockether.vis.internal.activity.event :as event]
            [com.blockether.vis.internal.activity.presenter :as presenter]
            [com.blockether.vis.contract.wire :as wire]
            [clojure.string :as string]
            [lazytest.core :refer [defdescribe expect it]]))

(defdescribe start-visibility-contract-test
             (it "allows only boolean start visibility and never suppresses a terminal"
                 (let [ctx
                       (event/context)

                       invocation
                       (event/invocation ctx nil)

                       details
                       {:operation :custom.lookup
                        :presenter :generic
                        :activity {:headline "Read record" :show-start false}}

                       start
                       (event/start-event ctx invocation details)]

                   (expect (false? (event/visible-event? start)))
                   (expect (event/visible-event? (dissoc start :show-start)))
                   (doseq [value [nil "false" 0]]
                     (expect (= "start visibility must be boolean"
                                (event/event-error (assoc start :show-start value)))))
                   (expect (event/visible-event? (assoc start :phase :terminal))))))

(defdescribe
  refused-start-presentation-test
  ;; Regression, user report: a presentation the contract refuses reached `checked`, so the
  ;; tool call itself failed and its command never ran. A terminal event already drops such a
  ;; presentation; the start phase keeps the plain row text and still validates the rest.
  (it "drops a start presentation the contract refuses"
      (let [ctx
            (event/context)

            invocation
            (event/invocation ctx nil)

            command
            "echo \"\bvis\b\""

            details
            {:operation :bash
             :presenter :bash
             :activity {:start (fn [_ _]
                                 {:headline command :summary "" :content []})}
             :args [command]}

            start
            (event/start-event ctx invocation details)]

        (expect (nil? (event/event-error start)))
        (expect (= :start (:phase start)))
        (expect (nil? (:presentation start)))
        (expect (nil? (:presentation (event/start-event ctx
                                                        invocation
                                                        (update details :activity dissoc :start)))))
        (expect (= "malformed invocation id"
                   (event/event-error (assoc start :invocation-id "not-a-uuid"))))
        (expect (= "unknown lifecycle phase" (event/event-error (assoc start :phase :middle))))))
  (it "drops a start presentation the contract cannot check"
      ;; Regression, verifier report: a tally count past `long` made the bounds walk throw
      ;; before the tool ran, so an unchecked presentation blocked the call.
      (let [ctx
            (event/context)

            invocation
            (event/invocation ctx nil)

            unbounded
            {:headline "Checked the tally"
             :summary "one tally"
             :content [{:type :tally
                        :segments [{:label "passed" :count 9223372036854775808N :tone "ok"}]
                        :total 1}]}

            start
            (event/start-event ctx
                               invocation
                               {:operation :bash
                                :presenter :bash
                                :activity {:start (fn [_ _]
                                                    unbounded)}
                                :args ["echo"]})]

        (expect (nil? (event/event-error start)))
        (expect (nil? (:presentation start)))
        (expect (= :start (:phase start)))))
  (it "drops a start presenter that throws"
      (let [ctx
            (event/context)

            invocation
            (event/invocation ctx nil)

            details
            {:operation :bash
             :presenter :bash
             :activity {:start (fn [_ _]
                                 (throw (ex-info "presenter failed" {})))}
             :args ["echo"]}

            start
            (event/start-event ctx invocation details)]

        (expect (nil? (event/event-error start)))
        (expect (nil? (:presentation start))))))

(defdescribe
  shell-activity-event-test
  (it "shows command control characters as text in start and terminal events"
      (doseq [[command shown aside]
              [["echo \"\bvis\b\"" "echo \"\\x08vis\\x08\"" nil]
               ["echo \"\btoken=fixture\"" "echo \"\\x08token=[REDACTED]\"" nil]
               ["cd \"dir\b\" && pwd" "pwd" "dir\\x08"]]]
        (let [ctx
              (event/context)

              invocation
              (event/invocation ctx nil)

              details
              {:operation :bash
               :presenter :bash
               :activity (presenter/for-tool :bash)
               :label command
               :args [command]
               :started-at-ms (System/currentTimeMillis)
               :outcome :succeeded
               :result {"command" command "status" "exited" "exit" 0}}

              start
              (event/start-event ctx invocation details)

              terminal
              (event/terminal-event ctx invocation details)]

          (doseq [row [start terminal]]
            (expect (nil? (event/event-error row)))
            (expect (= shown (get-in row [:presentation "headline"])))
            (expect (= aside (get-in row [:presentation "aside"])))
            (expect (= [shown] (get-in row [:presentation "content" 0 "command"]))))))))

(defdescribe
  compact-activity-paths-test
  (let [home
        (System/getProperty "user.home")

        project
        (str home "/activity-project")

        path
        (str project "/src/example.clj")

        sibling
        (str home "/activity-project-other/src/example.clj")

        ctx
        (event/context)

        invocation
        (event/invocation ctx nil)

        details
        {:operation :cat
         :presenter :generic
         :workspace-root project
         :label path
         :args [path]
         :activity (presenter/for-tool :cat)
         :started-at-ms (System/currentTimeMillis)
         :outcome :succeeded}]

    (it "compacts start, success and failure labels without changing argument identity"
        (let [start
              (event/start-event ctx invocation details)

              original
              (event/start-event ctx invocation (dissoc details :workspace-root))

              success
              (event/terminal-event ctx
                                    invocation
                                    (assoc details :result "1:abc│ /absolute/source/literal"))

              failure
              (event/terminal-event ctx
                                    invocation
                                    (assoc details
                                      :outcome :failed
                                      :error (ex-info (str "Cannot read " path) {})))]

          (expect (= "src/example.clj" (:label start)))
          (expect (= "src/example.clj" (get-in start [:presentation "summary"])))
          (expect (= (:argument-key original) (:argument-key start)))
          (expect (= "src/example.clj · lines 1–1" (get-in success [:presentation "summary"])))
          (expect (= "Cannot read src/example.clj" (:error-summary failure)))
          (expect (= [path] (:args details)))))
    (it "handles directory roots, spaces and prefix lookalikes without blank labels"
        (doseq [[input expected]
                [[project "."] [(str project "/") "."] [home "~"] [(str home "/") "~"]
                 ["~/activity-project/src/example.clj" "src/example.clj"]
                 [(str project "/folder name/żółć.clj") "folder name/żółć.clj"]
                 [(str home "-other/project/file") (str home "-other/project/file")]
                 [(str "/cache" path) (str "/cache" path)]]]
          (let [view {"headline" "Check files" "summary" input "content" []}]
            (expect (= expected
                       (get-in (event/content-event ctx invocation details view)
                               [:presentation "summary"]))))))
    (it "accepts native and normalized Windows separators in workspace paths"
        (doseq [[input expected] [["C:\\Users\\example\\work\\src\\example.clj" "src\\example.clj"]
                                  ["C:/Users/example/work/src/example.clj" "src/example.clj"]
                                  ["C:\\Users\\example\\work\\" "."]]]
          (expect (= expected
                     (get-in (event/content-event
                               ctx
                               invocation
                               (assoc details :workspace-root "C:\\Users\\example\\work")
                               {"headline" "Check files" "summary" input "content" []})
                             [:presentation "summary"])))))
    (it
      "compacts authored sections, headings, text and table cells but preserves source and links"
      (let [literal
            (str "cat " path)

            url
            (str "https://gateway.example.com" path)

            view
            {"headline" "Listed directories"
             "summary" (str project " · " sibling)
             "content" [{"type" "code" "text" literal}
                        {"type" "markdown" "text" (str "[source](" url ")")}
                        {"type" "text" "text" (str "File: `" path "` · " url)}]
             "sections" [{"headline" path
                          "summary" "1 file"
                          "content" [{"type" "heading" "text" sibling}
                                     {"type" "table"
                                      "columns" ["Path"]
                                      "rows" [[path] [sibling] ["/opt/external/example.clj"]]}]}]}

            public
            (:presentation (event/content-event ctx invocation details view))]

        (expect (= ". · ~/activity-project-other/src/example.clj" (get public "summary")))
        (expect (= "src/example.clj" (get-in public ["sections" 0 "headline"])))
        (expect (= "~/activity-project-other/src/example.clj"
                   (get-in public ["sections" 0 "content" 0 "text"])))
        (expect (= [["src/example.clj"] ["~/activity-project-other/src/example.clj"]
                    ["/opt/external/example.clj"]]
                   (get-in public ["sections" 0 "content" 1 "rows"])))
        (expect (= literal (get-in public ["content" 0 "text"])))
        (expect (= (get-in view ["content" 1]) (get-in public ["content" 1])))
        (expect (= (str "File: `src/example.clj` · " url) (get-in public ["content" 2 "text"])))
        (expect (= path (get-in view ["sections" 0 "headline"])))))
    (it "compacts every built-in and custom renderer at the common event boundary"
        (doseq [operation [:ls :cat :grep :patch :bash :custom.method]]
          (let [result {"path" path}
                terminal (event/terminal-event ctx
                                               invocation
                                               (assoc details
                                                 :operation operation
                                                 :result result
                                                 :activity {:headline "Check files"
                                                            :render (fn [_ value]
                                                                      {"headline" "Checked files"
                                                                       "summary" (get value "path")
                                                                       "content" []})}))]

            (expect (= "src/example.clj" (get-in terminal [:presentation "summary"])))
            (expect (not (:result-truncated terminal)))
            (expect (= path (get result "path"))))))))

(defdescribe unregistered-result-presentation-test
             (it "never invents a result view for a tool without an authored presentation"
                 (let [ctx
                       (event/context)

                       terminal
                       (event/terminal-event ctx
                                             (event/invocation ctx nil)
                                             {:operation :custom.lookup
                                              :presenter :generic
                                              :started-at-ms (System/currentTimeMillis)
                                              :outcome :succeeded
                                              :result {:records [1 2 3]}})]

                   (expect (nil? (:presentation terminal)))
                   (expect (= {"records" [1 2 3]} (wire/parse-json (:result-summary terminal)))))))

(defdescribe
  result-presentation-test
  (let [terminal (fn [operation result]
                   (let [ctx (event/context)]
                     (event/terminal-event ctx
                                           (event/invocation ctx nil)
                                           {:operation operation
                                            :presenter :generic
                                            :activity (presenter/for-tool operation)
                                            :args ["src/example.clj"]
                                            :label "src/example.clj"
                                            :started-at-ms (System/currentTimeMillis)
                                            :outcome :succeeded
                                            :result result})))]
    (it "retains a read's line range without sending the file contents"
        (let [result (terminal :cat "40:abc│ (def value 1)\n41:000│ ")
              presentation (:presentation result)]

          (expect (= "Read" (get presentation "headline")))
          (expect (= "src/example.clj · lines 40–41" (get presentation "summary")))
          (expect (empty? (get presentation "content")))
          (expect (not (contains? result :result-summary)))
          (expect (not (string/includes? (pr-str result) "def value")))))
    (it "renders documentation and structured tool output instead of invocation parameters"
        (expect (= "markdown"
                   (get-in (terminal :doc "# Guide\n\n**Read this**")
                           [:presentation "content" 0 "type"])))
        (let [result (terminal
                       :apropos
                       {:matches 3 :output "Expected 2\nActual 1" :api_key "fixture-secret"})
              text (wire/json-str (:presentation result))]

          (expect (string/includes? text "Expected 2"))
          (expect (string/includes? text "[REDACTED]"))
          (expect (not (string/includes? text "fixture-secret")))
          (expect (not (string/includes? text "src/example.clj")))))
    ;; #218: complete content is evidence, not the bounded diagnostic summary.
    (it "retains long result bodies without marking complete presentations truncated"
        (let [body (apply str (repeat 30000 "x"))
              result (terminal :doc body)]

          (expect (= body (get-in result [:presentation "content" 0 "text"])))
          (expect (not (:result-truncated result)))
          (expect (nil? (event/event-error result)))))))

(defdescribe
  token-usage-redaction-test
  ;; #230: telemetry names contain "token", but their numeric counts are public.
  (let [usage
        {"input_tokens" 1201
         "input_cache_read_tokens" 1002
         "input_cache_write_tokens" 103
         "input_regular_tokens" 96
         "output_reasoning_tokens" 45
         "output_tokens" 67
         "total_tokens" 1268}

        credentials
        {"access_token" 123456
         "custom_tokens" 654321
         :auth/output_tokens 789012
         "input_tokens_secret" 890123
         "api_key" "fixture-credential"
         "input_tokens" "fixture-credential"}]

    (it "preserves exact numeric usage keys while keeping other credentials private"
        (doseq [key-fn [identity keyword symbol #(keyword (string/replace % "_" "-"))]]
          (let [metrics (into {}
                              (map (fn [[k v]]
                                     [(key-fn k) v]))
                              usage)]
            (expect (= {"usage" [metrics]} (event/redact {"usage" [metrics]})))))
        (expect (= (zipmap (keys credentials) (repeat "[REDACTED]")) (event/redact credentials)))
        (expect (= "access_token=[REDACTED]" (event/redact "access_token=fixture-credential"))))
    (it
      "preserves usage in bounded summaries and the result-to-presentation boundary"
      (let [ctx
            (event/context)

            captured
            (atom nil)

            raw
            {"cost" usage "nested" credentials}

            details
            {:operation :read_session
             :presenter :generic
             :started-at-ms 0
             :outcome :succeeded
             :args [usage]
             :result raw
             :activity {:headline "Read session"
                        :render (fn [_ public]
                                  (reset! captured public)
                                  {"headline" "Read session"
                                   "summary" "Usage"
                                   "content" [{"type" "table"
                                               "columns" ["Metric" "Count"]
                                               "rows" (mapv (fn [[k v]]
                                                              [k (str v)])
                                                            (get public "cost"))}]})}}

            start
            (event/start-event ctx (event/invocation ctx nil) details)

            terminal
            (event/terminal-event ctx (event/invocation ctx nil) details)]

        (expect (= usage (get @captured "cost")))
        ;; Presenters read JSON member names, so the boundary renames keys after redaction.
        (expect (= (wire/->wire (event/redact credentials)) (get @captured "nested")))
        (doseq [text
                [(:argument-summary start) (:result-summary terminal)
                 (wire/json-str (:presentation terminal))]

                [_ value]
                usage]

          (expect (string/includes? text (str value))))
        (expect (not (string/includes? (pr-str terminal) "fixture-credential")))
        (expect (nil? (event/event-error terminal)))))))

(defdescribe
  aggregate-token-redaction-test
  ;; #230: read_session usage totals have a fixed numeric token-counter shape.
  (let [tokens
        {"input" 1201 "cached" 1002 "uncached" 96 "cache_created" 103 "output" 67 "reasoning" 45}]
    (it
      "preserves only the complete numeric aggregate shape through every event view"
      (doseq [key-fn [identity keyword #(keyword (string/replace % "_" "-"))]]
        (let [counts (into {}
                           (map (fn [[k v]]
                                  [(key-fn k) v]))
                           tokens)
              value {(key-fn "tokens") counts}
              captured (atom nil)
              ctx (event/context)
              details {:operation :read_session
                       :presenter :generic
                       :started-at-ms 0
                       :outcome :succeeded
                       :args [value]
                       :result value
                       :activity {:headline "Read session"
                                  :render (fn [_ public]
                                            (reset! captured public)
                                            {"headline" "Read session"
                                             "summary" "Usage"
                                             "content" [{"type" "table"
                                                         "columns" ["Count"]
                                                         "rows" (mapv #(vector (str %))
                                                                      (vals (get public
                                                                                 "tokens")))}]})}}
              start (event/start-event ctx (event/invocation ctx nil) details)
              terminal (event/terminal-event ctx (event/invocation ctx nil) details)]

          (expect (= value (event/redact value)))
          (expect (= (wire/->wire value) @captured))
          (doseq [text [(:argument-summary start) (:result-summary terminal)
                        (wire/json-str (:presentation terminal))]
                  n (vals tokens)]

            (expect (string/includes? text (str n))))
          (expect (nil? (event/event-error terminal))))))
    (it "rejects credential containers, extra fields, missing fields and nonnumeric counters"
        (doseq [value ["fixture-credential" 123456 {} {"access" 123456}
                       (assoc tokens "access_token" 123456)
                       (assoc tokens "input" "fixture-credential") (dissoc tokens "reasoning")
                       (-> tokens
                           (dissoc "input")
                           (assoc :auth/input 1201))]]
          (expect (= {"tokens" "[REDACTED]"} (event/redact {"tokens" value}))))
        (expect (= {:auth/tokens "[REDACTED]"} (event/redact {:auth/tokens tokens}))))))

(defdescribe
  complete-result-presentation-test
  (it "passes every nested Python build field to the renderer and retains large content"
      ;; #218: even nine nested records exceeded the old 128-node public-view budget.
      (let [ctx
            (event/context)

            builds
            (mapv (fn [n]
                    {"__vis_object__" "ChangeBuild"
                     "__vis_attrs__" (into {"number" n "api_key" "fixture-secret"}
                                           (map (fn [i]
                                                  [(str "field_" i) (str n "-" i)]))
                                           (range 20))})
                  (range 9))

            result
            {"__vis_object__" "ChangeBuilds" "__vis_attrs__" {"change" 24206 "builds" builds}}

            public
            (atom nil)

            body
            (apply str (repeat 300000 "x"))

            blocks
            (vec (concat [{"type" "table"
                           "columns" ["Build" "Result"]
                           "rows" (mapv (fn [n]
                                          [(str n) (str n "-19")])
                                        (range 9))} {"type" "code" "text" body}]
                         (repeat 40 {"type" "text" "text" "Complete detail"})))

            view
            {"headline" "Find builds for review" "summary" "9 builds" "content" blocks}

            terminal
            (event/terminal-event ctx
                                  (event/invocation ctx nil)
                                  {:operation :jenkins.for_change
                                   :presenter :generic
                                   :started-at-ms (System/currentTimeMillis)
                                   :outcome :succeeded
                                   :result result
                                   :activity {:render (fn [_ value]
                                                        (reset! public value)
                                                        view)}})]

        (expect (= 9 (count (get @public "builds"))))
        (expect (= "8-19" (get-in @public ["builds" 8 "field_19"])))
        (expect (= "[REDACTED]" (get-in @public ["builds" 8 "api_key"])))
        (expect (not (string/includes? (pr-str @public) "__vis_")))
        (expect (= view (:presentation terminal)))
        (expect (not (:result-truncated terminal)))
        (expect (nil? (event/event-error terminal))))))

(defn- argument-start
  [ctx args]
  (event/start-event ctx
                     (event/invocation ctx nil)
                     {:operation :grep :presenter :generic :args args}))

(defdescribe
  argument-identity-test
  (it "reports portable arguments as JSON text"
      (let [args [{:query ["needle"] :paths nil}]
            start (argument-start (event/context) args)]
        (expect (= (wire/->wire args) (wire/parse-json (:argument-summary start))))
        (expect (nil? (event/event-error start)))))
  (it "identifies complete argument tuples independently of map insertion order"
      (let [ctx
            (event/context)

            args
            [(array-map :query ["needle"] :paths ["src" "test"])]

            key-of
            #(:argument-key (argument-start ctx %))

            identity
            (key-of args)]

        (expect (string? identity))
        (expect (boolean (and identity (re-matches #"[0-9a-f]{64}" identity))))
        (expect (= identity (key-of [(array-map :paths ["src" "test"] :query ["needle"])])))
        (expect (not= identity (key-of [{:query ["other"] :paths ["src" "test"]}])))
        (expect (not= identity (key-of [{:query ["needle"] :paths ["test" "src"]}])))
        (expect (= (key-of []) (key-of [])))
        (expect (= 5 (count (set (map key-of [[1] ["1"] [1.0] [true] [nil]])))))))
  (it
    "distinguishes arguments beyond their visible preview and keeps private values off the wire"
    (let [ctx
          (event/context)

          prefix
          (apply str (repeat (inc event/max-summary-bytes) "x"))

          a
          (argument-start ctx [{:query (str prefix "a") :password "fixture-first"}])

          b
          (argument-start ctx [{:query (str prefix "b") :password "fixture-first"}])

          c
          (argument-start ctx [{:query (str prefix "a") :password "fixture-second"}])]

      (expect (every? :argument-key [a b c]))
      (expect (= 3 (count (set (map :argument-key [a b c])))))
      ;; The gateway caps printing at 10 levels and 100 items for its logs. The
      ;; Companion grouped two council.run calls as one when they differed only there.
      (binding [*print-level*
                10

                *print-length*
                100]

        (let [key-of #(:argument-key (argument-start ctx %))]
          (expect (not= (key-of [{"a" {"b" {"c" 1}}}]) (key-of [{"a" {"b" {"c" 2}}}])))
          (expect (not= (key-of [(conj (vec (range 110)) 1)])
                        (key-of [(conj (vec (range 110)) 2)])))))
      (doseq [public [a b c]]
        (expect (nil? (event/event-error public)))
        (expect (not (string/includes? (wire/json-str public) "fixture-first")))
        (expect (not (string/includes? (wire/json-str public) "fixture-second"))))))
  (it "scopes identities to one block and refuses incomplete or opaque arguments"
      (let [a
            (argument-start (event/context) [{:query "needle"}])

            b
            (argument-start (event/context) [{:query "needle"}])]

        (expect (some? (:argument-key a)))
        (expect (not= (:argument-key a) (:argument-key b))))
      (doseq [args [[(repeat 1)] [(apply str (repeat (inc event/max-detail-bytes) "x"))]
                    [{"__vis_callable__" "callback-1"}] [(Object.)]]]
        (expect (nil? (:argument-key (argument-start (event/context) args)))))))

(defdescribe
  read-identity-test
  (it "identifies cat targets independently of ranges without weakening argument equality"
      (let [ctx
            (event/context)

            start
            (fn [context operation args]
              (event/start-event context
                                 (event/invocation context nil)
                                 {:operation operation :presenter :observation :args args}))

            a
            (start ctx :cat ["src/example.clj" 1 10])

            b
            (start ctx :cat ["src/example.clj" 20 30])]

        (expect (some? (:read-key a)))
        (expect (= (:read-key a) (:read-key b)))
        (expect (not= (:argument-key a) (:argument-key b)))
        (expect (not= (:read-key a) (:read-key (start ctx :cat ["src/other.clj" 1 10]))))
        (expect (not= (:read-key a)
                      (:read-key (start (event/context) :cat ["src/example.clj" 1 10]))))
        (expect (nil? (:read-key (start ctx :grep ["src/example.clj" 1 10]))))
        (doseq [target [nil "" "  " "bad\u0000path" 42 :path {:path "src/example.clj"} (Object.)
                        (apply str (repeat (inc event/max-detail-bytes) "x"))]]
          (expect (nil? (:read-key (start ctx :cat [target 1 10])))))
        (expect (nil? (:read-key (start ctx :cat []))))))
  (it
    "distinguishes complete targets when display paths are redacted or truncated"
    (let [ctx
          (event/context)

          start
          (fn [path]
            (event/start-event
              ctx
              (event/invocation ctx nil)
              {:operation :cat :presenter :observation :args [path 1 5] :label path}))

          prefix
          (apply str (repeat (inc event/max-summary-bytes) "x"))

          a
          (start (str prefix "a"))

          b
          (start (str prefix "b"))

          c
          (start "password=fixture-first")

          d
          (start "password=fixture-second")]

      (expect (= (:label a) (:label b)))
      (expect (= (:label c) (:label d)))
      (expect (= 4 (count (set (map :read-key [a b c d])))))
      (expect (every? :read-key [a b c d]))
      (doseq [public [c d]]
        (expect (not (string/includes? (wire/json-str public) "fixture-first")))
        (expect (not (string/includes? (wire/json-str public) "fixture-second"))))))
  (it "rejects malformed target keys"
      (let [valid (argument-start (event/context) [])]
        (doseq [key [nil "" "guess" (apply str (repeat 64 "A")) 42]]
          (expect (= "malformed read key" (event/event-error (assoc valid :read-key key))))))))

(defdescribe argument-key-validation-test
             (it "rejects malformed equality keys rather than trusting display text"
                 (let [valid (argument-start (event/context) [])]
                   (doseq [key [nil "" "guess" (apply str (repeat 64 "A")) 42]]
                     (expect (= "malformed argument key"
                                (event/event-error (assoc valid :argument-key key))))))))

(defdescribe
  custom-presentation-redaction-test
  (it "redacts custom headlines, summaries, code and table content"
      (let [ctx
            (event/context)

            public
            (event/content-event
              ctx
              (event/invocation ctx nil)
              {:operation :sample :presenter :generic}
              {:headline "password=fixture-headline"
               :summary "token=fixture-summary"
               :content [{:type :code :text "api_key=fixture-code" :language "python"}
                         {:type :table :columns ["Value"] :rows [["secret=fixture-cell"]]}]})]

        (doseq [secret ["fixture-headline" "fixture-summary" "fixture-code" "fixture-cell"]]
          (expect (not (string/includes? (pr-str public) secret))))
        (expect (nil? (event/event-error public)))))
  (it "never publishes a presentation whose redaction exceeds the content budget"
      (let [ctx
            (event/context)

            presentation
            {:headline (str (apply str (repeat 502 "x")) " token=a") :summary "" :content []}

            refusal
            (try (event/content-event ctx
                                      (event/invocation ctx nil)
                                      {:operation :sample :presenter :generic}
                                      presentation)
                 nil
                 (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))]

        (expect (= :activity/invalid-content refusal)))))

(defdescribe
  presentation-secret-regression-test
  (it
    "redacts labelled credentials and embedded handles on every Activity text surface"
    (let [ctx
          (event/context)

          invocation
          (event/invocation ctx nil)

          text
          "password=fixture-password token=fixture-token handle vis-secret:fixture-handle"

          details
          {:operation :bash
           :presenter :generic
           :args [text]
           :label text
           :phrase text
           :group-head text}

          start
          (event/start-event ctx invocation details)

          terminal
          (event/terminal-event ctx
                                invocation
                                (assoc details
                                  :started-at-ms 0
                                  :outcome :succeeded
                                  :result text))

          failed
          (event/terminal-event ctx
                                invocation
                                (assoc details
                                  :started-at-ms 0
                                  :outcome :failed
                                  :error (ex-info text {})))]

      (doseq [public [start terminal failed]]
        (let [rendered (pr-str public)]
          (expect (not (string/includes? rendered "fixture-password")))
          (expect (not (string/includes? rendered "fixture-token")))
          (expect (not (string/includes? rendered "fixture-handle")))
          (expect (string/includes? rendered "[REDACTED]"))))))
  (it "hides private key fields and callable transport references without changing raw data"
      (let [ctx
            (event/context)

            raw
            {"private_key" "fixture-private-key"
             "passphrase" "fixture-passphrase"
             "callback" {"__vis_callable__" "fixture-callable-reference"}
             "nested" [{"__vis_callback__" "fixture-callback-reference"}]
             "count" 3}

            terminal
            (event/terminal-event ctx
                                  (event/invocation ctx nil)
                                  {:operation :sample
                                   :presenter :generic
                                   :started-at-ms 0
                                   :outcome :succeeded
                                   :result raw})

            public
            (:result-summary terminal)]

        (doseq [secret ["fixture-private-key" "fixture-passphrase" "fixture-callable-reference"
                        "fixture-callback-reference" "__vis_"]]
          (expect (not (string/includes? public secret))))
        (expect (string/includes? public "3"))
        (expect (= "fixture-private-key" (get raw "private_key")))
        (expect (= "fixture-callable-reference" (get-in raw ["callback" "__vis_callable__"]))))))

(defdescribe
  python-transport-presentation-test
  (it
    "shows public fields, not Python object envelopes, in arguments and outcomes"
    (let [nested
          {"__vis_object__" "Job"
           "__vis_attrs__" {"status" "success" "api_key" "fixture-credential"}
           "__vis_object_ref__" "fixture-job-reference"}

          result
          {"__vis_object__" "WatchOutcome"
           "__vis_attrs__" {"jobs" [nested]}
           "__vis_object_ref__" "fixture-outcome-reference"}

          ctx
          (event/context)

          invocation
          (event/invocation ctx nil)

          details
          {:operation :gh.watch :presenter :generic :args [result]}

          start
          (event/start-event ctx invocation details)

          terminal
          (event/terminal-event ctx
                                invocation
                                (assoc details
                                  :started-at-ms 0
                                  :outcome :succeeded
                                  :result result))]

      (doseq [summary [(:argument-summary start) (:result-summary terminal)]]
        (expect (string/includes? summary "success"))
        (expect (string/includes? summary "[REDACTED]"))
        (expect (not (string/includes? summary "__vis_")))
        (expect (not (string/includes? summary "fixture-credential")))
        (expect (not (string/includes? summary "fixture-job-reference")))
        (expect (not (string/includes? summary "fixture-outcome-reference"))))
      (expect (= "fixture-outcome-reference" (get result "__vis_object_ref__")))))
  (it "keeps the traversal budget when public object fields contain an unbounded sequence"
      (let [result
            {"__vis_object__" "WatchOutcome"
             "__vis_attrs__" {"jobs" (concat (range 200)
                                             (lazy-seq (throw (ex-info "traversed too far" {}))))}}

            ctx
            (event/context)

            terminal
            (event/terminal-event ctx
                                  (event/invocation ctx nil)
                                  {:operation :gh.watch
                                   :presenter :generic
                                   :started-at-ms 0
                                   :outcome :succeeded
                                   :result result})]

        (expect (:result-truncated terminal))
        (expect (not (string/includes? (:result-summary terminal) "__vis_")))))
  (it "does not rewrite source text that mentions a transport marker"
      (let [ctx
            (event/context)

            result
            "return {'__vis_object__': 'Example'}"

            terminal
            (event/terminal-event ctx
                                  (event/invocation ctx nil)
                                  {:operation :cat
                                   :presenter :observation
                                   :started-at-ms 0
                                   :outcome :succeeded
                                   :result result})]

        (expect (= result (:result-summary terminal))))))

(defdescribe
  activity-event-contract-test
  (it
    "accepts one start and terminal in event order"
    (let [state
          (event/collector)

          ctx
          (event/context)

          invocation
          (event/invocation ctx nil)

          common
          {:operation :grep :presenter :generic}

          start
          (event/start-event ctx invocation (assoc common :args [{:query "needle"}]))

          terminal
          (event/terminal-event ctx
                                invocation
                                (assoc common
                                  :started-at-ms (System/currentTimeMillis)
                                  :outcome :succeeded
                                  :result {:matches 2}))]

      (event/accept! state start)
      (event/accept! state terminal)
      (expect (= #{(:invocation-id start)} (:starts @state)))
      (expect (= #{(:invocation-id start)} (:terminals @state)))
      (expect (not (contains? @state :events)))
      ;; Ownerless: an event names its own invocation, never the evaluation,
      ;; iteration or form it ran in — the form the block becomes is the
      ;; snapshot's only identity.
      (expect (not-any? #(contains? start %) [:schema-version :evaluation-id :form-index]))
      (expect (true? (:succeeded terminal)))))
  (it
    "rejects orphan and duplicate lifecycle edges"
    (let [ctx
          (event/context)

          invocation
          (event/invocation ctx nil)

          common
          {:operation :probe :presenter :generic}

          start
          (event/start-event ctx invocation (assoc common :args []))

          terminal
          (event/terminal-event ctx
                                invocation
                                (assoc common
                                  :started-at-ms (System/currentTimeMillis)
                                  :outcome :failed
                                  :error (ex-info "no" {})))

          orphan
          (try (event/accept! (event/collector) terminal)
               nil
               (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))

          state
          (event/collector)]

      (expect (= :activity/orphan-terminal orphan))
      (event/accept! state start)
      (expect (= :activity/duplicate-start
                 (try (event/accept! state start)
                      nil
                      (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))))))
  (it "redacts before applying the UTF-8 summary budget"
      (let [ctx
            (event/context)

            invocation
            (event/invocation ctx nil)

            start
            (event/start-event ctx
                               invocation
                               {:operation :probe
                                :presenter :generic
                                :args [{:password (apply str (repeat 900 "密")) :safe "visible"}]})]

        (expect (not (re-find #"密" (:argument-summary start))))
        (expect (re-find #"REDACTED" (:argument-summary start)))
        (expect (<= (event/utf8-bytes (:argument-summary start)) event/max-summary-bytes))))
  (it
    "carries a patch WHOLE, classified and redacted"
    (let [ctx
          (event/context)

          invocation
          (event/invocation ctx nil)

          diff
          (str "@@ -1,2 +1,3 @@\n"
               " context\n" "-api_token = old-value\n"
               "+api_token = new-value\n"
               (apply str (repeat 200 (str "+" (apply str (repeat 600 "x")) "\n"))))

          terminal
          (event/terminal-event ctx
                                invocation
                                {:operation :patch
                                 :presenter :patch
                                 :started-at-ms (System/currentTimeMillis)
                                 :outcome :succeeded
                                 :result "patched fixture.clj"
                                 :result-envelope
                                 {:metadata {:target {:resolved "fixture.clj"}
                                             :diff diff
                                             :lines {"added" 201 "removed" 1 "modified" 0}}}})

          evidence
          (first (:diff-evidence terminal))]

      (expect (= :diff (:kind evidence)))
      (expect (= [:hunk :context :deletion :addition] (mapv :kind (take 4 (:lines evidence)))))
      ;; Regression, T121: the KIND is the sign. Leaving `+`/`-` on the text too made
      ;; every renderer, which draws its own marker column, print `+ +` and `- -`.
      (expect (not-any? #(re-find #"^[-+]" (str (:text %)))
                        (filter (comp #{:addition :deletion :context} :kind) (:lines evidence))))
      (expect (= ["[REDACTED]" "[REDACTED]"] (mapv :text (take 2 (drop 2 (:lines evidence))))))
      (expect (:is-redacted evidence))
      ;; Regression, T131: a patch stopped after 120 lines and the receipt printed
      ;; `N more lines`, so the reader had to leave the axis to read the rest of it.
      (expect (not (:is-truncated evidence)))
      (expect (= (count (string/split-lines diff)) (count (:lines evidence)))
              "every line of the patch is carried")
      (expect (<= (event/utf8-bytes (wire/json-str terminal)) event/max-event-bytes))))
  ;; Regression, T120: one write touching eleven files shipped ONE diff evidence carrying
  ;; hand-made `--- (path)` headers, so the reader scrolled through ten files to reach theirs.
  (it
    "answers one named diff per file when a result carries several"
    (let [ctx
          (event/context)

          invocation
          (event/invocation ctx nil)

          hunk
          (fn [path]
            {:diff (str "@@ -1,1 +1,2 @@\n context\n+" path
                        "\n" (apply str (repeat 400 (str "+" (apply str (repeat 400 "y")) "\n"))))
             :lines {"added" 401 "removed" 0 "modified" 0}
             :target {:resolved path}})

          paths
          ["/tmp/one.clj" "/tmp/two.clj" "/tmp/three.clj"]

          terminal
          (event/terminal-event ctx
                                invocation
                                {:operation :fs-write
                                 :presenter :patch
                                 :started-at-ms (System/currentTimeMillis)
                                 :outcome :succeeded
                                 :result "wrote 3 files"
                                 :result-envelope {:metadata
                                                   {:lines {"added" 1203 "removed" 0 "modified" 0}
                                                    :diffs (mapv hunk paths)}}})

          evidence
          (:diff-evidence terminal)]

      (expect (= 3 (count evidence)))
      (expect (= [:diff :diff :diff] (mapv :kind evidence)))
      (expect (= paths (mapv :text evidence)))
      ;; Regression, T131: the row's byte budget was divided between the files and each
      ;; diff was cut where its share ran out, so three files arrived as three half-patches.
      (expect (<= (event/utf8-bytes (wire/json-str terminal)) event/max-event-bytes)
              "the transport's ceiling still holds")
      (expect (some #(seq (:lines %)) evidence) "what fits is carried")
      (expect (some #(and (empty? (:lines %)) (:is-truncated %)) evidence)
              "and what does not is dropped WHOLE, named and marked")
      (expect (every? (fn [d]
                        (or (empty? (:lines d))
                            (= (count (string/split-lines (:diff (hunk (:text d)))))
                               (count (:lines d)))))
                      evidence)
              "no file arrives as half a patch")))
  ;; Regression, td-ba1627: a `read_session()` terminal event recursively copied
  ;; and printed the whole transcript before truncating it, leaving the await open.
  (it "bounds result traversal before rendering a terminal summary"
      (let [ctx
            (event/context)

            invocation
            (event/invocation ctx nil)

            beyond-budget
            (concat (range 200) (lazy-seq (throw (ex-info "summary traversed too far" {}))))

            terminal
            (event/terminal-event ctx
                                  invocation
                                  {:operation :read-session
                                   :presenter :generic
                                   :started-at-ms (System/currentTimeMillis)
                                   :outcome :succeeded
                                   :result {:transcript beyond-budget}})]

        (expect (true? (:succeeded terminal)))
        (expect (some #{"…"} (get (wire/parse-json (:result-summary terminal)) "transcript")))
        (expect (true? (:result-truncated terminal)))
        (expect (<= (event/utf8-bytes (:result-summary terminal)) event/max-detail-bytes))))
  (it "keeps an oversized structured summary readable as JSON within the byte limit"
      (let [ctx
            (event/context)

            result
            {:records (vec (repeat 4 (apply str (repeat event/max-detail-bytes "\n"))))}

            terminal
            (event/terminal-event ctx
                                  (event/invocation ctx nil)
                                  {:operation :custom.lookup
                                   :started-at-ms (System/currentTimeMillis)
                                   :outcome :succeeded
                                   :result result})

            summary
            (:result-summary terminal)]

        (expect (true? (:result-truncated terminal)))
        (expect (string? (wire/parse-json summary)))
        (expect (some? (re-find #"…" (wire/parse-json summary))))
        (expect (<= (event/utf8-bytes summary) event/max-detail-bytes))))
  (it "records actual parentage and independent wrapper order"
      (let [ctx
            (event/context)

            outer
            (event/invocation ctx nil)

            inner
            (event/invocation ctx (:invocation-id outer))]

        (expect (= 1 (:invocation-sequence outer)))
        (expect (= 2 (:invocation-sequence inner)))
        (expect (= (:invocation-id outer) (:parent-invocation-id inner)))))
  (it "derives typed shell resources from explicit presenter metadata"
      (let [ctx
            (event/context)

            run
            (event/invocation ctx nil)

            wait
            (event/invocation ctx nil)

            run-terminal
            (event/terminal-event ctx
                                  run
                                  {:operation :bash
                                   :presenter :bash
                                   :args ["npm test"]
                                   :started-at-ms (System/currentTimeMillis)
                                   :outcome :succeeded
                                   :result {"id" "test-1" "status" "running"}})

            wait-start
            (event/start-event ctx
                               wait
                               {:operation :_bash_wait :presenter :bash :args ["test-1" 30]})]

        (expect (= [{:type :bash-handle :id "test-1"}] (:resources run-terminal)))
        (expect (= [{:type :bash-handle :id "test-1"}] (:resources wait-start))))))

(defdescribe
  activity-event-bounded-text-test
  ;; Regression, session ce61af4d: ONE tool result carrying a 3.2 MB single line
  ;; (a minified JSON blob reached by `cat`/`grep`) spent over an hour inside
  ;; `bounded-text`, which walked the cut down one character at a time and
  ;; re-encoded the whole string on every pass. Event construction runs on the
  ;; CALLING thread, so the block's 300 s timeout fired while that thread kept
  ;; burning and every later block in the session queued behind it.
  (it "bounds a multi-megabyte single line without walking it character by character"
      (let [blob
            (str (.repeat "abcdefghij" 400000) "needle")

            answer
            (promise)

            worker
            (doto (Thread. ^Runnable
                           (fn []
                             (deliver answer (event/bounded-text blob event/max-detail-bytes))))
              (.setDaemon true)
              (.start))

            bounded
            (deref answer 5000 ::timed-out)]

        (expect (not= ::timed-out bounded))
        (expect (<= (event/utf8-bytes bounded) event/max-detail-bytes))
        (expect (string/starts-with? bounded "abcdefghij"))
        (expect (string/ends-with? bounded "…"))
        (expect (some? worker))))
  (it "cuts between code points, never inside one"
      (let [blob
            (string/join (repeat 5000 "źółw"))

            bounded
            (event/bounded-text blob 64)]

        (expect (<= (event/utf8-bytes bounded) 64))
        (expect (not (string/includes? bounded "�")))
        (expect (string/ends-with? bounded "…"))))
  (it
    "builds a terminal event for a multi-megabyte single-line result"
    (let [ctx
          (event/context)

          invocation
          (event/invocation ctx nil)

          blob
          (str (.repeat "abcdefghij" 400000) "needle")

          answer
          (promise)

          _worker
          (doto (Thread. ^Runnable
                         (fn []
                           (deliver answer
                                    (event/terminal-event ctx
                                                          invocation
                                                          {:operation :cat
                                                           :presenter :generic
                                                           :args ["minified.json"]
                                                           :started-at-ms (System/currentTimeMillis)
                                                           :outcome :succeeded
                                                           :result blob}))))
            (.setDaemon true)
            (.start))

          terminal
          (deref answer 5000 ::timed-out)]

      (expect (not= ::timed-out terminal))
      (expect (<= (event/utf8-bytes (:result-summary terminal)) event/max-detail-bytes))))
  (it "shows nothing for a call with no arguments whose result only declares resources"
      (let [ctx
            (event/context)

            invocation
            (event/invocation ctx nil)

            start
            (event/start-event ctx invocation {:operation :write :presenter :generic :args []})

            terminal
            (event/terminal-event ctx
                                  invocation
                                  {:operation :write
                                   :presenter :generic
                                   :started-at-ms (System/currentTimeMillis)
                                   :outcome :succeeded
                                   :result {:activity/resources [{:type :file :id "/w/one.txt"}]}})]

        ;; a declaration is addressed to Activity, never to the reader: it names the row's
        ;; resources and leaves no argument or result text behind
        (expect (not (contains? start :argument-summary)))
        (expect (not (contains? terminal :result-summary)))
        (expect (= [{:type :file :id "/w/one.txt"}] (:resources terminal))))))

(defdescribe
  test-failure-resources-test
  (let [root
        (str (java.nio.file.Files/createTempDirectory
               "vis-activity-tests"
               (make-array java.nio.file.attribute.FileAttribute 0)))

        reported
        "com/blockether/vis/tui/screen_test.clj"

        source
        (java.io.File. (str root "/test/" reported))

        _
        (.mkdirs (.getParentFile source))

        _
        (spit source "(ns com.blockether.vis.tui.screen-test)")

        ctx
        (event/context)

        invocation
        (event/invocation ctx nil)

        details
        {:operation :run_tests
         :presenter :tests
         :workspace-root root
         :started-at-ms (System/currentTimeMillis)
         :outcome :succeeded}

        terminal-for
        (fn [result]
          (event/terminal-event ctx invocation (assoc details :result result)))]

    (it "carries the file a failing test named, resolved under the runner's directory"
        ;; the runner reports a classpath-relative location; the row carries the
        ;; file itself, which is what a reader presses to open it
        (let [terminal (terminal-for {"cwd" root
                                      "failures" [{"file" reported
                                                   "line" 2372
                                                   "test" "renderer-router-refresh-test"}]})]
          (expect (= [{:type :file :id (.getAbsolutePath source)}] (:resources terminal)))))
    (it "names a file once however many of its tests failed"
        (let [terminal (terminal-for {"cwd" root
                                      "failures" [{"file" reported "line" 12}
                                                  {"file" reported "line" 44}]})]
          (expect (= [{:type :file :id (.getAbsolutePath source)}] (:resources terminal)))))
    (it "leaves a location that resolves to no readable file out of the row"
        (let [terminal (terminal-for {"cwd" root
                                      "failures" [{"file" "com/absent/missing_test.clj"}]})]
          (expect (nil? (:resources terminal)))))
    (it "reads failures only from a test run"
        (let [terminal (event/terminal-event ctx
                                             invocation
                                             (assoc details
                                               :presenter :generic
                                               :result {"cwd" root
                                                        "failures" [{"file" reported}]}))]
          (expect (nil? (:resources terminal)))))))
