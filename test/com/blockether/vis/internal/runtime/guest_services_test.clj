(ns com.blockether.vis.internal.runtime.guest-services-test
  (:require [clojure.string :as str]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.internal.foundation.mpl-capture :as mpl]
            [com.blockether.vis.internal.foundation.shim-attach :as attach]
            [com.blockether.vis.internal.runtime.guest-discovery :as discovery]
            [com.blockether.vis.internal.runtime.guest-display :as display]
            [com.blockether.vis.internal.runtime.guest-pages :as pages]
            [com.blockether.vis.internal.runtime.guest-wait :as wait]
            [com.blockether.vis.internal.runtime.session-services :as services]
            [com.blockether.vis.internal.task :as task]
            [lazytest.core :refer [defdescribe expect it]]))

(defdescribe
  display-test
  (it "clips shell output by character without changing the saved value"
      (let [row
            {"op" "_bash_logs"
             "id" "p"
             "status" "running"
             "next_offset" 4001
             "is_eof" false
             "out" (apply str (repeat 4001 "💾"))}

            {text "__vis_display__" value "value"}
            (display/reply row)]

        (expect (= row value))
        (expect (str/starts-with? text "shell p: running"))
        (expect (str/includes? text "1 chars omitted"))
        (expect (str/includes? text "logs(offset=4001)"))))
  (it "renders session and council summaries with stable field paths"
      (let [session
            (display/reply
              {"op" "read_session" "session_id" "a" "session" {"title" "Work"} "next_offset" 3})

            council
            (display/reply
              {"op" "council.read"
               "after" 8
               "has_more" true
               "entries"
               [{"entry_id" 8 "thread_id" 7 "reply_required" true "content" "Check this"}]})]

        (expect (str/includes? (get session "__vis_display__") "read_session a (full): Work"))
        (expect (str/includes? (get session "__vis_display__") "Next offset: 3"))
        (expect (str/includes? (get council "__vis_display__") "Entry #8; thread #7"))
        (expect (str/includes? (get council "__vis_display__") "council.read(after=8)"))))
  (it "keeps discovery records separate from their display text"
      (let [rows
            [{"kind" "tool" "name" "attach" "body" "Attach a file."}]

            result
            (discovery/apropos-reply rows)]

        (expect (= rows (get result "value")))
        (expect (= "tool attach — Attach a file." (get result "__vis_display__"))))))

(defdescribe
  page-tokens-test
  (it "holds the private replay data and checks the owner on every read"
      (let [store
            (pages/new-store)

            owner
            (random-uuid)

            row
            {"__vis_page__"
             {"value" ["a"] "next" {"replay" {"offset" 20}} "all" {"replay" {"limit" 200}}}}

            {page "__vis_page__"}
            (pages/seal store owner row)

            {next "next" all "all"}
            page]

        (expect (= ["a"] (get page "value")))
        (expect (= #{"door" "token"} (set (keys next)) (set (keys all))))
        (expect (= {"offset" 20} (pages/replay! store owner next)))
        (expect (= {"limit" 200} (pages/replay! store owner all)))
        (expect (= "ValueError"
                   (try (pages/replay! store (random-uuid) next)
                        (catch clojure.lang.ExceptionInfo e (:file/error-type (ex-data e)))))))))

(defdescribe batch-wait-test
             (it "returns ready and pending indices without losing their order"
                 (let [sid
                       (random-uuid)

                       pending
                       (task/start-manual! sid {:name "one" :listed? false} (constantly nil))

                       ready
                       (task/start-manual! sid {:name "two" :listed? false} (constantly nil))

                       ref
                       (fn [task]
                         {"__vis_handle__" {"kind" "task" "id" (get-in task [:row :id])}})

                       refs
                       [(ref pending) (ref ready) (ref ready)]]

                   (try ((:complete! ready) (constantly {:state :completed :value 7}))
                        (expect (= {"done" [1 2] "pending" [0] "finished" [nil nil]}
                                   (wait/wait-seconds {:session sid} refs 0)))
                        (expect (= {:done [1 2] :pending [0]}
                                   (wait/wait-first {:session sid} refs 0)))
                        (expect (= "ValueError"
                                   (try (wait/wait-first {:session (random-uuid)} refs 0)
                                        (catch clojure.lang.ExceptionInfo e
                                          (:file/error-type (ex-data e))))))
                        (finally (doseq [started [pending ready]]
                                   (task/discard! sid (get-in started [:row :id]))))))))

(defdescribe public-file-contract
             (it "keeps public inspection data separate from the transport fields"
                 (let [row
                       (some #(when (= "session.show" (:id %)) %)
                             (services/bindings (constantly {}) [] "example" nil))

                       public
                       (:public-contract row)]

                   (expect (= ["path" "start" "end" "limit"]
                              (mapv #(get % "name") (get-in row [:contract "parameters"]))))
                   (expect (= "observation" (get public "tag")))
                   (expect (str/starts-with? (get public "description" "") "Read UTF-8 lines."))
                   (expect (str/includes? (get-in public ["returns" "description"] "")
                                          "line range"))
                   (expect (not-any? #(contains? public %) ["name" "signature"])))))

(defdescribe
  attachment-services
  (it "returns the canonical descriptor keys to a runtime package"
      (let [row (attach/attachment-descriptor {:id "stored-chart" :filename "chart.png" :media-type "image/png"})
            handlers (into {} (map (juxt :id :handler)) (services/bindings (constantly {}) [] "example" nil))]
        (binding [mpl/*attachment-reader* {:list (constantly [row])}]
          (let [reply ((handlers "session.get_attachment") {"target" "stored-chart"})]
            (expect (document/valid-json? "runtime" "guest_value" reply))
            (expect (false? (get reply "is_pending")))
            (expect (= "image/png" (get reply "media_type")))
            (expect (not (contains? reply "is-pending")))))))
  (it "keeps model-only table attachments readable without transcript text"
      (let [handlers (into {} (map (juxt :id :handler)) (services/bindings (constantly {}) [] "example" nil))]
        (doseq [[filename data] [["chart.csv" "Y29sLHZhbHVlCnJvdywxCg=="]
                                 ["chart.tsv" "Y29sCXZhbHVlCnJvdwkxCg=="]]]
          (binding [mpl/*attachment-sink* (atom [])
                    mpl/*attachment-reader* nil]
            (let [source {"base64" data}
                  create (fn [options] ((handlers "session.attach") {"source" source "options" options}))
                  reply (create {"filename" filename "audience" "model"})
                  [recorded] (mpl/pending-attachments)
                  target {"target" (:id recorded)}
                  descriptor ((handlers "session.get_attachment") target)]
              (expect (document/valid-json? "runtime" "print_envelope" reply))
              (expect (= "model" (:audience recorded)))
              (expect (= "model" (get-in reply ["value" "audience"])))
              (expect (= "model" (get descriptor "audience")))
              (expect (true? (get descriptor "is_pending")))
              (expect (= data ((handlers "session.read_attachment") target)))
              (expect (nil? (get reply "__vis_print__")))
              (expect (str/includes? (get (create {"filename" filename}) "__vis_print__") "vis-table"))))))))

(defdescribe
  discovery-services
  (it "uses the runtime's public names for shared tool prose"
      (let [handlers
            (into {} (map (juxt :id :handler)) (services/bindings (constantly {}) [] "example" nil))

            facts
            {"names" ["tools/list" "tools/custom" "ls"]
             "sigs" {"tools/list" " [paths]" "tools/custom" " []" "ls" "()"}
             "docs" {"tools/custom" "Custom help." "ls" "Local ls help."}
             "service_names" {"session.ls" "tools/list" "session.custom" "tools/custom"}}

            doc
            (fn [target]
              ((handlers "session.doc") {"target" target "facts" facts}))

            rows
            (get ((handlers "session.apropos") {"pattern" "^tools/list$" "facts" facts}) "value")]

        (expect (str/includes? (doc "tools/list") "List directories as a compact tree."))
        (expect (str/includes? (doc "tools/list") "tools/list [paths]"))
        (expect (str/includes? (doc "ls") "Local ls help."))
        (expect (not (str/includes? (doc "ls") "List directories as a compact tree.")))
        (expect (str/includes? (doc "tools/custom") "Custom help."))
        (expect (= ["tools/list"] (mapv #(get % "name") rows)))
        (expect (str/includes? (get-in rows [0 "body"] "")
                               "List directories as a compact tree.")))))
