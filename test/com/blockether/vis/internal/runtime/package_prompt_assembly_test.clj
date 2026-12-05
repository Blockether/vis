(ns com.blockether.vis.internal.runtime.package-prompt-assembly-test
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.internal.context.engine :as engine]
            [com.blockether.vis.internal.context.loop :as ctx-loop]
            [com.blockether.vis.internal.context.prompt :as prompt]
            [com.blockether.vis.internal.context.renderer :as renderer]
            [com.blockether.vis.internal.council.core :as council]
            [com.blockether.vis.internal.foundation.core :as foundation]
            [com.blockether.vis.internal.foundation.shell :as shell]
            [com.blockether.vis.internal.foundation.mcp.core :as mcp]
            [com.blockether.vis.internal.loop.compaction :as compaction]
            [com.blockether.vis.internal.persistance.core :as ps]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.internal.runtime.process :as process]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [com.blockether.vis.runtime-fixture :as fixture]
            [com.blockether.vis.internal.session.agents :as agents]
            [lazytest.core :refer [defdescribe expect it]]))

(defn- assembled
  [runtime-id adapter history? child?]
  (with-redefs [agents/enabled?
                (constantly true)

                agents/info
                (constantly (when child? {:parent_id "parent"}))]

    (prompt/stable-prompt-text
      (prompt/assemble-stable-prompt-messages
        (cond-> {:config/toggles (atom {"bash" true "council" true "introspection" history?})}
          runtime-id
          (assoc :runtime-id runtime-id)

          adapter
          (assoc :runtime/adapter adapter))
        {:active-extensions [foundation/vis-extension mcp/vis-extension
                             {:ext/name "python-fixture"
                              :ext/source-nses ['com.blockether.vis.internal.python.extensions]
                              :ext/prompt-fn (constantly "Use `await fixture.read()`.")}]
         :subagent? child?}))))

(defdescribe
  package-prompt-assembly
  (it "uses the pinned descriptor for snapshots, folds and capability guides"
      (let [dir (.toFile (java.nio.file.Files/createTempDirectory
                          "vis-runtime-presentation-" (make-array java.nio.file.attribute.FileAttribute 0)))
            descriptor (get-in (json/read-json (slurp (io/resource "vis-contract/fixtures/runtime-package.json")))
                               ["valid" "Session role only" "value"])
            view (get-in descriptor ["session" "presentation"])
            ctx {"engine_utilization" {"last_request_tokens" 99 "auto_compress_above" 100}
                 "engine_overbudget_hint_turn" 3
                 "session_turn" 3
                 "session_workspace" {"root" "/test"}}]
        (try
          (.mkdir (io/file dir "bin"))
          (spit (io/file dir "bin" "toy") "Not started by the prompt test.")
          (spit (io/file dir "vis-runtime.json") (json/write-json-str descriptor))
          (binding [packages/*registry* (atom {})]
            (let [adapter (process/make-adapter (packages/register! dir))
                  env {:runtime-id (get descriptor "id") :runtime/adapter adapter}
                  enriched (ctx-loop/enrich-ctx env ctx)
                  standing (renderer/render-ctx-static {:ctx enriched})
                  hint (get-in (engine/session-view enriched) ["session_utilization" "hint"])
                  rebased (compaction/rebase-session-context!
                            (atom nil) (atom {:pending? true})
                            (renderer/ctx-static-map {:ctx enriched}) (runtime/session-context-intro env))]
              (expect (= view (runtime/session-presentation env)))
              (expect (.startsWith ^String standing (str (get view "context_intro") "\n```json\n")))
              (expect (renderer/session-context-text? standing))
              (expect (= standing (:block rebased)))
              (expect (str/includes? hint "show(fold(\"-t2\", gist))"))
              (expect (str/includes? hint "show(fold(\"-tN/iK\", gist))"))
              (expect (not (str/includes? hint "print(")))
              (expect (not (contains? (engine/strip-ephemeral enriched) "engine_fold_call_template")))
              (doseq [enabled? [false true]]
                (with-redefs [shell/shell-enabled? (constantly enabled?)
                              council/enabled? (constantly enabled?)]
                  (expect (= (when enabled? (get-in view ["guides" "shell"])) (shell/prompt env)))
                  (expect (= (when enabled? (get-in view ["guides" "council_messages"])) (council/prompt env)))))
              (let [lead (get-in view ["guides" "council_lead"])
                    child (get-in view ["guides" "council_child"])
                    hint (get-in view ["guides" "parent_history_hint"])
                    stored (agents/handoff [{:role "system" :content lead}
                                            (with-meta {:role "user" :content "A request"}
                                              {:vis.handoff/kind :request})]
                                           "gpt-4o" env)]
                (with-redefs [ps/db-agent-checkpoint (constantly stored)
                              agents/info (constantly {:parent_id "parent"})]
                  (let [prefix (agents/stable-prefix env standing)]
                    (expect (= child (:content (first prefix))))
                    (expect (str/includes? (:content (second prefix)) hint)))))))
          (finally (checkpoint/delete-tree! dir)))))
  (when-let [archive (fixture/pinned-archive)]
    (it "uses the package rules for leaders and children"
        (let [dir (.toFile (java.nio.file.Files/createTempDirectory
                             "vis-runtime-prompt-" (make-array java.nio.file.attribute.FileAttribute 0)))]
          (try
            (binding [packages/*registry* (atom {})]
              (let [adapter (fixture/package-adapter! archive dir)]
                (doseq [history? [false true] child? [false true]]
                  (let [text (assembled (fixture/pinned-id) adapter history? child?)]
                    (doseq [part ["core" "capabilities"]]
                         (expect (str/includes? text
                                                (str/trim (get-in (fixture/pinned-descriptor) ["session" "prompts" part])))))
                    (expect (nil? (re-find #"\b(?:await|asyncio|Path)\b|print\(" text)))))))
            (finally (checkpoint/delete-tree! dir))))))
  (it "keeps the Python prompt for explicit and default Python sessions"
      (doseq [child? [false true]]
        (let [text (assembled "python" nil true child?)]
          (expect (= (assembled nil nil true child?) text))
          (doseq [rule ["`py3`, your only tool" "sh = await bash(cmd, wait=60)"
                        "council.publish(text, reply_to=entry_id)" "asyncio"
                        "await fixture.read()"]]
            (expect (str/includes? text rule) rule))
          (expect (not (str/includes? text "vis/bash")))))))
