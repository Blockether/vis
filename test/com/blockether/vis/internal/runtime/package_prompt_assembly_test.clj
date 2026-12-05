(ns com.blockether.vis.internal.runtime.package-prompt-assembly-test
  (:require [charred.api :as json]
            [clojure.string :as str]
            [com.blockether.vis.internal.context.engine :as engine]
            [com.blockether.vis.internal.context.loop :as ctx-loop]
            [com.blockether.vis.internal.context.prompt :as prompt]
            [com.blockether.vis.internal.context.renderer :as renderer]
            [com.blockether.vis.internal.foundation.core :as foundation]
            [com.blockether.vis.internal.foundation.mcp.core :as mcp]
            [com.blockether.vis.internal.runtime.packages :as packages]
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
  (when (fixture/pinned-id)
    (it "uses JSON for the standing session context and Clojure for the fold hint"
      (let [ctx
            {"engine_utilization" {"last_request_tokens" 99 "auto_compress_above" 100}
             "engine_overbudget_hint_turn" 3
             "session_turn" 3
             "session_workspace" {"root" "/test"}}

            enriched
            (ctx-loop/enrich-ctx {:runtime-id (fixture/pinned-id)} ctx)

            standing
            (renderer/render-ctx-static {:ctx enriched})

            hint
            (get-in (engine/session-view enriched) ["session_utilization" "hint"])]

        (expect (renderer/session-context-text? standing))
        (let [[_ payload] (re-matches #"(?s)Read-only snapshot of `vis/session`:\n```json\n(.+)\n```" standing)]
          (expect (string? payload))
          (expect (= "/test" (get-in (json/read-json payload) ["workspace" "root"]))))
        (expect (str/includes? hint "(println (vis/fold_session \"-t2\" gist))"))
        (expect (str/includes? hint "(println (vis/fold_session \"-tN/iK\" gist))"))
        (expect (not (str/includes? hint "print(")))
        (expect (str/starts-with? (renderer/render-ctx-static {:ctx ctx}) "```python\n"))
        (expect (str/includes? (get-in (engine/session-view ctx) ["session_utilization" "hint"])
                               "print(fold_session(\"-tN/iK\", gist))")))))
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
