(ns com.blockether.vis.internal.runtime.babashka-prompt-test
  (:require [charred.api :as json]
            [clojure.string :as str]
            [com.blockether.vis.internal.context.engine :as engine]
            [com.blockether.vis.internal.context.loop :as ctx-loop]
            [com.blockether.vis.internal.context.prompt :as prompt]
            [com.blockether.vis.internal.context.renderer :as renderer]
            [com.blockether.vis.internal.foundation.core :as foundation]
            [com.blockether.vis.internal.foundation.mcp.core :as mcp]
            [com.blockether.vis.internal.runtime.babashka :as babashka]
            [com.blockether.vis.internal.session.agents :as agents]
            [lazytest.core :refer [defdescribe expect it]]))

(defn- assembled
  [runtime-id history? child?]
  (with-redefs [agents/enabled?
                (constantly true)

                agents/info
                (constantly (when child? {:parent_id "parent"}))]

    (prompt/stable-prompt-text
      (prompt/assemble-stable-prompt-messages
        (cond-> {:config/toggles (atom {"bash" true "council" true "introspection" history?})}
          runtime-id
          (assoc :runtime-id runtime-id)

          (= runtime-id "babashka")
          (assoc :runtime/adapter babashka/adapter))
        {:active-extensions [foundation/vis-extension mcp/vis-extension
                             {:ext/name "python-fixture"
                              :ext/source-nses ['com.blockether.vis.internal.python.extensions]
                              :ext/prompt-fn (constantly "Use `await fixture.read()`.")}]
         :subagent? child?}))))

(defdescribe
  babashka-prompt
  (it "uses JSON for the standing session context and Clojure for the fold hint"
      (let [ctx
            {"engine_utilization" {"last_request_tokens" 99 "auto_compress_above" 100}
             "engine_overbudget_hint_turn" 3
             "session_turn" 3
             "session_workspace" {"root" "/test"}}

            bb
            (ctx-loop/enrich-ctx {:runtime-id "babashka"} ctx)

            standing
            (renderer/render-ctx-static {:ctx bb})

            hint
            (get-in (engine/session-view bb) ["session_utilization" "hint"])]

        (expect (renderer/session-context-text? standing))
        (let [[_ payload] (re-matches #"(?s)Read-only snapshot of `vis/session`:\n```json\n(.+)\n```" standing)]
          (expect (string? payload))
          (expect (= "/test" (get-in (json/read-json payload) ["workspace" "root"]))))
        (expect (str/includes? hint "(println (vis/fold_session \"-t2\" gist))"))
        (expect (str/includes? hint "(println (vis/fold_session \"-tN/iK\" gist))"))
        (expect (not (str/includes? hint "print(")))
        (expect (str/starts-with? (renderer/render-ctx-static {:ctx ctx}) "```python\n"))
        (expect (str/includes? (get-in (engine/session-view ctx) ["session_utilization" "hint"])
                               "print(fold_session(\"-tN/iK\", gist))"))))
  (it "assembles Clojure rules for leaders and children"
      (doseq [child? [false true]]
        (let [text (assembled "babashka" true child?)]
          (expect (nil? (re-find #"\b(?:await|asyncio|Path)\b|print\(" text)))
          (doseq [tool ["vis/bash" "vis/logs" "vis/send" "vis/contract" "vis/tools"
                        "vis/fold_session" "vis/read_session" "council/publish"]]
            (expect (str/includes? text tool) tool))
          (expect (str/includes? text (if child? "council/ask_budget" "vis/list_sessions"))))))
  (it "omits general history tools when introspection is off"
      (let [leader
            (assembled "babashka" false false)

            child
            (assembled "babashka" false true)]

        (expect (not (str/includes? leader "vis/read_session")))
        (expect (not (str/includes? child "vis/list_sessions")))
        (expect (str/includes? child "vis/read_session"))))
  (it "keeps the Python prompt for explicit and default Python sessions"
      (doseq [child? [false true]]
        (let [text (assembled "python" true child?)]
          (expect (= (assembled nil true child?) text))
          (doseq [rule ["`py3`, your only tool" "sh = await bash(cmd, wait=60)"
                        "council.publish(text, reply_to=entry_id)" "asyncio"
                        "await fixture.read()"]]
            (expect (str/includes? text rule) rule))
          (expect (not (str/includes? text "vis/bash")))))))
