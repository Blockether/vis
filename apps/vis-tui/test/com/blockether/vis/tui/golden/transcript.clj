(ns com.blockether.vis.tui.golden.transcript
  "Export transcript bubble grids with their wire inputs."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [com.blockether.vis.tui.block-fixtures-test :as blocks]
            [com.blockether.vis.tui.chat :as chat]
            [com.blockether.vis.tui.council-transcript-test :as council]
            [com.blockether.vis.tui.golden.gallery :as gallery]
            [com.blockether.vis.tui.golden.grid :as grid]
            [com.blockether.vis.tui.interactions :as interactions]
            [com.blockether.vis.tui.progress :as progress]
            [com.blockether.vis.tui.render :as render]
            [com.blockether.vis.tui.rich-activity-test :as rich]
            [com.blockether.vis.tui.shared-theme :as shared-theme]
            [com.blockether.vis.tui.theme :as theme]
            [com.blockether.vis.tui.virtual :as virtual])
  (:import [com.googlecode.lanterna.graphics TextGraphics]))

(defn- rich-cases
  []
  (map (fn [[id block]]
         {:id (str "rich-" id) :block block})
       [["tally" @#'rich/tally] ["steps" @#'rich/steps] ["badges" @#'rich/badges]
        ["compare" @#'rich/comparison] ["marked" @#'rich/code]
        ["stacked"
         (assoc @#'rich/comparison
           :rows [{:label "actual" :text "false" :tone "error"}
                  {:label "only in second argument" :text "abc" :tone "ok"}])]
        ["wrapped"
         (assoc @#'rich/code
           :start-line 9
           :marks [10]
           :text (str "one\n" (apply str (repeat 120 "x")) "\nlast"))]]))

(defn- ticker-cases
  []
  (let [received
        1700000000000

        now
        (+ received 5500)]

    (map (fn [[id wire]]
           {:id (str "ticker-" id)
            :role :assistant
            :ticker {:wire (when wire (assoc wire :iteration 1))
                     :received-ms received
                     :now-ms now
                     :turn-start-ms received}})
         [["empty" nil] ["call" {:progress "provider-call" :reason "user-submit" :model "Claude"}]
          ["wait"
           {:progress "provider-wait"
            :model "Claude"
            :silent-ms 25000
            :awaiting-output true
            :connection "alive"
            :deadline-action "retry"
            :deadline-in-ms 215000}]
          ["busy"
           {:progress "running-block"
            :display-language "Python"
            :busy-ms 72000
            :cpu-percent 99
            :deadline-in-ms 228000}]
          ["words"
           {:progress "attachment-transcription"
            :transcription {:recording 2 :recordings 3 :percent 42}}]
          ["bash" {:progress "bash-run" :cmd "npm test\nnext"}]])))

(defn- ticker-layout
  [{:keys [wire received-ms now-ms turn-start-ms]} width settings]
  (let [{:keys [on-chunk get-timeline]} (progress/make-progress-tracker)]
    (when wire
      (let [phase (keyword (:progress wire))]
        (when (= :provider-wait phase)
          (on-chunk {:phase :provider-call :iteration 1 :model (:model wire)}))
        (on-chunk (assoc wire
                    :phase phase
                    :received-ms received-ms
                    :awaiting-output? (:awaiting-output wire)
                    :connection (some-> (:connection wire)
                                        keyword)
                    :deadline-action (some-> (:deadline-action wire)
                                             keyword)
                    :reason (some-> (:reason wire)
                                    keyword)
                    :bash/cmd (:cmd wire)))))
    (render/progress->lines-data {:iterations (get-timeline)}
                                 width
                                 settings
                                 {:now-ms now-ms :turn-start-ms turn-start-ms})))

(defn- cases
  []
  (concat (rich-cases)
          (ticker-cases)
          (let [stream
                {:message "Stream ended before terminal marker."
                 :data {:type :svar.core/stream-truncated}}

                other
                {:message "Execution failed during the next step."}]

            [{:id "traceerror-repeated"
              :role :assistant
              :text ""
              :iterations (vec (repeat 11 {:error stream}))}
             {:id "traceerror-separate"
              :role :assistant
              :text "The final step succeeded."
              :iterations [{:error other} {:error stream} {:error other}]}
             {:id "traceerror-provider"
              :role :assistant
              :text ""
              :iterations [{:error {:message "The provider is not available."
                                    :provider-error-info
                                    {:kind :transport
                                     :explanation "EXPLANATION: The provider connection closed."
                                     :next-step "NEXT STEP: Retry or use another provider."
                                     :facts [["Provider" "anthropic"] ["Request" "req_171"]]
                                     :body "Disconnected during the request."}
                                    :data {:raw-data "socket closed" :received-type "text"}}}]}])
          (for [[id rows] [["test" [@#'rich/test-receipt]] ["lint" [@#'rich/lint-receipt]]
                           ["both" [@#'rich/test-receipt @#'rich/lint-receipt]]]]
            {:id (str "receipt-" id)
             :role :assistant
             :text ""
             :iterations [{:forms [{:activity {:rows rows}}]}]
             :open true})
          [{:id "receipt-closed"
            :role :assistant
            :text ""
            :iterations [{:forms [{:activity {:rows [@#'rich/test-receipt]}}]}]
            :digest-open true}]
          (for [[id entry]
                [["git" #'blocks/git-fence-entry] ["value" #'blocks/plain-value-entry]
                 ["value-error" #'blocks/value-error-entry] ["cancelled" #'blocks/cancelled-entry]
                 ["timeout" #'blocks/timeout-entry] ["merged" #'blocks/merged-fences-entry]]]
            {:id (str "block-" id) :role :assistant :text "" :iterations [(entry)] :open true})
          [{:id "error-provider"
            :role :assistant
            :content [{"id" "provider-error-167"
                       "type" "error"
                       "code" "provider_rate_limit"
                       "title" "Provider rate-limited"
                       "explanation" "the provider is throttling new requests."
                       "next_step" "wait and retry, or switch provider/model."
                       "message" "Flattened fallback must not be painted."
                       "status" 429
                       "provider" "anthropic"
                       "request_id" "req_167"
                       "attempts" [{"provider" "anthropic"
                                    "model" "claude-opus-4"
                                    "status" 429
                                    "reason" "rate-limit"}]}]}
           {:id "error-mixed"
            :role :assistant
            :content [{"type" "prose" "markdown" "The first step worked."}
                      {"type" "error" "code" "runtime_failed" "message" "The next step failed."}]}
           {:id "error-legacy"
            :role :assistant
            :content [{"type" "error" "code" "runtime_failed" "message" "The next step failed."}]}
           {:id "council-closed"
            :role :user
            :text council/request-text
            :request-kind :council
            :council council/council-entry}
           {:id "council-open"
            :role :user
            :text council/request-text
            :request-kind :council
            :council council/council-entry
            :open true}
           {:id "code-python"
            :role :assistant
            :text (str "```python\nmessage = \"" (apply str (repeat 60 "ab")) "\"\n```")}
           {:id "code-plain"
            :role :assistant
            :text (str "```\njavascript:(function(){" (apply str (repeat 100 "ab")) "})();\n```")}
           {:id "code-ansi"
            :role :assistant
            :text (str "```clojure\n\u001b[32m" (apply str (repeat 100 "ab")) "\u001b[0m\n```")}]
          (map-indexed (fn [i data]
                         {:id (str "link-" i) :role :user :text (get data "text")})
                       (get (json/read-json (slurp (io/resource
                                                     "vis-contract/fixtures/message-links.json")))
                            "cases"))))

(defn- paint
  [{:keys [content iterations text open ticker digest-open] :as message} width opts]
  (let [text
        (if content (chat/content->markdown content) text)

        message
        (assoc message :text text)

        scope
        {:session-id "golden"
         :session-turn-id (:id message)
         :detail-expansions (cond open {:vis.channel-tui/expand-all-details? true}
                                  digest-open {["golden"
                                                (#'render/detail-node-id
                                                 {:session-turn-id (:id message)
                                                  :iteration-number 1
                                                  :section :iteration
                                                  :kind :digest})]
                                               true})}

        settings
        {:show-thinking false :show-iterations true}

        rendered
        (cond ticker (let [{:keys [lines line-meta]} (ticker-layout ticker width settings)]
                       (assoc message
                         :prewrapped-lines lines
                         :line-meta line-meta
                         :status :running))
              iterations (let [{:keys [lines line-meta]} (render/format-answer-with-thinking-data*
                                                           text
                                                           iterations
                                                           width
                                                           settings
                                                           nil
                                                           false
                                                           scope)]
                           (assoc message
                             :prewrapped-lines lines
                             :line-meta line-meta))
              :else (virtual/project-message message width settings scope))

        rows
        35]

    (.beginFrame interactions/hit-map)
    (try (last (:frames (grid/capture!
                          {:cols (+ width 4)
                           :rows rows
                           :paint!
                           (fn [{:keys [^TextGraphics g]}]
                             (doto g
                               (.setBackgroundColor theme/terminal-bg)
                               (.setForegroundColor theme/text-fg)
                               (.fill \space))
                             (render/draw-chat-bubble! g rendered 2 1 width {:viewport-h rows}))}
                          opts)))
         (finally (.reset interactions/hit-map)))))

(defn- paint-component
  [block width opts]
  (let [entries (#'render/activity-content-entries [block] (+ width 4) 0 "golden" false)]
    (last
      (:frames
        (grid/capture! {:cols (+ width 4)
                        :rows (count entries)
                        :paint! (fn [{:keys [^TextGraphics g]}]
                                  (doto g
                                    (.setBackgroundColor theme/terminal-bg)
                                    (.setForegroundColor theme/text-fg)
                                    (.fill \space))
                                  (doseq [[y {:keys [line meta]}] (map-indexed vector entries)]
                                    (#'render/draw-bubble-row!
                                     g
                                     {:answer-start 0
                                      :bg-color theme/terminal-bg
                                      :btop 0
                                      :bubble-w (+ width 2)
                                      :bx 0
                                      :fg-color theme/dialog-fg
                                      :h-pad 2
                                      :line-meta [meta]
                                      :lines [line]
                                      :lines-offset y
                                      :viewport-top 0
                                      :zone-bg theme/terminal-bg
                                      :zone-fg theme/dialog-fg}
                                     y)))}
                       opts)))))

(defn export!
  "Write the transcript grids and return their count."
  [out-dir]
  (let [previous
        @theme/active-theme-id

        cases
        (vec (cases))

        ids
        (sort (keys shared-theme/built-in-themes))

        widths
        [36 96]]

    (try (doseq [theme-id
                 ids

                 :let [colors
                       (#'gallery/palette (theme/apply-theme! theme-id))]
                 width
                 widths

                 {:keys [id block] :as case}
                 cases

                 :let [name
                       (str id "-" width)

                       input
                       (str "golden/transcript/inputs/" name ".json")

                       opts
                       {:id (str theme-id "/" name)
                        :theme theme-id
                        :source {:renderer (if block
                                             "com.blockether.vis.tui.render/draw-bubble-row!"
                                             "com.blockether.vis.tui.render/draw-chat-bubble!")
                                 :input input}
                        :palette colors}]]

           (#'gallery/write-input!
            (io/file out-dir "inputs" (str name ".json"))
            (assoc case :width width))
           (grid/write-grid! (io/file out-dir theme-id (str name ".json"))
                             (if block (paint-component block width opts) (paint case width opts))))
         (* (count ids) (count widths) (count cases))
         (finally (theme/apply-theme! previous)))))
