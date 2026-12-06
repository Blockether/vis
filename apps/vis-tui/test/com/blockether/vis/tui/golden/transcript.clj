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

(defn- cases
  []
  (concat (rich-cases)
          (for [[id rows] [["test" [@#'rich/test-receipt]] ["lint" [@#'rich/lint-receipt]]
                           ["both" [@#'rich/test-receipt @#'rich/lint-receipt]]]]
            {:id (str "receipt-" id)
             :role :assistant
             :text ""
             :iterations [{:forms [{:activity {:rows rows}}]}]
             :open true})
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
  [{:keys [content iterations text open] :as message} width opts]
  (let [text
        (if content (chat/content->markdown content) text)

        message
        (assoc message :text text)

        scope
        {:session-id "golden"
         :session-turn-id (:id message)
         :detail-expansions (when open {:vis.channel-tui/expand-all-details? true})}

        settings
        {:show-thinking false :show-iterations true}

        rendered
        (if iterations
          (let [{:keys [lines line-meta]} (render/format-answer-with-thinking-data* text
                                                                                    iterations
                                                                                    width
                                                                                    settings
                                                                                    nil
                                                                                    false
                                                                                    scope)]
            (assoc message
              :prewrapped-lines lines
              :line-meta line-meta))
          (virtual/project-message message width settings scope))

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
