(ns com.blockether.vis.tui.cancelled-gallery-test
  "Cancelled Activity rows of the shared fixture, painted by the production TUI renderer.

   The engine writes `activity-cancelled.json` from cancelled tool calls
   (`cancelled-gallery-test/regenerate!` in the engine tests), so these pictures show
   the rows that the engine sends. Write the PNGs and look at them:

     (require (quote com.blockether.vis.tui.cancelled-gallery-test) :reload)
     (com.blockether.vis.tui.cancelled-gallery-test/write-gallery! \"/tmp/vis-tui\")"
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.activity :as activity]
            [com.blockether.vis.tui.capture :as cap]
            [com.blockether.vis.tui.interactions :as interactions]
            [com.blockether.vis.tui.render :as render]
            [com.blockether.vis.tui.theme :as theme]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [com.googlecode.lanterna.screen TerminalScreen]))

(def ^:private cols 100)

(defn- entries
  []
  (json/read-json (slurp (io/resource "vis-contract/fixtures/activity-cancelled.json"))))

(defn- projection
  "All fixture rows as the Activity of one Python form, in fixture order."
  [entries]
  (let [rows
        (into []
              (comp (mapcat #(get-in % ["projection" "rows"]))
                    (map-indexed #(assoc %2 "sequence" (inc %1))))
              entries)

        state
        #(count (filter (fn [row]
                          (= % (get row "state")))
                        rows))]

    (activity/from-wire {"state" (if (pos? (state "running")) "running" "succeeded")
                         "counts" {"running" (state "running")
                                   "succeeded" (state "succeeded")
                                   "failed" (state "failed")
                                   "cancelled" (state "cancelled")}
                         "rows" rows})))

(defn- rendered
  [entries expansions]
  (render/format-answer-with-thinking-data*
    ""
    [{:forms [{:code
               (str/join
                 "\n"
                 (map #(str (get % "operation") "(...)")
                      entries))
               :stdout ""
               :duration-ms 1200
               :activity (projection entries)}]}]
    (- cols 4)
    {:show-thinking false :show-iterations true}
    nil
    false
    {:session-id "cancelled-gallery" :detail-expansions expansions}))

(def ^:private all-open {:vis.channel-tui/expand-all-details? true})

(defn- expansions
  "The fold state of one picture. Closed means the turn, the Activity band and the Bash group
   are open and each command row is closed: that is the list a person reads first."
  [entries open?]
  (if open?
    all-open
    (into {}
          (comp (keep :node-id)
                (filter #(re-find #"(?:digest|#band|#group)$" %))
                (map (fn [node-id]
                       [["cancelled-gallery" node-id] true])))
          (:line-meta (rendered entries all-open)))))

(defn- capture
  [open?]
  (let [entries
        (entries)

        {:keys [lines line-meta]}
        (rendered entries (expansions entries open?))

        rows
        (+ 2 (count lines))]

    (cap/capture!
      {:cols cols
       :rows rows
       :paint! (fn [{:keys [screen]}]
                 (let [g (.newTextGraphics ^TerminalScreen screen)]
                   (doto g
                     (.setBackgroundColor theme/terminal-bg)
                     (.setForegroundColor theme/text-fg)
                     (.fill \space))
                   (.beginFrame interactions/hit-map)
                   (render/draw-chat-bubble!
                     g
                     {:role :assistant :text "" :prewrapped-lines lines :line-meta line-meta}
                     2
                     1
                     (- cols 4)
                     {:viewport-h rows})
                   (.commitFrame interactions/hit-map)
                   (.refresh ^TerminalScreen screen)))})))

(defn write-gallery!
  "Write the cancelled gallery with closed rows and with open rows as PNGs in OUT-DIR. Returns the paths."
  [out-dir]
  (mapv (fn [[open? file]]
          (let [captured (capture open?)]
            (when-let [error (:error captured)]
              (throw error))
            (cap/shot!
              {:grid (last (:frames captured)) :out (str (io/file out-dir file)) :font-size 18})))
        [[false "cancelled-activity.png"] [true "cancelled-activity-open.png"]]))

(defdescribe cancelled-gallery-test
             ;; User report: a cancelled test run showed the hollow mark of a step that has not
             ;; begun, and its open row said "interrupted" a second time.
             (it "marks each cancelled row with the stop mark and says interrupted nowhere"
                 (let [text (cap/frame-text (capture true))]
                   (doseq [{:strs [projection]} (entries)
                           :let [headline (get-in projection ["rows" 0 "presentation" "headline"])]]
                     (expect (str/includes? text (str "! " headline)) headline))
                   (expect (not (str/includes? text "interrupted"))))))
