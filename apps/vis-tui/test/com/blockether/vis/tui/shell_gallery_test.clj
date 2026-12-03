(ns com.blockether.vis.tui.shell-gallery-test
  "Bash Activity rows of the shared fixture, painted by the production TUI renderer.

   The engine writes `activity-shell.json` from real command results
   (`shell-gallery-test/regenerate!` in the engine tests), so these pictures show
   the rows that the engine sends. Write the PNGs and look at them:

     (require (quote com.blockether.vis.tui.shell-gallery-test) :reload)
     (com.blockether.vis.tui.shell-gallery-test/write-gallery! \"/tmp/vis-tui\")"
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
  (json/read-json (slurp (io/resource "vis-contract/fixtures/activity-shell.json"))))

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
  [entries open?]
  (render/format-answer-with-thinking-data*
    ""
    [{:forms [{:code
               (str/join
                 "\n"
                 (map #(str "run(" (json/write-json-str (get % "command") :escape-slash false) ")")
                      entries))
               :stdout ""
               :duration-ms 1200
               :activity (projection entries)}]}]
    (- cols 4)
    {:show-thinking false :show-iterations true}
    nil
    false
    {:session-id "shell-gallery" :detail-expansions {:vis.channel-tui/expand-all-details? open?}}))

(defn- capture
  [open?]
  (let [entries
        (entries)

        {:keys [lines line-meta]}
        (rendered entries open?)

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
  "Write the closed and the open Bash gallery as PNGs in OUT-DIR. Returns the paths."
  [out-dir]
  (mapv (fn [[open? file]]
          (let [captured (capture open?)]
            (when-let [error (:error captured)]
              (throw error))
            (cap/shot!
              {:grid (last (:frames captured)) :out (str (io/file out-dir file)) :font-size 18})))
        [[false "shell-activity.png"] [true "shell-activity-open.png"]]))

(defdescribe shell-gallery-test
             (it "paints every engine row of the shared Bash fixture"
                 (let [captured
                       (capture true)

                       text
                       (cap/frame-text captured)]

                   (expect (nil? (:error captured)))
                   (doseq [row
                           (:rows (projection (entries)))

                           :let [headline
                                 (get-in row [:presentation :headline])]]

                     (expect (str/includes? text (subs headline 0 (min 12 (count headline))))
                             headline)))))
