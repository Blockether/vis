(ns com.blockether.vis.tui.golden.apps
  "Capture the production app paint after each review key."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.tui.app-log :as log]
            [com.blockether.vis.tui.app-surface :as surface]
            [com.blockether.vis.tui.app-media-test :as media-test]
            [com.blockether.vis.tui.app-surface-test :as surface-test]
            [com.blockether.vis.tui.capture :as cap]
            [com.blockether.vis.tui.golden.grid :as grid]
            [com.blockether.vis.tui.interactions :as hits]
            [com.blockether.vis.tui.primitives :as p]
            [com.blockether.vis.tui.shared-theme :as shared]
            [com.blockether.vis.tui.theme :as theme])
  (:import [com.googlecode.lanterna.screen Screen]
           [java.time Instant]
           [java.util TimeZone]))

(defn- fixture [name]
  (json/read-json (slurp (io/resource (str "vis-contract/fixtures/" name ".json")))))

(defn- cases []
  (let [review @#'surface-test/view
        diff (fixture "diff")
        envelope (get (fixture "mcp-app") "envelope")
        picture (get (first (get (fixture "app-pictures") "accepted")) "picture")
        log-entry (get-in (fixture "app-log") ["cases" 0 "expect" "last"])
        text-view {:id "empty" :title (get-in envelope ["tool" "title"]) :nodes []}]
    [["empty" :sidebar text-view [[]]]
     ["modal" :chat text-view [[]]]
     ["global" :global (assoc text-view :is-archived true) [[]]]
     ["away" :sidebar (assoc text-view :is-stale true :is-reconnectable true) [[]]]
     ["form" :chat (assoc-in @#'surface-test/composed-app [:nodes 3 :is-open] true)
      [[] [:down] [:escape]]]
     ["map" :sidebar (#'surface-test/canvas-view {}) [[\m] [\m :tab] [\m \+]]]
     ["map-links" :sidebar (#'surface-test/canvas-view
                            {:zoom 1.0
                             :cards [{:id "a" :title "First" :text "Prepare"}
                                     {:id "b" :title "Second" :text "Review" :edges [{:from "a" :label "next" :line :dashed}]}]})
      [[\m] [\m :tab]]]
     ["locked-map" :sidebar (#'surface-test/canvas-view {:is-locked true :zoom 1.0 :focus "b"})
      [[\m] [\m :left \-]]]
     ["review" :sidebar review [[] [:down] [:down :enter] [:end :enter]]]
     ["closed" :sidebar (assoc review :is-closed true) [[:down :enter]]]
     ["diff" :sidebar {:id "diff-app" :seq 1 :title "Changes"
                        :nodes [{:id "diff" :type :diff :patch (get diff "patch")}]}
      [[:down] [\u :down] [\f \t \i]]]
     ["log" :log (assoc text-view :log (conj @#'media-test/entries
                                             {:seq 4 :at (get log-entry "at")
                                              :level (get log-entry "level") :source (get log-entry "source")
                                              :message (get log-entry "message")}))
      [[] [:down :enter] [:down :enter \f \f]]]
     ["picture" :sidebar (assoc text-view :nodes [(merge (#'media-test/image-node)
                                                          {:data (get picture "data") :media-type (get picture "media_type")
                                                           :width 3 :height 2})]) [[] [\v]]]]))

(defn- app-geometry [surface-type state cols rows view]
  (if (= surface-type :sidebar)
    (surface/pane-measure state 0 0 cols rows view)
    (surface/measure state cols rows view)))

(defn- paint! [{:keys [surface-type view cols rows keys]}]
  (fn [{:keys [g ^Screen screen]}]
    (let [c (when (= surface-type :log) (log/component (constantly view)))
          measure (if c (:measure c) #(app-geometry surface-type %1 %2 %3 %4))
          geom (fn [state] (if c (measure state cols rows) (measure state cols rows view)))
          reconcile (if c (:reconcile c) surface/reconcile)
          init (if c (:init c) (surface/initial-state))
          state (reduce (fn [state key]
                          (let [geometry (geom state)
                                next (if c
                                       ((:on-key c) state (cap/key-stroke key) geometry)
                                       (surface/handle-key state (cap/key-stroke key) geometry {:activate! (constantly nil)}))]
                            (reconcile next (geom next))))
                        (reconcile init (geom init)) keys)]
      (binding [hits/hit-map (hits/create-hit-map)]
        ((if c (:paint c) #'surface/paint!) g state (geom state)))
      (.refresh screen))))

(defn- write-input! [out-dir name input]
  (let [file (io/file out-dir "inputs" (str name ".json"))]
    (io/make-parents file)
    (spit file (str (json/write-json-str (wire/->wire input) :escape-slash false) "\n"))))

(defn- log-clock-cases []
  (let [original (TimeZone/getDefault)]
    (try
      (vec (for [zone ["Europe/Warsaw" "America/Los_Angeles"]
                 :let [_ (TimeZone/setDefault (TimeZone/getTimeZone ^String zone))]
                 stamp ["2025-01-15T00:12:34.567Z" "2025-07-15T00:12:34.567Z"]
                 :let [entry {:at (.toEpochMilli (Instant/parse stamp)) :message "Log entry"}]]
             {:zone zone :entry entry :text (log/entry-text entry 80)}))
      (finally (TimeZone/setDefault original)))))

(defn export!
  "Write the app grids, wire inputs and width corpus. Return the grid count."
  [out-dir]
  (let [previous @theme/active-theme-id
        zone (TimeZone/getDefault)
        cases (vec (for [[name surface-type view walks] (cases)
                         cols [44 116]
                         [i keys] (map-indexed vector walks)]
                     [(str name "-" cols "-" i) {:surface-type surface-type :view view :cols cols :rows 24 :keys keys}]))
        ids (sort (keys shared/built-in-themes))]
    (try
      (write-input! out-dir "log-clock" (log-clock-cases))
      ;; Use the fixture time zone for log grids, not the caller time zone.
      (TimeZone/setDefault (TimeZone/getTimeZone "UTC"))
      (doseq [[name input] cases]
        (write-input! out-dir name (update input :keys #(mapv str %))))
      (write-input! out-dir "cell-width" (mapv (fn [s] {:text s :width (p/display-width s)})
                                               ["x" "界a" "🚀" "👩‍💻" "é" "┌─┐" "🇵🇱"]))
      (doseq [id ids
              :let [palette (into (sorted-map)
                                  (map (fn [[role rgb]] [role (apply format "#%02x%02x%02x" rgb)]))
                                  (:palette (theme/apply-theme! id)))]
              [name {:keys [cols rows surface-type] :as input}] cases]
        (let [renderer (if (= surface-type :log) "com.blockether.vis.tui.app-log/component"
                           "com.blockether.vis.tui.app-surface/paint!")
              options {:id (str "apps/" id "/" name) :theme id :palette palette
                       :source {:renderer renderer :input (str "golden/apps/inputs/" name ".json")}}
              result (grid/capture! {:cols cols :rows rows :paint! (paint! input)} options)]
          (grid/write-grid! (io/file out-dir id (str name ".json")) (last (:frames result)))))
      (* (count ids) (count cases))
      (finally
        (TimeZone/setDefault zone)
        (theme/apply-theme! previous)))))
