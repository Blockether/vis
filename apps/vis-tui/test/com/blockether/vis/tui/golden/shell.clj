(ns com.blockether.vis.tui.golden.shell
  "Capture the production shell with fixed gateway facts and clock."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [com.blockether.vis.tui.client :as client]
            [com.blockether.vis.tui.footer :as footer]
            [com.blockether.vis.tui.frame :as frame]
            [com.blockether.vis.tui.golden.grid :as grid]
            [com.blockether.vis.tui.header :as header]
            [com.blockether.vis.tui.input :as input]
            [com.blockether.vis.tui.interactions :as hit]
            [com.blockether.vis.tui.primitives :as p]
            [com.blockether.vis.tui.screen :as screen]
            [com.blockether.vis.tui.scroll :as scroll]
            [com.blockether.vis.tui.shared-theme :as shared-theme]
            [com.blockether.vis.tui.state :as state]
            [com.blockether.vis.tui.theme :as theme]))

(def ^:private clock 12000)
(def ^:private session-id "123e4567-e89b-12d3-a456-426614174000")
(def ^:private usage {:tokens {"input" 100 "output" 20 "cached" 70} :cost {"total_cost" 0.0123}})
(def ^:private goal {"objective" "Verify the usage footer"
                    "status" "active" "time_used_ms" 1000 "updated_at" 11000})
(def ^:private git-status {"is_workspace" true "repo" "vis" "branch" "main"
                           "modified" 2 "created" 3 "deleted" 1 "ahead" 4 "behind" 1})
(def ^:private cases
  {"header" {:title "Chat" :session-id session-id
             :channel-status [{:text "● Recording 00:01" :level "warn" :updated-at-ms 11}
                              {:text "Voice response complete" :phase "ready" :updated-at-ms 12}]}
   "header-long" {:title "A current conversation with a very long title that cannot fit in an eighty column header"
                  :session-id session-id :tabs [{:title "Other conversation"}]}
   "footer" {:session-id session-id :messages [usage] :goal goal :git git-status}
   "footer-quota" {:session-id session-id :provider "openai-codex"
                   :limits {"status" "ok"
                            "dynamic" {"limits" [{"id" "chat" "label" "Chat" "is_unlimited" true}
                                                  {"id" "completions" "label" "Completions" "is_unlimited" true}
                                                  {"id" "codex-5h" "label" "Codex 5h quota (%)"
                                                   "kind" "rate" "limit" 100 "remaining" 45}]}}}
   "footer-grouped" {:session-id session-id :provider "openai-codex"
                     :limits {"status" "ok"
                              "dynamic" {"limits" [{"label" "Codex 7d"
                                                    "presentation" {"footer" {"rank" 1 "text" "Codex 7d 85%" "group_label" "Codex" "grouped_text" "7d 85%"}}}
                                                   {"label" "Codex 5h"
                                                    "window" {"resets_at_ms" 6912000}
                                                    "presentation" {"footer" {"rank" 0 "text" "Codex 5h 76%" "group_label" "Codex" "grouped_text" "5h 76%"}}}]}}}
   "model-footer" {:session-id session-id :provider "openai" :model "google/gemma-4-12b-qat"
                   :cycle [2 3]}
   "frame" {:dock 2 :attachments 3 :composer 3}
   "empty" {}
   "empty-session" {:session-id session-id}
   "empty-zen" {:zen true :session-id session-id}
   "empty-loading" {:session-id session-id :loading true}
   "empty-building" {:loading true :building true}
   "empty-agent" {:title "Child" :session-id session-id :parent "leader"}})

(defn- app-db
  [{:keys [title session-id parent channel-status tabs goal git messages provider model zen loading building limits]}]
  {:title title
   :session (when session-id
              (cond-> {:id session-id :goal goal}
                parent (assoc :agent {:parent-id parent})))
   :channel-status (into {} (map-indexed (fn [i entry] [i (-> entry (update :level keyword) (update :phase keyword))])) channel-status)
   :active-tab-id (when building :active)
   :tabs (if building [{:id :active :build-id "build"}] tabs)
   :messages (or messages [])
   :input (input/empty-input)
   :scroll scroll/follow
   :workspace (when git {"git" git})
   :settings {:zen-mode zen}
   :pending-sends []
   :detail-expansions {}
   :live-views []
   :provider-limits (when limits {:provider-id (keyword provider) :report (#'client/provider-limits<-wire limits)})
   :loading? loading
   :session-model-pref (when (or provider model) {:provider provider :model model})})

(defn- paint-layout!
  [g cols rows values]
  (let [labels {:header "H" :header-gap "·" :transcript "T" :dock "D"
                :echo "E" :attachments "A" :composer "C" :footer "F"}
        cell-role {:header theme/header-fg :header-gap theme/text-fg :transcript theme/text-fg
                   :dock theme/footer-fg-strong :echo theme/footer-fg-muted
                   :attachments theme/dialog-fg :composer theme/box-fg :footer theme/footer-fg}
        painters (into {}
                       (map (fn [id]
                              [id (fn [graphics _]
                                    (p/set-colors! graphics (cell-role id) theme/terminal-bg)
                                    (doseq [row (range rows)]
                                      (p/put-str! graphics 0 row (apply str (repeat cols (labels id))))))]))
                       frame/section-order)
        layout (frame/layout cols rows (assoc values :header 3) painters)]
    (doseq [id frame/section-order] (frame/paint! g layout id))))

(defn- paint!
  [kind input cols rows g surface]
  (let [db (app-db input)]
    (.reset hit/hit-map)
    (.beginFrame hit/hit-map)
    (try
      (with-redefs [state/app-db (atom db)
                    state/model-cycle-position (constantly (:cycle input))
                    client/get-router (constantly nil)
                    client/gateway-session-model-cached (constantly nil)
                    client/gateway-session-default-model-cached (constantly nil)
                    client/show-notifications! (constantly nil)]
        (case kind
          ("header" "header-long") (header/draw-header! g db 0 cols)
          ("footer" "footer-quota" "footer-grouped") (footer/draw-footer! g db 0 cols clock)
          "model-footer" (with-redefs-fn {#'footer/build-segments (constantly [])
                                          #'footer/build-limits-segments (constantly [])}
                           #(footer/draw-footer! g db 0 cols clock))
          "frame" (paint-layout! g cols rows input)
          (with-bindings {#'screen/*skip-frame-refresh?* true}
            (#'screen/render-frame! surface cols rows db clock))))
      (finally (.reset hit/hit-map)))))

(defn- renderer [kind]
  (str "com.blockether.vis.tui."
       (case kind
         ("header" "header-long") "header/draw-header!"
         ("footer" "footer-quota" "footer-grouped") "footer/draw-footer!"
         "model-footer" "model-footer/segments"
         "frame" "frame/layout"
         "screen/render-frame!")))

(defn- export-case!
  [out-dir theme-id palette kind input [cols rows]]
  (let [rows (case kind ("header" "header-long") 3 ("footer" "footer-quota" "footer-grouped" "model-footer") 2 rows)
        reference (str "golden/shell/inputs/" kind ".json")
        id (str kind "-" cols "x" rows "-" theme-id)
        opts {:id (str "shell/" id) :theme theme-id :palette palette
              :source (array-map :renderer (renderer kind) :input reference)}
        captured (grid/capture! {:cols cols :rows rows
                                 :paint! (fn [{:keys [g screen]}]
                                           (paint! kind input cols rows g screen))}
                                opts)]
    (grid/write-grid! (io/file out-dir (str id ".json")) (last (:frames captured)))))

(defn export!
  "Write the shell surfaces in each built-in theme. Return the number of grids."
  [out-dir]
  (let [previous @theme/active-theme-id
        zone (java.util.TimeZone/getDefault)
        sizes [[80 24] [120 40] [200 60]]
        ids (sort (keys shared-theme/built-in-themes))]
    (java.util.TimeZone/setDefault (java.util.TimeZone/getTimeZone "UTC"))
    (try
      (doseq [[kind values] cases]
        (let [file (io/file out-dir "inputs" (str kind ".json"))]
          (io/make-parents file)
          (spit file (str (json/write-json-str (assoc values :now-ms clock) :escape-slash false) "\n"))))
      (doseq [id ids
              :let [palette (into (sorted-map)
                                  (map (fn [[role rgb]] [role (apply format "#%02x%02x%02x" rgb)]))
                                  (:palette (theme/apply-theme! id)))]
              [kind input] (sort-by key cases)
              size sizes]
        (export-case! out-dir id palette kind input size))
      (* (count ids) (count sizes) (count cases))
      (finally (theme/apply-theme! previous)
               (java.util.TimeZone/setDefault zone)))))
