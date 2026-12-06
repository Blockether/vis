(ns com.blockether.vis.tui.golden.voice
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [com.blockether.vis.tui.shared-theme :as shared-theme]
            [com.blockether.vis.tui.client :as vis]
            [com.blockether.vis.tui.components :as components]
            [com.blockether.vis.tui.golden.grid :as grid]
            [com.blockether.vis.tui.keymap :as keymap]
            [com.blockether.vis.tui.primitives :as p]
            [com.blockether.vis.tui.recordings :as recordings]
            [com.blockether.vis.tui.screen :as screen]
            [com.blockether.vis.tui.state :as state]
            [com.blockether.vis.tui.theme :as theme]
            [com.blockether.vis.tui.voice-input :as input]
            [com.blockether.vis.tui.voice-output :as output]
            [com.blockether.vis.tui.voice-recorder :as recorder]))

(def ^:private audio-rows
  [{"turn_id" "t1"
    "attachments" [{"id" "att-1" "source" "user" "media_type" "audio/mp4" "filename" "memo.m4a"}
                   {"id" "att-2" "source" "user" "media_type" "image/png" "filename" "chart.png"}]
    "iterations" [{"id" "it-1"
                   "attachments" [{"index" 1 "media_type" "audio/mpeg" "filename" "answer.mp3"}]}]}])

(defn- reference-entries []
  (recordings/session-recordings
    (mapcat (fn [{:strs [turn_id attachments iterations]}]
              [{:role :user :recordings (recordings/persisted-recordings turn_id attachments)}
               {:role :assistant
                :traces (mapv (fn [{:strs [id attachments]}]
                                {:iteration-id id :attachments attachments})
                              iterations)}])
            audio-rows)))

(defn- capture-events [f]
  (let [events (atom [])]
    (with-redefs [vis/publish-channel-event! (fn [_ event] (swap! events conj event))]
      (f))
    @events))

(defn- status-events []
  (let [previous @input/state
        start-ticker (ns-resolve 'com.blockether.vis.tui.voice-input 'start-ticker!)
        transcribe (ns-resolve 'com.blockether.vis.tui.voice-input 'transcribe-and-insert!)
        line-plays (ns-resolve 'com.blockether.vis.tui.voice-output 'line-plays?)
        play-file (ns-resolve 'com.blockether.vis.tui.voice-output 'play-file!)
        events
        (try
          (reset! input/state {:recorder nil :ticker nil :transcribing? false})
          (capture-events
            #(with-redefs-fn {start-ticker (constantly nil)
                              #'recorder/start! (constantly {})
                              #'recorder/stop! (constantly "/tmp/clip.wav")
                              #'vis/gateway-transcribe-audio!
                              (fn [_ _ {:keys [on-progress]}]
                                (doseq [job [{"phase" "preparing"}
                                             {"phase" "downloading" "progress" 40}
                                             {"phase" "transcribing"}
                                             {"phase" "transcribing" "progress" 70}
                                             {"phase" "done"}]]
                                  (on-progress job))
                                (throw (ex-info "Test gateway unavailable" {})))}
               (fn []
                 (input/start-recording! {:workspace-id :tab-1 :session-id "s1"})
                 (input/cancel-recording! {})
                 @(transcribe "/tmp/clip.wav" "s1" :tab-1))))
          (finally (reset! input/state previous)))
        recorded (capture-events
                   #(with-redefs-fn {#'vis/worker-future (fn [_ f] (f))
                                     line-plays (constantly true)
                                     play-file (fn [_ _ progress] (progress 2.5 65.0))}
                      (fn []
                        (output/play-recording! {:title (:filename (last (reference-entries)))
                                                 :hint (str (keymap/label-for :play-recording) " stops")
                                                 :load! (constantly {:file nil :is-temp false})})
                        (output/play-recording! {:title "a中 é ┌ 🚀.wav"
                                                 :load! (constantly {:file nil :is-temp false})}))))
        spoken (capture-events
                 #(with-redefs-fn {#'vis/worker-future (fn [_ f] (f))
                                   #'vis/gateway-synthesize-speech!
                                   (fn [& _] (java.io.File/createTempFile "vis-voice-golden-" ".wav"))
                                   play-file (fn [_ _])}
                    (fn [] (output/speak! "s1" "Hello"))))
        conversation (get-in (#'state/sync-voice-conversation-status {:voice-conversation? true})
                             [:channel-status :voice/conversation])]
    (into (mapv vector
                ["recording" "sending" "preparing" "downloading" "transcribing"
                 "transcribing-percent" "done" "failed"]
                (filter #(= :status/set (:op %)) events))
          (concat (map vector ["loading" "playing" "loading-unicode" "playing-unicode"] (filter #(= :status/set (:op %)) recorded))
                  [["speaking" (first (filter #(= :status/set (:op %)) spoken))]
                   ["conversation" conversation]
                   ["idle" nil]]))))

(defn- palette [theme-map]
  (into (sorted-map)
        (map (fn [[role rgb]] [role (apply format "#%02x%02x%02x" rgb)]))
        (:palette theme-map)))

(defn- input! [out-dir id value]
  (let [file (io/file out-dir "inputs" (str id ".json"))]
    (io/make-parents file)
    (spit file (str (json/write-json-str value :escape-slash false) "\n"))))

(defn- status-grid [cols {:keys [text level]} opts]
  (first (:frames
           (grid/capture! {:cols cols :rows 1
                           :paint! (fn [{:keys [g]}]
                                     (p/set-colors! g theme/footer-fg theme/terminal-bg)
                                     (p/fill-rect! g 0 0 cols 1)
                                     (components/notification-slot! g 0 0 (p/ellipsize text cols) level))}
                          opts))))

(defn- picker-grid [cols rows selected opts]
  (let [entries (reference-entries)
        keys (if (zero? selected) [:esc] [:down :esc])]
    (with-redefs-fn {(ns-resolve 'com.blockether.vis.tui.screen 'with-dialog-lock) (fn [f] (f))}
      #(last (:frames
               (grid/capture! {:cols cols :rows rows :keys keys
                               :paint! (fn [{:keys [screen]}] (#'screen/pick-recording! screen entries))}
                              opts))))))

(defn export!
  "Write the voice status and recording picker grids. Return the number of grids."
  [out-dir]
  (let [previous @theme/active-theme-id
        cases (status-events)
        ids (sort (keys shared-theme/built-in-themes))
        count* (atom 0)]
    (try
      (input! out-dir "speech-text"
              (mapv (fn [markdown] {:markdown markdown :text (vis/extract-text markdown)})
                    ["# Title\n\nHello **there**. [Link](https://vis.example/) and `code`."
                     "Only speak this.  \nNext line.\n\n```python\nprint('no')\n```"
                     "> A quote.\n\n- First\n- Second"
                     "## No speech\n\n| Header |\n| --- |\n| cell |"
                     "![alt text](picture.png) and <https://vis.example/>"]))
      (doseq [[case-id event] cases]
        (input! out-dir (str "status-" case-id) (select-keys event [:text :level])))
      (doseq [selected [0 1]]
        (input! out-dir (str "picker-" selected) {:selected selected :turns audio-rows}))
      (doseq [theme-id ids
              :let [colors (palette (theme/apply-theme! theme-id))]
              [kind id payload] (concat (map (fn [[id event]] [:status (str "status-" id) event]) cases)
                                        (map (fn [selected] [:picker (str "picker-" selected) selected]) [0 1]))
              cols [24 92]]
        (let [name (str id "-" cols)
              renderer (case kind
                         :status "com.blockether.vis.tui.components/notification-slot!"
                         :picker "com.blockether.vis.tui.screen/pick-recording!")
              opts {:id (str "voice/" theme-id "/" name) :theme theme-id :palette colors
                    :source {:renderer renderer :input (str "golden/voice/inputs/" id ".json")}}
              captured (case kind
                         :status (status-grid cols payload opts)
                         :picker (picker-grid cols (if (= cols 24) 10 20) payload opts))]
          (grid/write-grid! (io/file out-dir theme-id (str name ".json")) captured)
          (swap! count* inc)))
      @count*
      (finally (theme/apply-theme! previous)))))
