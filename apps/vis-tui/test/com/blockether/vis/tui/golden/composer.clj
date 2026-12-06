(ns com.blockether.vis.tui.golden.composer
  "Export composer paints and the input walks that lead to them."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [com.blockether.vis.tui.command-suggest :as command]
            [com.blockether.vis.tui.composer-attachment-rail-test :as rail-test]
            [com.blockether.vis.tui.composer-image-references-test :as image-test]
            [com.blockether.vis.tui.file-picker :as picker]
            [com.blockether.vis.tui.file-suggest :as files]
            [com.blockether.vis.tui.golden.grid :as grid]
            [com.blockether.vis.tui.input :as input]
            [com.blockether.vis.tui.interactions :as hits]
            [com.blockether.vis.tui.queue-tray :as queue]
            [com.blockether.vis.tui.queue-tray-test]
            [com.blockether.vis.tui.render :as render]
            [com.blockether.vis.tui.shared-theme :as shared]
            [com.blockether.vis.tui.theme :as theme])
  (:import [com.googlecode.lanterna.input KeyStroke KeyType]))

(def ^:private roles
  ["text-fg" "terminal-bg" "border-fg" "box-fg" "box-bg" "input-field-bg"
   "code-block-fg" "code-block-bg" "code-border-fg" "dialog-bg" "dialog-fg"
   "dialog-border" "dialog-title-bg" "dialog-title-fg" "dialog-hint"
   "header-active-tab-fg" "header-active-tab-bg" "header-active-tab-accent"
   "link-chrome-hover-fg" "dialog-hint-key"])

(defn- palette []
  (assoc (into (sorted-map)
               (keep (fn [role]
                       (when-let [v (ns-resolve 'com.blockether.vis.tui.theme (symbol role))]
                         [role (grid/color (var-get v))])))
               roles)
    "queue-button-bg" (grid/color (theme/zebra-bg (theme/zebra-bg theme/terminal-bg)))))

(defn- key-stroke [s]
  (case s
    "left" (KeyStroke. KeyType/ArrowLeft false false)
    "right" (KeyStroke. KeyType/ArrowRight false false)
    "backspace" (KeyStroke. KeyType/Backspace false false)
    "newline" (KeyStroke. KeyType/Enter false false true)
    "escape" (KeyStroke. KeyType/Escape false false)
    "home" (KeyStroke. KeyType/Home false false)
    "end" (KeyStroke. KeyType/End false false)
    (case (count s)
      1 (KeyStroke. (Character/valueOf (.charAt ^String s 0)) false false)
      3 (KeyStroke. (Character/valueOf (.charAt ^String s 2)) (= \C (first s)) (= \M (first s))))))

(defn- walk [text keys]
  (reduce (fn [editor key] (:state (input/handle-key (key-stroke key) editor)))
          (input/paste-text (input/empty-input) (or text ""))
          keys))

(def ^:private commands
  [{:id "reload" :label "Reload the active extension"}
   {:id "rename" :label "Rename the session"
    :args [{:name "title" :kind :positional :required true}]}
   {:id "reset" :label "Reset the settings"}
   {:id "skill:release" :label "Release"}])

(def ^:private file-rows
  [{:path "src/main.rs" :size-label "1 KB" :age-label "now" :status-label "modified"}
   {:path "src/composer/input with spaces.rs" :size-label "6 KB" :age-label "2d" :status-label "untracked"}
   {:path "src/composer.rs" :size-label "2 KB" :age-label "4d" :status-label "clean"}])

(defn- cases []
  (let [review (update image-test/review-draft :pastes (fn [pastes] (into {} (map (fn [[id value]] [(str id) value])) pastes)))
        running @(ns-resolve 'com.blockether.vis.tui.queue-tray-test 'running)]
    [{:id "empty" :kind "prompt"}
     {:id "walk" :kind "prompt" :text "one two three"
      :keys ["M-b" "C-w" "newline" "a" "b" "C-t" "C-p" "end" "!"]}
     {:id "overflow" :kind "prompt" :text "one\ntwo\nthree\nfour\nfive\nsix\nseven"}
     {:id "bash" :kind "prompt" :text "  !& git status" :keys ["home" "right"]}
     {:id "unicode" :kind "prompt" :text "á 中 👩🏽‍💻 ─│┼"}
     {:id "clear" :kind "prompt" :text "unfinished" :keys ["C-x" "C-g" "escape"]}
     {:id "review" :kind "rail" :draft review}
     {:id "rail-unfocused" :kind "rail" :draft (assoc review :attachments rail-test/attachments :attachment-focus? false)}
     {:id "rail-second" :kind "rail" :draft (assoc review :attachment-index 1)}
     {:id "queue-running" :kind "queue" :queue running}
     {:id "queue-marked" :kind "queue" :queue (assoc running :pending (mapv #(assoc % :deliver "next_iteration") (:pending running)))}
     {:id "queue-single" :kind "queue" :queue (update running :pending subvec 0 2)}
     {:id "queue-held" :kind "queue" :queue (assoc running :running? false :paused {:reason "turn_failed"})}
     {:id "queue-breaker" :kind "queue" :queue (assoc running :running? false :paused {:is-breaker-open true})}
     {:id "queue-focus" :kind "queue" :queue (assoc running :focus {:index 1 :marked ["t1"] :undo? true})}
     {:id "queue-empty" :kind "queue" :queue (assoc running :pending [])}
     {:id "queue-preview" :kind "queue"
      :queue (assoc running :pending [{:text "/tmp/screenshot.png\nLook here" :turn-id "t1"}])}
     {:id "slash" :kind "slash" :text "/re" :commands commands :selected 1}
     {:id "files" :kind "files" :text "Edit @sr" :files file-rows :selected 1}
     {:id "files-scroll" :kind "files" :text "Edit @sr" :selected 12
      :files (mapv #(assoc (first file-rows) :path (format "src/file%02d.rs" %)) (range 20))}]))

(def ^:private rows 14)

(defn- paint! [g {:keys [kind text keys draft queue commands files selected]} cols]
  (render/fill-background! g cols rows)
  (.beginFrame hits/hit-map)
  (try
    (case kind
      "prompt" (render/draw-input-box! g (walk text keys) 0 4 cols nil)
      "rail" (image-test/paint-composer! g draft cols)
      "queue" (queue/draw! g (cond-> queue (:focus queue) (update-in [:focus :marked] set)) 0 cols)
      "slash" (let [editor (walk text keys)]
                (render/draw-slash-command-suggestions! g (command/suggestions text commands {:selected-index selected}) 8 cols)
                (render/draw-input-box! g editor 8 4 cols nil))
      "files" (let [editor (walk text keys)]
                (with-redefs [picker/index-warm? (constantly true)
                              picker/fuzzy-file-rows (fn [_ _] files)]
                  (render/draw-slash-command-suggestions! g (files/suggestions editor selected) 8 cols))
                (render/draw-input-box! g editor 8 4 cols nil)))
    (finally (.commitFrame hits/hit-map))))

(defn export!
  "Write the input and reference grid for each composer case."
  [out-dir]
  (let [previous @theme/active-theme-id
        cases (cases)
        renderers {"prompt" "render/draw-input-box!" "rail" "composer-image-references-test/paint-composer!"
                   "queue" "queue-tray/draw!" "slash" "render/draw-slash-command-suggestions!"
                   "files" "render/draw-slash-command-suggestions!"}]
    (doseq [{:keys [id] :as case} cases
            :let [f (io/file out-dir "inputs" (str id ".json"))]]
      (io/make-parents f)
      (spit f (json/write-json-str case)))
    (try
      (count (for [id (sort (keys shared/built-in-themes))
                   :let [_ (theme/apply-theme! id) palette (palette)]
                   cols [26 130]
                   case cases
                   :let [name (str (:id case) "-" cols "-" id)
                         opts {:id name :theme id :palette palette
                               :source {:input (str "golden/composer/inputs/" (:id case) ".json")
                                        :renderer (str "com.blockether.vis.tui." (get renderers (:kind case)))}}
                         captured (grid/capture! {:cols cols :rows rows :paint! #(paint! (:g %) case cols)} opts)]]
               (grid/write-grid! (io/file out-dir (str name ".json")) (first (:frames captured)))))
      (finally (theme/apply-theme! previous)))))
