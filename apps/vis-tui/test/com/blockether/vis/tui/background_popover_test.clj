(ns com.blockether.vis.tui.background-popover-test
  (:require [clojure.string :as str]
            [com.blockether.vis.tui.background-popover :as popover]
            [com.blockether.vis.tui.capture :as cap]
            [com.blockether.vis.tui.state :as state]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [com.googlecode.lanterna.input KeyStroke KeyType]))

(defn- task [i] {"id" (str "t" i) "name" (str "t" i " bash") "label" (str "job " i) "kind" "bash"
                 "view_ids" ["v1"] "started_at" (* 1000 (long i)) "detached" true})

(defn- dock [rows]
  (when (seq rows)
    {:sid "s1" :rows (vec rows) :count (count rows) :pending #{} :live-view-ids #{"v1"} :agents []}))

(defn- open
  "Measure the list for `rows` from state `st`, and keep what the modal keeps."
  [st rows]
  (let [geom (popover/measure (dock rows) st 110 28 100000)]
    [(assoc st :held (:held geom) :sel (:sel geom) :stop-all? (:stop-all? geom)) geom]))

(defn- y-of [{:keys [held top first]} id]
  (some (fn [[i e]] (when (= id (get-in e [:row "id"])) (+ (long top) 3 (- (long i) (long first)))))
        (map-indexed vector held)))

(defn- key-of ([k] (KeyStroke. ^KeyType k)) ([c ctrl?] (KeyStroke. (char c) (boolean ctrl?) false)))

(defn- press
  "Type `keys` into the list of `rows` from state `st`; give the last result."
  [rows st & keys]
  (reduce (fn [{st :state} k]
            (let [[st geom] (open st rows)] (popover/on-key st k geom)))
          {:state st} keys))

(defdescribe hold-test
  (it "puts a new row on top, newest first, and keeps an ended row in its place"
      (let [held (popover/hold [] [(task 1) (task 2)] 10)
            ended (popover/hold held [(task 1)] 20)
            later (popover/hold ended [(task 1) (task 3)] 30)]
        (expect (= ["t2" "t1"] (mapv #(get-in % [:row "id"]) held)))
        (expect (= [20 nil] (mapv :ended-at ended)))
        (expect (= ["t3" "t2" "t1"] (mapv #(get-in % [:row "id"]) later)))
        (expect (= 20 (:ended-at (second later)))))))

(defdescribe measure-test
  (it "stands at the right edge just above the footer and scrolls to the selected row"
      (let [rows (map task (range 40))
            [st] (open {} rows)
            {:keys [right top h n first]} (second (open (assoc st :sel "t0") rows))]
        (expect (= 108 right))
        (expect (= 27 (+ top h -1)))
        (expect (= 39 (+ first n -1)))))
  (it "keeps each row on its screen line when a row ends or a new row starts"
      (let [[st geom] (open {} [(task 1) (task 2)])
            [st ended] (open st [(task 1)])
            [_ grown] (open st [(task 1) (task 3)])]
        (expect (= (y-of geom "t1") (y-of ended "t1") (y-of grown "t1")))
        (expect (= (y-of geom "t2") (y-of ended "t2") (y-of grown "t2")))
        (expect (= 1 (get-in ended [:dock :count])))
        (expect (= (dec (long (y-of grown "t2"))) (y-of grown "t3")))))
  (it "stays open when no row runs"
      (let [[st] (open {} [(task 1)])]
        (expect (some? (second (open st []))))
        (expect (= 0 (get-in (second (open st [])) [:dock :count])))))
  (it "shows the stop all row only for more than one row, or for its question"
      (let [one (second (open {} [(task 1)]))
            one-with-agents (popover/measure (assoc (dock [(task 1)]) :agents [{"id" "a1"}]) {} 110 28 100000)
            asked (second (open {:confirm? true} [(task 1)]))
            two (second (open {} [(task 1) (task 2)]))]
        (expect (false? (:stop-all? one)))
        (expect (false? (:stop-all? one-with-agents)))
        (expect (= (+ 2 (long (:h one))) (:h asked)))
        (expect (:stop-all? two))
        (expect (:stop-all? (second (open (assoc (first (open {} [(task 1) (task 2)])) :sel "t1") [(task 1)]))))))
  (it "shows only the chip on a narrow screen"
      (expect (nil? (popover/measure (dock [(task 1)]) {} 30 28 0)))))

(defdescribe on-key-test
  (it "stops the selected row with x after a move"
      (expect (= [[:cancel "s1" "t1"]]
                 (:do (press [(task 1) (task 2)] {} (key-of KeyType/ArrowDown) (key-of \x false))))))
  (it "keeps the selection on its Task when a row above it ends, and does not stop an ended row"
      (let [rows [(task 1) (task 2)]
            moved (:state (press rows {} (key-of KeyType/ArrowDown)))]
        (expect (= "t1" (:sel moved)))
        (expect (= "t1" (:sel (:state (press [(task 1)] moved (key-of KeyType/Enter) (key-of KeyType/ArrowUp) (key-of KeyType/ArrowDown))))))
        (expect (= [] (:do (press [(task 2)] moved (key-of \x false)))))))
  (it "asks before C-x b s stops all, and Enter confirms"
      (let [rows [(task 1) (task 2)]
            asked (press rows {} (key-of \x true) (key-of \b false) (key-of \s false))]
        (expect (:confirm? (:state asked)))
        (expect (= [[:stop-all "s1"]] (:do (press rows (:state asked) (key-of KeyType/Enter)))))
        (expect (= [] (:do (press rows (:state asked) (key-of KeyType/Escape)))))))
  (it "opens the row's view with Enter and hides with Esc"
      (expect (= {:done [:open "v1"]} (press [(task 1)] {} (key-of KeyType/Enter))))
      (expect (= {:done nil} (press [(task 1)] {} (key-of KeyType/Escape)))))
  (it "shows the output of a row without a view with Enter"
      (let [shell (assoc (task 1) "view_ids" [])]
        (expect (= {:done [:log "s1" shell]} (press [shell] {} (key-of KeyType/Enter)))))))

(defdescribe show-test
  (it "paints the rows, their stop actions and the key line, and stop all for more than one row"
      (let [now (System/currentTimeMillis)
            row #(assoc (task %) "session_id" "s1" "state" "running" "started_at" (- now 5000))
            text (fn [rows]
                   (let [capture (with-redefs [state/app-db (atom {:session {:id "s1"}
                                                                   :background-tasks {"s1" {:rows rows}}})]
                                   (cap/capture! {:cols 110 :rows 30 :keys [:esc]
                                                  :paint! (fn [{:keys [screen]}] (popover/show! screen false))}))]
                     (expect (nil? (:error capture)))
                     (cap/frame-text capture 0)))
            one (text [(row 1)])
            two (text [(row 1) (row 2)])]
        (expect (str/includes? one "Background · 1"))
        (expect (str/includes? one "job 1"))
        (expect (not (str/includes? one "stop all")))
        ;; A table, as the team table: each cell ends in a rule.
        (expect (re-find #"BASH\s+│\s+job 1\s+│\s+\d+s\s+│\s+stop" one))
        (expect (str/includes? two "stop all")))))
