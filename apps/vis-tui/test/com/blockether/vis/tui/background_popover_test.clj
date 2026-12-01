(ns com.blockether.vis.tui.background-popover-test
  (:require [com.blockether.vis.tui.background-popover :as popover]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [com.googlecode.lanterna.input KeyStroke KeyType]))

(defn- dock [n]
  {:sid "s1" :count n :pending #{} :live-view-ids #{"v1"} :agents []
   :rows (mapv #(hash-map "id" (str "t" %) "name" (str "t" % " shell") "view_ids" ["v1"]) (range n))})

(defn- key-of ([k] (KeyStroke. ^KeyType k)) ([c ctrl?] (KeyStroke. (char c) (boolean ctrl?) false)))

(defn- press
  "Type `keys` from state `st` into a list of `n` rows; give the last result."
  [n st & keys]
  (reduce (fn [{st :state} k] (popover/on-key st k (popover/measure (dock n) st 110 28)))
          {:state st} keys))

(defdescribe measure-test
  (it "stands at the right edge just above the footer and scrolls to the selected row"
      (let [{:keys [right top h n first]} (popover/measure (dock 40) {:index 39} 110 28)]
        (expect (= 108 right))
        (expect (= 27 (+ top h -1)))
        (expect (= 39 (+ first n -1)))))
  (it "shows only the chip on a narrow screen"
      (expect (nil? (popover/measure (dock 2) {} 30 28)))))

(defdescribe on-key-test
  (it "stops the selected row with x after a move"
      (expect (= [[:cancel "s1" "t1"]]
                 (:do (press 3 {:index 0} (key-of KeyType/ArrowDown) (key-of \x false))))))
  (it "asks before C-x b s stops all, and Enter confirms"
      (let [asked (press 3 {:index 0} (key-of \x true) (key-of \b false) (key-of \s false))]
        (expect (:confirm? (:state asked)))
        (expect (= [[:stop-all "s1"]] (:do (press 3 (:state asked) (key-of KeyType/Enter)))))
        (expect (= [] (:do (press 3 (:state asked) (key-of KeyType/Escape)))))))
  (it "opens the row's view with Enter and hides with Esc"
      (expect (= {:done [:open "v1"]} (press 2 {:index 0} (key-of KeyType/Enter))))
      (expect (= {:done nil} (press 2 {:index 0} (key-of KeyType/Escape))))))
