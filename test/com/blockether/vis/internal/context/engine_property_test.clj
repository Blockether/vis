(ns com.blockether.vis.internal.context.engine-property-test
  (:require [com.blockether.vis.internal.context.engine :as engine]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [java.util Random]))

(defn- scope [[turn step]] (str "t" turn (when step (str "/i" step))))

(defn- bound [[turn step :as cursor] fallback]
  (when cursor (+ (* 10 turn) (if (some? step) (inc step) fallback))))

(defn- inside? [position [lower upper]]
  (<= (or (bound lower 0) 0) position (or (bound upper 9) 99)))

(defn- window [[lower upper]]
  (cond-> {}
    lower (assoc "from" (scope lower))
    upper (assoc "to" (scope upper))))

(defn- cursor [^Random rng] [(.nextInt rng 7) (when (.nextBoolean rng) (.nextInt rng 5))])

(defdescribe fold-selector-coverage
  (it "resolves each window and keeps whole-turn intent separate from listed steps"
      (let [seed 207
            rng (Random. seed)]
        (dotimes [i 96]
          (let [turns (range 1 6)
                all (for [turn turns step (range 1 5)] [turn step])
                history (filterv (fn [_] (.nextBoolean rng)) all)
                a (cursor rng)
                b (cursor rng)
                ranges (case (mod i 4)
                         0 [[a a]]
                         1 [[a b]]
                         2 [[nil a] [b nil]]
                         3 [[a b] [b a]])
                whole [(.nextInt rng 7) nil]
                explicit (nth (vec all) (.nextInt rng (count all)))
                intent {"scopes" [(scope whole) (scope explicit) (scope explicit)]
                        "ranges" (mapv window ranges)}
                selected? (fn [n] (some #(inside? n %) ranges))
                selected (into #{explicit}
                               (filter (fn [[t j]]
                                         (or (= t (first whole)) (selected? (+ (* 10 t) (inc j))))))
                               history)
                complete (into #{(first whole)}
                               (filter (fn [t]
                                         (if-let [steps (seq (filter #(= t (first %)) history))]
                                           (every? (fn [[_ j]] (selected? (+ (* 10 t) (inc j)))) steps)
                                           (some (fn [w] (and (inside? (* 10 t) w)
                                                              (inside? (+ (* 10 t) 9) w)))
                                                 ranges))))
                               turns)
                [actual] (engine/expand-through [intent] (mapv scope history) turns)
                expected {"scopes" (into #{} (map scope) selected) "turns" complete}]
            (expect (= expected actual)
                    (pr-str {:seed seed :trial i :history history :intent intent
                             :expected expected :actual actual})))))))
