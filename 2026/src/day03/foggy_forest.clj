(ns day03.foggy-forest
  (:require
   [aoc.grid :as ag]
   [clojure.string :as str]))

(def input (slurp "src/day03/input"))
(def example (slurp "src/day03/example"))

(defn parse [in]
  (set (keep (fn [[pos v]] (when (= v \#) pos))
             (ag/lines->grid (str/split-lines in)))))

(defn horizontal-candidates [[x y] positions]
  (filter (fn [[cx cy]] (and (= cy y) (< x cx))) positions))

(defn vertical-candidates [[x y] positions]
  (filter (fn [[cx cy]] (and (= cx x) (< y cy))) positions))

(defn bottom-right [[x _] [_ y] positions]
  (when (contains? positions [x y])
    [x y]))

;; top left coordinate can be in multiple boxes
(defn anchored-box [anchor positions]
  (let [[ax ay] anchor]
    (for [h (horizontal-candidates anchor positions)
          v (vertical-candidates anchor positions)
          :let [br (bottom-right h v positions)]
          :when (and br
                     (let [[bx by] br]
                       (= (- bx ax) (- by ay))))]
      [anchor h br v])))

(defn boxes [positions]
  (mapcat (fn [p] (anchored-box p positions)) positions))

(defn part1 [in]
  (count (boxes in)))

(assert (= 5 (part1 (parse example))))
(assert (= 312 (part1 (parse input))))

(defn part2 [in]
  in)

(assert (= (part2 (parse example))))
(assert (= (part2 (parse input))))
