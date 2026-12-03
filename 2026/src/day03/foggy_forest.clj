(ns day03.foggy-forest
  (:require
   [aoc.grid :as ag]
   [aoc.vector :as v]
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

(comment
  [0 0]
  (v/v+ [2 1] (v/rotate-right [2 1]))
  (v/v+ [3 -1] (v/rotate-right (v/rotate-right [2 1])))
  (v/v+ [1 -2] (v/rotate-right (v/rotate-right (v/rotate-right [2 1])))))

(defn clockwise-candidates [anchor positions]
  (let [[ax ay] anchor]
    (filter (fn [p]
              (let [[x y] p]
                (and (not= p anchor) (< ax x) (<= ay y))))
            positions)))

(defn rotated-box [anchor positions]
  (for [b (clockwise-candidates anchor positions)
        :let [[x y] (mapv - b anchor)
              c (mapv + b (v/rotate-right [x y]))
              d (mapv + c (v/rotate-right (v/rotate-right [x y])))]
        :when (and (contains? positions b) (contains? positions c) (contains? positions d))]
    [anchor b c d]))

;; rotations, but still should be a unique top-left for each 90 degree arc.
(defn part2 [in]
  (mapcat (fn [p] (rotated-box p in)) in))

(assert (= 6 (count (part2 (parse "#..#..#
.......
.......
#..#..#
.......
.......
#..#..#")))))

(assert (= 5 (count (part2 (parse "#.###
.##.#
##.##
.#.#.
.##.#")))))
(assert (= 1417 (count (part2 (parse input)))))
