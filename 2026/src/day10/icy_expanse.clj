(ns day10.icy-expanse
  (:require [clojure.string :as str]
            [aoc.grid :as ag]
            [aoc.vector :as v]
            [aoc.graph :as graph]))

(def input (slurp "src/day10/input"))
(def example (slurp "src/day10/example"))

(defn parse [in]
  (mapv (comp ag/lines->grid str/split-lines) (str/split in #"\n\n")))

(defn robots [grid]
  (ag/keep-values grid \@))

(defn shelters [grid]
  (ag/keep-values grid \S))

(defn passable? [grid loc]
  (contains? #{\. \S \@} (get grid loc)))

(defn successors [g loc]
  (for [dir v/cardinal
        :let [move (v/v+ loc dir)]
        :when (passable? g move)]
    move))

(defn pathing [grid r s]
  (let [path (graph/a*-search
              {:sources [r]
               :successors (partial successors grid)
               :goal? (set [s])})]
    {:path path
     :cost (if (seq path) (dec (count path)) 0)}))

(defn solve-grid [grid]
  (for [r (robots grid)
        s (shelters grid)
        :let [path (pathing grid r s)]
        :when (> (:cost path) 0)]
    [r s (:cost path)]))

(defn part1 [grids]
  (apply * (for [g grids]
             (apply + (map last (solve-grid g))))))

(assert (= 48384 (part1 (parse example))))
(assert (= 36480204800 (part1 (parse input))))

(defn group-successors [grid locs]
  (for [dir v/cardinal
        :let [succ (mapv (fn [loc]
                           (let [move (v/v+ loc dir)]
                             (if (passable? grid move)
                               move loc)))
                         locs)]
        :when (not= succ locs)]
    succ))

(for [grid (parse example)]
  (group-successors grid (robots grid)))

(defn shelter-for-robot [grid]
  (for [r (robots grid)
        s (shelters grid)
        :let [path (graph/a*-search {:sources [r]
                                     :successors (partial successors grid)
                                     :goal? (set [s])})]
        :when (seq path)]
    s))


(defn manhattan [[x0 y0] [x1 y1]]
  (+ (Math/abs (- x1 x0))
     (Math/abs (- y1 y0))))

(defn solve-all [grid]
  (let [rs (robots grid)
        ms (shelter-for-robot grid)]
    (count (graph/a*-search
            {:sources [rs]
             :successors (partial group-successors grid)
             :heuristic (fn [locs]
                          (apply max (map manhattan locs ms)))
             :goal? (fn [locs] (every? (fn [l] (= (get grid l) \S)) locs))}))))

(defn part2 [grids]
  (apply * (for [g grids]
             (dec (solve-all g)))))

(for [g (parse input)]
  (shelter-for-robot g))

;; (solve-all (first (parse example)))

(assert (= 11424 (part2 (parse example))))
(time (assert (= 725529600 (part2 (parse input)))))
