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
  (contains? #{\. \S} (get grid loc)))

(defn successors [g loc]
  (for [dir v/cardinal
        :let [move (v/v+ loc dir)]
        :when (passable? g move)]
    move))

(defn solve-grid [grid]
  (for [r (robots grid)
        s (shelters grid)
        :let [path (graph/a*-search
                    {:sources [r]
                     :successors (partial successors grid)
                     :goal? (set [s])})]
        :when (seq path)]
    [r s (dec (count path))]))

(defn part1 [grids]
  (apply * (for [g grids]
             (apply + (map last (solve-grid g))))))

(assert (= 48384 (part1 (parse example))))
(assert (= 36480204800 (part1 (parse input))))

(defn part2 [in]
  in)

(assert (= (part2 (parse example))))
(assert (= (part2 (parse input))))
