(ns day06.obscured-airfield
  (:require [clojure.string :as str]
            [aoc.combinatorics :as ac]
            [clojure.set :as set]))

(def input (slurp "src/day06/input"))
(def example (slurp "src/day06/example"))

(defn parse [in]
  (mapcat (fn [line]
            (let [[s ds] (rest (re-matches #"(\d+)-(.*)" line))
                  src (parse-long s)
                  dests (mapv parse-long (re-seq #"\d+" ds))]
              (for [dest dests]
                [src dest])))
          (str/split-lines in)))

(defn connectivity [conns]
  (reduce (fn [g [a b]] (-> g
                           (update a (fnil conj #{}) b)
                           (update b (fnil conj #{}) a))) {} conns))

(connectivity (parse example))

(defn corners [connections]
  (mapv first (filter (fn [[_ ds]] (<= (count ds) 2)) connections)))

(corners (connectivity (parse input)))

(defn diagonals [connections node]
  (let [conns (get connections node)
        outbound (mapv (fn [n] (get connections n)) conns)]
    (for [[as bs] (ac/all-pairs outbound)
          :let [isec (set/intersection as bs)]
          :when (> (count isec) 1)]
      (first (disj isec node)))))

(defn opposite [connections a b]
  (let [diags (diagonals connections b)
        conns (set/intersection (get connections a) (get connections b))]
    (some (fn [d] (when (empty? (set/intersection conns (get connections d)))
                   d))
          diags)))

(comment
  (diagonals (connectivity (parse example)) 4)
  (diagonals (connectivity (parse example)) 6)
  (opposite (connectivity (parse example)) 4 6)
  (opposite (connectivity (parse example)) 7 6))

(defn path [connections]
  (let [c (first (corners connections))
        d (first (diagonals connections c))]
    (loop [path [c d]]
      (let [[a b] (take-last 2 path)
            o (opposite connections a b)]
        (if (nil? o)
          path
          (recur (conj path o)))))))

(defn midpoint [path]
  (let [n (count path)]
    (nth path (int (/ n 2)))))

(defn part1 [in]
  (midpoint (path (connectivity in))))

(assert (= 6 (part1 (parse example))))
(assert (= 1298 (part1 (parse input))))

(defn part2 [in]
  in)

(assert (= (part2 (parse example))))
(assert (= (part2 (parse input))))
