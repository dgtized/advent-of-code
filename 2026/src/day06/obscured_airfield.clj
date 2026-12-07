(ns day06.obscured-airfield
  (:require [clojure.string :as str]
            [aoc.combinatorics :as ac]
            [clojure.set :as set]
            [aoc.vector :as v]))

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

(defn sides [connections]
  (keep (fn [[n conns]]
          (when (= (count conns) 3)
            n))
        connections))

(sides (connectivity (parse input)))

(defn edges [connections]
  (let [corners (set (corners connections))
        side-n (set (sides connections))
        legal (set/union corners side-n)]
    (for [start corners
          dir (get connections start)]
      (loop [edge [start dir]]
        (let [[a b] (take-last 2 edge)
              conns (set/intersection legal (disj (get connections b) a))
              n (first conns)]
          (if (contains? corners n)
            (conj edge n)
            (recur (conj edge n))))))))

(defn assign-row [row y]
  (into {} (mapv vector row (mapv (fn [x] [x y]) (range (count row))))))

(defn next-row [connections grid row]
  (for [node row]
    (some (fn [n] (when-not (contains? grid n)
                   n))
          (get connections node))))

(defn fill [connections edge]
  (loop [grid {}
         row edge
         y 0]
    (if (= (count grid) (count connections))
      grid
      (let [grid' (merge grid (assign-row row y))]
        (recur grid'
               (next-row connections grid' row)
               (inc y))))))

(edges (connectivity (parse example)))

(let [connections (connectivity (parse example))]
  (fill connections (first (edges connections))))

(comment (when (and (= (get grid 1) [47 30])
                    (= (get grid 2) [29 59])
                    (= (get grid 3) [56 35]))
           (get grid 2026)))

(defn part2 [in]
  (let [connections (connectivity in)]
    (some (fn [e]
            (let [grid (fill connections e)
                  delta (v/v- [47 30] (get grid 1))]
              (when (and (= (v/v+ (get grid 2) delta) [29 59])
                         (= (v/v+ (get grid 3) delta) [56 35]))
                (v/v+ (get grid 2026) delta))))
          (edges connections))))

(assert (= [44 57] (part2 (parse input))))
