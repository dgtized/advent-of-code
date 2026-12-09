(ns day09.peaceful-parlor
  (:require [aoc.grid :as ag]
            [clojure.string :as str]
            [aoc.vector :as v]
            [clojure.set :as set]))

(def input (slurp "src/day09/input"))
(def example (slurp "src/day09/example"))
(def example2 (slurp "src/day09/example2"))

(defn parse [in]
  (ag/lines->grid (str/split-lines in)))

(defn neighbors [loc]
  (for [dir v/cardinal]
    (v/v+ loc dir)))

(defn lookup [grid loc]
  (str (get grid loc "#")))

(def connections
  {"." (set v/cardinal)
   "#" #{}
   "-" #{[-1 0] [1 0]}
   "|" #{[0 -1] [0 1]}
   "F" #{[1 0] [0 1]}
   "L" #{[1 0] [0 -1]}
   "7" #{[-1 0] [0 1]}
   "J" #{[-1 0] [0 -1]}})

(defn connected [grid loc]
  (for [dir v/cardinal
        :let [n (v/v+ loc dir)
              conns (get connections (lookup grid n))]
        :when (some #{loc} (mapv (partial v/v+ n) conns))]
    n))

(connected (parse example) [0 0])
(connected (parse example) [1 0])
(connected (parse example) [2 0])
(connected (assoc (parse example) [0 0] "F" [2 0] "7")
           [1 0])

;; productions must be contained in all connections and not exclude any working connections
(defn productions [grid loc]
  (let [conns (set (mapv #(v/v- % loc) (connected grid loc)))]
    (set (for [[v dirs] (dissoc connections "." "#")
               :when (and (set/superset? conns dirs)
                          (every?
                           (fn [d] (#{"." "#"} (lookup grid (v/v+ loc d))))
                           (set/difference conns dirs)))]
           v))))

(productions (parse example) [0 0])
(productions (parse example) [1 0])
(productions (parse example) [2 0])
(productions (parse example) [4 0])

(productions (assoc (parse example) [0 0] "F" [2 0] "7")
             [1 0])

(defn solution [grid loc]
  (let [prods (productions grid loc)]
    (when (seq prods)
      (cond (= (count prods) 1)
            (first prods)))))

(solution (parse example) [2 0])
(solution (parse example) [4 0])
(solution (parse example) [5 0])
(solution (assoc (parse example) [0 0] "F" [2 0] "7")
          [1 0])

(defn empty-locations [grid]
  (filter (fn [l] (= "." (lookup grid l))) (keys grid)))

(defn fill [grid]
  (loop [grid grid
         unsolved (set (empty-locations grid))]
    (if-let [[loc tile] (some (fn [l] (when-let [t (solution grid l)]
                                       [l t]))
                              (shuffle unsolved))]
      (recur (assoc grid loc tile) (disj unsolved loc))
      grid)))

(def costs {"|" 2
            "-" 3
            "F" 5
            "7" 7
            "L" 11
            "J" 13})

(defn print-cost [grid]
  (apply + (for [[[c r] t] grid]
             (* (get costs (str t) 0)
                (+ 1 (* 1000 c) r)))))

(defn part1 [in]
  (print-cost in))

(comment
  (do (println)
      (println (ag/grid->str (part1 (parse example)))))

  (do (println)
      (println (ag/grid->str (part1 (parse example2))))))


(assert (= 290521 (part1 (fill (parse example)))))
(assert (= 1853455 (part1 (fill (parse example2)))))
;; (assert (= 8033657479 (part1 (fill (parse input)))))

(->> (let [grid (fill (parse example))]
       (for [loc (empty-locations grid)]
         [loc (productions grid loc)]))
     (sort-by (comp (juxt second first) first)))

(defn part2 [in]
  in)

(assert (= (part2 (parse example))))
(assert (= (part2 (parse input))))
