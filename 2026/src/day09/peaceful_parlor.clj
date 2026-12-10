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
  (loop [grid grid]
    (let [unsolved (empty-locations grid)
          g' (reduce (fn [g l] (if-let [t (solution g l)]
                                (assoc g l t)
                                g))
                     grid unsolved)]
      (if (= grid g')
        grid
        (recur g')))))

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
      (println (ag/grid->str (fill (parse example)))))

  (do (println)
      (println (ag/grid->str (fill (parse example2))))))


(assert (= 290521 (part1 (fill (parse example)))))
(assert (= 1853455 (part1 (fill (parse example2)))))
(time (assert (= 8033657479 (part1 (fill (parse input))))))

(->> (let [grid (fill (parse example))]
       (for [loc (empty-locations grid)]
         [loc (productions grid loc)]))
     (sort-by (comp (juxt second first) first)))

(defn active-connections [grid loc]
  (mapv (partial v/v+ loc) (get connections (lookup grid loc))))

(defn find-edge [grid start succ]
  (loop [curr start succ succ]
    (let [conns (disj (set (active-connections grid succ)) curr)]
      (cond (= succ start)
            nil
            (= (lookup grid succ) ".")
            succ
            :else
            (recur succ (first conns))))))

(let [grid (fill (parse example))]
  [(find-edge grid [0 0] [1 0])])

(defn path-edges [grid loc]
  (let [conns (active-connections grid loc)]
    (set (keep (fn [c] (find-edge grid loc c)) conns))))

(defn connected-set [grid loc]
  (loop [seen #{} to-visit [loc]]
    (if (empty? to-visit)
      seen
      (let [curr (peek to-visit)
            visited (conj seen curr)
            conns (set/difference (set (active-connections grid curr)) visited)]
        (if (= "." (lookup grid curr))
          (recur seen (pop to-visit))
          (recur visited (into (pop to-visit) conns)))))))

(defn all-connected [grid]
  (loop [sets []
         unknown (set (remove (fn [l] (#{"." "#"} (lookup grid l))) (keys grid)))]
    (if-let [loc (first unknown)]
      (let [new-set (connected-set grid loc)]
        (recur (conj sets new-set) (set/difference unknown new-set)))
      sets)))

(let [grid (fill (parse example))]
  (for [s (all-connected grid)]
    {:set s
     ;; (lookup grid (first s))
     ;; (active-connections grid (first s))
     :edges (path-edges grid (first s))}))

(defn only [xs]
  (when (and (seq xs) (= 1 (count xs)))
    (first xs)))

(comment
  (only nil)
  (only [1]))

(defn edge-solve [grid current-set relax]
  (let [edges (path-edges grid (first current-set))]
    (when (seq edges)
      (let [e (apply min-key (comp count (partial productions grid)) edges)
            o (first (disj edges e))]
        (for [p (productions grid e)
              :let [g' (assoc grid e p)
                    new-edges (disj (path-edges g' (first current-set)) o)]
              :when (if relax
                      (> (count (seq new-edges)) 0)
                      (= (count (seq new-edges)) 1))]
          {:change [e p]
           :other o
           :edges new-edges})))))

(let [grid (fill (parse example))]
  (for [set (sort-by count #(compare %2 %1) (all-connected grid))]
    {:set set
     :edges (path-edges grid (first set))
     :solutions (edge-solve grid set false)}))

(defn solve-edges [grid]
  (loop [grid grid]
    (let [sets (all-connected grid)
          relax (= (count sets) 2)
          _ (println (count sets))
          solution (some (fn [s] (some-> (edge-solve grid s relax) only :change)) sets)]
      (cond (or (= (count sets) 1) (nil? solution))
            grid
            :else
            (let [[l t] solution]
              (recur (fill (assoc grid l t))))))))

(let [grid (solve-edges (fill (parse example2)))]
  (for [set (sort-by count #(compare %2 %1) (all-connected grid))]
    {:set set
     :edges (path-edges grid (first set))
     :solutions (edge-solve grid set true)}))

(connected-set (fill (parse example)) [0 0])
(all-connected (fill (parse example)))

(defn part2 [in]
  (let [grid (solve-edges (fill in))]
    (println)
    (println (ag/grid->str grid))
    (println (count (all-connected grid)))
    (let [cost (print-cost grid)]
      (println cost)
      cost)))

(assert (= 662985 (part2 (parse example))))
;; still finding two connected paths
(assert (= 2663193 (part2 (parse example2))))
;; EXPENSIVE, runs for at least a minute to converge
;; (assert (= 8730964912 (part2 (parse input))))
