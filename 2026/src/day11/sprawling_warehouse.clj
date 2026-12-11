(ns day11.sprawling-warehouse
  (:require [clojure.string :as str]))

(def input (slurp "src/day11/input"))
(def example (slurp "src/day11/example"))

(defn parse-line [line]
  (let [[operation condition] (str/split line #" if ")]
    [(if-let [m (re-matches #"acc = acc \+ (-?\d+)" operation)]
       [:+ (parse-long (nth m 1))]
       (if-let [m (re-matches #"acc = (-?\d+) \- acc" operation)]
         [:- (parse-long (nth m 1))]
         operation))
     (when-let [m (and condition (re-matches #"acc ([<>]) (-?\d+)" condition))]
       [(keyword (second m)) (parse-long (nth m 2))])]))

(defn parse [in]
  (mapv parse-line (str/split-lines in)))

(defn interp [acc [[op value] condition]]
  (if (if condition
        (let [[cmp cvalue] condition]
          (({:< < :> >} cmp) acc cvalue))
        true)
    (cond (= op :+)
          (+ acc value)
          (= op :-)
          (- value acc)
          :else acc)
    acc))

(defn part1 [in]
  (reduce interp 2026 in))

(assert (= 3545 (part1 (parse example))))
(assert (= 9201697943388 (part1 (parse input))))

(defn part2 [in]
  in)

(assert (= (part2 (parse example))))
(assert (= (part2 (parse input))))
