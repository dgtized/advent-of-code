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

(defn reverse-interp
  [[[op value] condition] [a b]]
  (let [[a' b']
        (cond (= op :+)
              [(- a value) (- b value)]
              (= op :-)
              [(- value b) (- value a)])]
    (if condition
      (let [[cmp cvalue] condition]
        (filter (fn [[a b]] (<= a b))
                (cond (= cmp :<)
                      [[a' (min b' (dec cvalue))]
                       [(max a cvalue) b]]
                      (= cmp :>)
                      [[(max a' (inc cvalue)) b']
                       [a (min b cvalue)]])))
      [[a' b']])))

(defn merge-intervals [intervals]
  (if (empty? intervals)
    []
    (let [sorted (sort-by first intervals)]
      (reduce (fn [acc [start end]]
                (let [[prev-start prev-end] (peek acc)]
                  (if (<= start (inc prev-end))
                    (conj (pop acc) [prev-start (max prev-end end)])
                    (conj acc [start end]))))
              [(first sorted)]
              (rest sorted)))))

(defn solve-intervals [in]
  (reduce (fn [intervals insn] (merge-intervals (mapcat (partial reverse-interp insn) intervals)))
          [[2026 2026]] (reverse in)))

;; (solve-intervals (parse example))

(defn part2 [in]
  (reduce + (map (fn [[a b]] (- b (dec a))) (solve-intervals in))))

(assert (= 40 (part2 (parse example))))
(assert (= 162176449077284 (part2 (parse input))))
