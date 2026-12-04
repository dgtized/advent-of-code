(ns day04.perilous-pier
  (:require [clojure.string :as str]
            [clojure.math :as math]))

(def input (slurp "src/day04/input"))
(def example (slurp "src/day04/example"))

(def colors (vec (re-seq #"." "roygbiv")))

(defn parse [in]
  (str/split in #"\n"))

(comment
  (frequencies (mapv count (parse input))) ;; longest is 8
  (math/pow 7 8) ;; ~5 million options at worse
  (filter (fn [s] (re-matches #"\?" s)) (parse input)))

(defn expand [pattern]
  (for [p (re-seq #"." pattern)]
    (if (= p "?")
      colors
      [p])))

(comment (expand "rb")
         (expand "?rv"))

(defn expansions [xs]
  (reduce (fn [acc coll] (for [x acc y coll] (conj x y)))
          [[]]
          xs))

(defn construct [pattern limit]
  (let [prefix (take limit (expand pattern))]
    (map (fn [x] (apply str x)) (expansions prefix))))

(construct "?rv" 2)

(range 0 8 3)

(defn check [pattern cmd]
  (let [len (count cmd)]
    (every? (fn [offset]
              (let [segment (subs pattern offset (min (+ offset len) (count pattern)))]
                (every? (fn [idx]
                          (or (= (nth cmd idx) (nth segment idx))
                              (= \? (nth segment idx))))
                        (range (min len (count segment))))))
            (range 0 (count pattern) len))))

(comment (check "?rv" "vr")
         (check "???" "b")
         (check "o??v???y" "ovyvo"))

(defn solve [pattern]
  (some (fn [limit]
          (some (fn [cmd]
                  (when (check pattern cmd)
                    cmd))
                (construct pattern limit)))
        (range 1 (inc (count pattern)))))

(comment (solve "?rv")
         (solve "o??v???y")
         (solve "???"))

(defn part1 [in]
  (reduce + (mapv (comp count solve) in)))

(comment
  (for [pattern (take 100 (parse input))]
    (let [solution (solve pattern)]
      [pattern solution (count solution)])))

(assert (= 16 (part1 (parse example))))
(assert (= 7947 (part1 (parse input))))

(defn part2 [in]
  in)

(assert (= (part2 (parse example))))
(assert (= (part2 (parse input))))
