(ns day12.unfathomable-workshop
  (:require
   [aoc.collections :as coll]
   [aoc.combinatorics :as ac]
   [aoc.graph :as graph]
   [aoc.grid :as ag]
   [aoc.vector :as v]
   [clojure.string :as str]))

(def input (slurp "src/day12/input"))
(def example (slurp "src/day12/example"))

(defn parse [in]
  (for [[room recursive mundane] (partition 3 (mapv str/triml (str/split in #"\n\n")))]
    {:room (second (re-find #"\"(.+)\"" room))
     :recursive (ag/lines->grid (str/split-lines recursive))
     :mundane (ag/lines->grid (str/split-lines mundane))}))

(defn translate [grid t]
  (reduce-kv
   (fn [g loc v]
     (assoc g (v/v+ loc t) v))
   {}
   grid))

(translate (ag/lines->grid ["ab" "ba"]) [2 3])

(defn expand [rooms grid final]
  (let [[rows cols] (ag/dims grid)]
    (reduce-kv
     (fn [g [x y] v]
       (merge g (translate ((if final :mundane :recursive)
                            (get rooms (str v)))
                           [(* x rows) (* y cols)])))
     {}
     grid)))

(let [rooms {"a" {:room "a"
                  :recursive (ag/lines->grid ["aca" "bab" "aba"])
                  :mundane (ag/lines->grid ["#.#" "..." "#.#"])}
             "b" {:room "b"
                  :recursive (ag/lines->grid ["bbb" "aaa" "bbb"])
                  :mundane (ag/lines->grid ["..." "..." "..."])}
             "c" {:room "b"
                  :recursive (ag/lines->grid ["aba" "aba" "aba"])
                  :mundane (ag/lines->grid ["..." "..." "..."])}}]
  (ag/display
   (expand rooms (:recursive (get rooms "a")) true)))

(defn entries [grid]
  (let [[mx my] (ag/dims grid)]
    (keep (fn [[[x y] val]]
            (when (and (or (= x 0) (= x (dec mx))
                           (= y 0) (= y (dec my)))
                       (= val \.))
              [x y]))
          grid)))

(entries (:mundane (first (parse example))))

(defn successors [grid loc]
  (for [dir v/cardinal
        :let [move (v/v+ loc dir)]
        :when (= \. (get grid move))]
    move))

(defn route-costs [grid]
  (for [[src dst] (ac/all-pairs (entries grid))
        :let [cost (count (graph/a*-search {:successors (partial successors grid)
                                            :sources [src]
                                            :goal? #{dst}}))]
        :when (> cost 0)]
    [[src dst] cost]))

(route-costs (:mundane (first (parse example))))

;; why blank lines?
(let [rooms (coll/index-by :room (parse example))]
  (ag/display (expand rooms (expand rooms (:recursive (get rooms "T")) false) true)))

(defn traversals [{:keys [room recursive mundane] :as r}]
  (assoc r
         :connections
         ()
         (graph/a*-search)))

(defn part1 [in]
  (map traversals in))

(assert (= (part1 (parse example))))
(assert (= (part1 (parse input))))

(defn part2 [in]
  in)

(assert (= (part2 (parse example))))
(assert (= (part2 (parse input))))
