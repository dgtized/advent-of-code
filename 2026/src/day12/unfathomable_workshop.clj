(ns day12.unfathomable-workshop
  (:require [clojure.string :as str]
            [aoc.grid :as ag]
            [aoc.graph :as graph]
            [aoc.vector :as v]))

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

(defn expand [rooms id]
  (let [grid (:recursive (get rooms id))
        [rows cols] (ag/dims grid)]
    (reduce-kv
     (fn [g [x y] v]
       (merge g (translate (:recursive (get rooms (str v)))
                           [(* x rows) (* y cols)])))
     {}
     grid)))

(println)
(println (ag/grid->str
          (expand {"a" {:room "a"
                        :recursive (ag/lines->grid ["aca" "bab" "aba"])
                        :mundane (ag/lines->grid ["#.#" "..." "#.#"])}
                   "b" {:room "b"
                        :recursive (ag/lines->grid ["bbb" "aaa" "bbb"])
                        :mundane (ag/lines->grid ["..." "..." "..."])}
                   "c" {:room "b"
                        :recursive (ag/lines->grid ["aba" "aba" "aba"])
                        :mundane (ag/lines->grid ["..." "..." "..."])}}
                  "a")))

(defn successors [grid loc]
  (for [dir v/cardinal
        :let [move (v/v+ loc dir)]
        :when (= \. (get grid move))]
    move))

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
