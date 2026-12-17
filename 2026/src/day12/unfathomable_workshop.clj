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

(defn parse-grid [s]
  (update-vals (ag/lines->grid (str/split-lines s)) str))

(defn parse [in]
  (for [[room recursive mundane] (partition 3 (mapv str/triml (str/split in #"\n\n")))]
    {:room (second (re-find #"\"(.+)\"" room))
     :recursive (parse-grid recursive)
     :mundane (parse-grid mundane)}))

(defn translate [grid t]
  (reduce-kv
   (fn [g loc v]
     (assoc g (v/v+ loc t) v))
   {}
   grid))

(translate (parse-grid "ab\nba") [2 3])

(defn expand [rooms grid room-type]
  (let [[cols rows] (ag/dims (room-type (first (vals rooms))))]
    (reduce-kv
     (fn [g [x y] v]
       (merge g (translate (room-type (get rooms v))
                           [(* x cols) (* y rows)])))
     {}
     grid)))

(defn expand-depth [rooms grid depth]
  (let [n-grid (nth (iterate (fn [g] (expand rooms grid :recursive)) grid) (dec depth))]
    (expand rooms n-grid :mundane)))

(let [rooms {"a" {:room "a"
                  :recursive (parse-grid "aca\nbab\naba")
                  :mundane (parse-grid "#.#\n...\n#.#")}
             "b" {:room "b"
                  :recursive (parse-grid "bbb\naaa\nbbb")
                  :mundane (parse-grid "...\n...\n...")}
             "c" {:room "b"
                  :recursive (parse-grid "aba\naba\naba")
                  :mundane (parse-grid ".#.\n###\n.#.")}}]
  (ag/display
   (expand rooms (:recursive (get rooms "a")) :recursive))

  (ag/display (expand rooms (expand rooms (:recursive (get rooms "a")) :recursive) :mundane)))

(defn entries [grid]
  (let [[mx my] (ag/dims grid)]
    (keep (fn [[[x y] val]]
            (when (and (or (= x 0) (= x (dec mx))
                           (= y 0) (= y (dec my)))
                       (= val "."))
              [x y]))
          grid)))

(entries (:mundane (first (parse example))))

(defn successors [grid loc]
  (for [dir v/cardinal
        :let [move (v/v+ loc dir)]
        :when (= "." (get grid move))]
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
#_(let [rooms (coll/index-by :room (parse example))]
    (ag/display (expand rooms (expand rooms (:recursive (get rooms "T")) :recursive) :mundane)))

(defn traversals [rooms {:keys [room recursive] :as r}]
  [room (route-costs (expand rooms (expand rooms recursive :recursive) :mundane))])

(map (juxt :room (comp frequencies vals :recursive)) (parse input))

(let [rooms (coll/index-by :room (parse example))]
  (expand-depth rooms (get-in rooms ["T" :recursive]) 2))

(defn part1 [in]
  (map (partial traversals (coll/index-by :room in)) in))

(assert (= (part1 (parse example))))
#_(assert (= (part1 (parse input))))

(defn part2 [in]
  in)

#_(assert (= (part2 (parse example))))
#_(assert (= (part2 (parse input))))
