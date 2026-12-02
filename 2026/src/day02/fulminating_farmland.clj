(ns day02.fulminating_farmland)

(def input (slurp "src/day02/input"))
(def example (slurp "src/day02/example"))

(defn str->vec [in]
  (vec (re-seq #"." in)))

(def distances
  (let [s (str->vec "roygbvroygbv")]
    (into {}
          (for [start (str->vec "roygbv")
                end (str->vec "roygbv")]
            [[start end] (->> s
                              (drop-while #(not= % start))
                              (drop 1)
                              (take-while #(not= % end))
                              count
                              inc)]))))

(defn distance [a b]
  (get distances [a b]))

(defn parse [in]
  (str->vec in))

(defn part1 [path]
  (last (reduce (fn [[a cost] b]
                  [b (+ cost (distance a b))])
                ["r" 0]
                path)))

(assert (= 16 (part1 (parse example))))
(assert (= 3958 (part1 (parse input))))

(defn part2 [in]
  (let [fs (frequencies in)]
    (loop [curr "r" cost 0 goals fs]
      (if (empty? goals)
        cost
        (let [furthest (apply max-key (fn [x] (distance curr x)) (keys goals))
              step (distance curr furthest)]
          (recur furthest (+ cost step (* 6 (dec (get goals furthest))))
                 (dissoc goals furthest)))))))

(frequencies (str->vec "rybryb"))
(part2 (str->vec "rybryb"))

(assert (= 32 (part2 (parse "rybryb"))))
(assert (= 33 (part2 (parse "vrvbvg"))))
(assert (= 6511 (part2 (parse input))))
