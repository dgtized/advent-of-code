(ns day01.dusty-shed)

(def input (slurp "src/day01/input"))
(def example (slurp "src/day01/example"))

(defn parse [in]
  (mapv parse-long (re-seq #"\d+" in)))

(defn solve [direction in]
  (apply * (mapv first (take 3 (sort-by second direction (frequencies in))))))

(defn part1 [in]
  (solve #(compare %2 %1) in))

(assert (= 186276 (part1 (parse example))))
(assert (= 16309368 (part1 (parse input))))

(defn part2 [in]
  (solve compare in))

(assert (= 193050 (part2 (parse example))))
(assert (= 60294190 (part2 (parse input))))
