(ns day08.word-pass)

(def input (slurp "src/day08/input"))
(def example (slurp "src/day08/example"))

(defn parse [in]
  (let [[seed start length] (map second (re-seq #": ([^\n]+)\n" in))]
    {:seed seed :start (parse-long start) :length (parse-long length)}))

(defn step [[s i]]
  [(str s (apply str (reverse (subs s i (+ i i 1)))))
   (inc i)])

(defn generate [{:keys [seed start length]}]
  (ffirst (drop-while (fn [[s _]]
                        (< (count s) (+ start length 1)))
                      (iterate step [seed 0]))))

(defn part1 [{:keys [start length] :as opts}]
  (let [gen (generate opts)]
    (subs gen (dec start) (dec (+ start length)))))

(comment
  (generate (parse example))
  (generate (parse input)))

(assert (= "dceacbed" (part1 (parse example))))
(assert (= "hfcwjvcpqhvwjpqh" (part1 (parse input))))

(defn part2 [in]
  in)

(assert (= (part2 (parse example))))
(assert (= (part2 (parse input))))
