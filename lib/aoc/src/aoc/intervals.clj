(ns aoc.intervals)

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

(comment
  (assert (= [[1 7] [9 10]]
             (merge-intervals [[1 5] [2 4] [3 6] [6 7] [9 9] [9 10]]))))
