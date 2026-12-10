(ns day08.word-pass
  (:require
   [clojure.math :as math]
   [clojure.string :as str]))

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

(defn seek [seed target limit]
  (some (fn [[s i]]
          (let [idx (str/index-of s target limit)]
            (when (> (or idx 0) limit)
              [idx (count s) i])))
        (iterate step [seed 0])))

(let [{:keys [seed]} (parse example)
      target "dceacbed" #_"edebcaac"
      hits (take 50
                 (iterate (fn [[limit & _]] (seek seed target (inc limit)))
                          [0 0 0]))]
  (mapv (fn [a b] [b (mapv - b a)])
        hits (rest hits)))

(defn indices-of [s value]
  (loop [start 0
         acc []]
    (if-let [idx (str/index-of s value start)]
      (recur (inc idx) (conj acc idx))
      acc)))

(let [opts (parse input)
      s (generate opts)]
  (into {} (for [letter (mapv str (:seed opts))]
             [letter (take 20 (indices-of s letter))])))

;; https://en.wikipedia.org/wiki/Triangular_number
(defn triangle-root [x]
  (if (<= x 0)
    0
    (long (/ (inc (math/sqrt (* 8 x))) 2))))

(defn progression [x]
  (/ (* x (inc x)) 2))

(defn get-char-at [seed pos]
  (let [length (count seed)
        root (triangle-root (- pos length))
        upper (+ (progression root) length)
        pos' (+ root (- upper pos))]
    (println [pos root upper pos'])
    (if (> pos' length)
      (recur seed pos')
      (nth seed (dec pos')))))

;; (generate2 (parse example))

(defn part2 [{:keys [seed start length]}]
  (apply str (for [pos (range start (+ start length))]
               (do (println "pos" pos)
                   (get-char-at seed pos)))))

(assert (= "edebcaac"
           (part2 (update (parse example) :start + 100000000000000))))
(assert (= "cwjppcvhfcwjhqhf"
           (part2 (update (parse input) :start + 100000000000000))))
