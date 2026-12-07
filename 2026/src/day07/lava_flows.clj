(ns day07.lava-flows
  (:require
   [aoc.vector :as v]
   [clojure.string :as str]))

(def input (slurp "src/day07/input"))
(def example (slurp "src/day07/example"))

(defn plan-for [deps start]
  (letfn [(visit [[visited order] place]
            (if (visited place)
              [visited order]
              (let [[v' o'] (reduce visit
                                    [(conj visited place) order]
                                    (get deps place #{}))]
                [v' (conj o' place)])))]
    (second (visit [#{} []] start))))

(defn parse [in]
  (for [line (str/split-lines in)]
    (if-let [m (re-find #"^(\w+) is" line)]
      (let [sym (second m)]
        (into [sym]
              (condp re-find line
                #"at (\d+),(\d+)" :>>
                (fn [m] [:at (mapv parse-long (rest m))])
                #"is ([+-]\d+),([+-]\d+) from (\w+)" :>>
                (fn [[_ a b c]] [:from [(parse-long a) (parse-long b)] c])
                #"is between (\w+) and (\w+)" :>>
                (fn [[_ a b]] [:between a b])
                [:err line])))
      [line])))

(defn as-graph [in]
  (->> (for [[node cmd & args] in]
         [node (cond (= cmd :at)
                     #{}
                     (= cmd :from)
                     (set [(last args)])
                     (= cmd :between)
                     (set args))])
       (into {})))

(defn resolve-order [in]
  (plan-for (as-graph in) "SHOVEL"))

(comment (resolve-order (parse example))
         (resolve-order (parse input)))

(defn interpreter [rules g place]
  (let [[cmd & args] (get rules place)]
    (assoc g place
           (cond (= cmd :at)
                 (first args)
                 (= cmd :from)
                 (v/v+ (get g (last args) [0 0]) (first args))
                 (= cmd :between)
                 (mapv int (v/v* (v/v+ (get g (first args) [0 0])
                                       (get g (second args) [0 0]))
                                 0.5))))))

(defn part1 [in]
  (let [rules (into {} (for [[place & args] in]
                         [place args]))]
    (reduce (partial interpreter rules) {} (resolve-order in))))

(assert (= [10185 13797] (get (part1 (parse example)) "SHOVEL")))
(assert (= [19385 14297] (get (part1 (parse input)) "SHOVEL")))

(defn part2 [in]
  in)

(assert (= (part2 (parse example))))
(assert (= (part2 (parse input))))
