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

(defn resolve-order [in start]
  (plan-for (as-graph in) start))

(comment (resolve-order (parse example) "SHOVEL")
         (resolve-order (parse input) "SHOVEL"))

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

(defn solve [in start]
  (let [rules (into {} (for [[place & args] in]
                         [place args]))]
    (get (reduce (partial interpreter rules) {} (resolve-order in start))
         start)))

(assert (= [10185 13797] (solve (parse example) "SHOVEL")))
(assert (= [19385 14297] (solve (parse input) "SHOVEL")))

(defn part2 [in]
  in)

(assert (= (solve (parse input) "X")))
