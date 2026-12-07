(ns day07.lava-flows
  (:require
   [aoc.vector :as v]
   [clojure.string :as str])
  (:import
   [java.awt Color Graphics2D RenderingHints]
   [java.awt.image BufferedImage]
   [java.io File]
   [javax.imageio ImageIO]))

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
    (reduce (partial interpreter rules) {} (resolve-order in start))))

(defn part1 [in start]
  (get (solve in start) start))

(assert (= [10185 13797] (part1 (parse example) "SHOVEL")))
(assert (= [19385 14297] (part1 (parse input) "SHOVEL")))

(defn part2 [in]
  (reduce (fn [g place]
            (let [solution (solve in place)]
              (if (every? seq (vals solution))
                (merge g solution)
                g)))
          {}
          (mapv first in)))

(defn scaled [points size]
  (let [min-x (first (apply min-key first points))
        max-x (first (apply max-key first points))
        min-y (second (apply min-key second points))
        max-y (second (apply max-key second points))
        dx (- max-x min-x)
        dy (- max-y min-y)
        _ (println [[min-x max-x dx] [min-y max-y dy]])
        scale 12000.0]
    (for [[x y] points]
      [(* size (/ (- x 10000) scale))
       (* size (/ (- y 10000) scale))])))

(defn render [points filename]
  (let [size 1200
        image (BufferedImage. size size BufferedImage/TYPE_INT_ARGB)
        gr (.createGraphics image)]
    (try
      (.setRenderingHint gr
                         RenderingHints/KEY_ANTIALIASING
                         RenderingHints/VALUE_ANTIALIAS_ON)
      (.setColor gr Color/WHITE)
      (.fillRect gr 0 0 size size)
      (.setColor gr Color/BLACK)
      (doseq [[x y] points]
        (.drawOval gr (- x 1.5) (- y 1.5) 3 3))
      (ImageIO/write image "png" (File. (str "src/day06/" filename ".png")))
      image
      (finally (.dispose gr)))))

(render (scaled (vals (part2 (parse input))) 1200.0) "marks-spot")

