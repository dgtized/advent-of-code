(ns day05.rythmic-factory
  (:require [clojure.string :as str]
            [aoc.combinatorics :as ac]
            [clojure.set :as set]))

(def input (slurp "src/day05/input"))
(def example (slurp "src/day05/example"))

(defn parse [in]
  (re-seq #"\[[^\]]+\]" in))

(defn step [state cmd]
  (let [instr (last (re-matches #"\[([^\]]+)\]" cmd))]
    (cond (= instr "oct")
          (format "%o" (parse-long state))
          (= instr "bksp")
          (let [r (subs state 0 (dec (count state)))]
            (if (empty? r)
              "0" r))
          (str/starts-with? instr "*")
          (let [A (parse-long (str/replace-first instr "*" ""))]
            (format "%d" (* (parse-long state) A)))
          (str/starts-with? instr "/")
          (let [A (parse-long (str/replace-first instr "/" ""))]
            (format "%d" (int (/ (parse-long state) A))))
          (re-matches #"(\d+)->(\d+)" instr)
          (let [[a b] (drop 1 (re-matches #"(\d+)->(\d+)" instr))]
            (str/replace state a b))
          :else
          (str state instr))))

(comment (step "11" "[oct]")
         (step "50" "[bksp]")
         (step "5" "[bksp]")
         (step "5" "[*2]")
         (step "5" "[/2]")
         (step "101" "[1->2]")
         (step "0" "[1]"))

(defn limit-step [state cmd]
  (let [r (step state cmd)]
    (if (> (count r) 4)
      state
      r)))

(defn run-machine [start cmds]
  (reduce limit-step start cmds))

(defn all-paths
  [cmds max-depth]
  (->> (iterate (fn [paths]
                  (for [path paths
                        state cmds]
                    (conj path state)))
                (mapv vector cmds))
       (take max-depth)
       (apply concat)))

;; (count (all-paths (parse example) 3))
;; (count (all-paths (parse example) 4))

(defn part1 [in]
  (->> (for [path (all-paths (set in) 3)]
         [path (parse-long (run-machine "0" path))])
       (mapv second)
       distinct
       (apply +)))

(assert (= 4268 (part1 (parse example))))
(assert (= 19096 (part1 (parse input))))

(defn paths-from-state [state cmds]
  (distinct
   (for [path (all-paths cmds 3)]
     (parse-long (run-machine state path)))))

(defn part2 [in]
  (let [cmds (set in)]
    (loop [seen #{} queue [0]]
      (if (empty? queue)
        seen
        (let [state (peek queue)]
          (if (contains? seen state)
            (recur seen (pop queue))
            (let [new-states (paths-from-state (str state) cmds)]
              (recur (conj seen state)
                     (into queue new-states)))))))))

(time (assert (= 35332647 (apply + (part2 (parse example))))))
(time (assert (= 40829482 (apply + (part2 (parse input))))))
