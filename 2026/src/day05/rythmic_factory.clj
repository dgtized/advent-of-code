(ns day05.rythmic-factory
  (:require [clojure.string :as str]
            [aoc.combinatorics :as ac]))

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

(defn run-machine [cmds]
  (reduce step "0" cmds))

(defn all-paths
  [cmds max-depth]
  (->> (iterate (fn [paths]
                  (for [path paths
                        state cmds]
                    (conj path state)))
                (mapv vector cmds))
       (take max-depth)
       (apply concat)))

(defn part1 [in]
  (->> (for [path (all-paths (set in) 3)]
         [path (parse-long (run-machine path))])
       (mapv second)
       distinct
       (apply +)))

(assert (= 4268 (part1 (parse example))))
(assert (= 19096 (part1 (parse input))))

(defn part2 [in]
  in)

(assert (= (part2 (parse example))))
(assert (= (part2 (parse input))))
