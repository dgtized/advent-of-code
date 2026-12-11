(ns aoc.math
  (:require [clojure.math :as math]))

;; borrowed from https://rosettacode.org/wiki/Least_common_multiple#Clojure
(defn gcd
  [a b]
  (if (zero? b)
    a
    (recur b (mod a b))))

(defn lcm
  [a b]
  (/ (* a b) (gcd a b)))

(defn divisors [v]
  (for [d (range 1 (inc (math/ceil (/ v 2))))
        :when (zero? (rem v d))]
    d))
