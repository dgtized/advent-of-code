(ns aoc.collections)

(defn only
  "Returns first and only element of `xs` or `not-found` if multiple elements."
  ([xs] (only xs nil))
  ([xs not-found]
   (if-let [s (seq xs)]
     (if (next s)
       not-found
       (first s))
     not-found)))

(comment
  (assert (nil? (only nil)))
  (assert (= 1 (only [1])))
  (assert (nil? (only [1 2])))
  (assert (= ::not-found (only [1 nil] ::not-found))))

