;advent-of-code-2026.day02
(ns day02
  (:require [clojure.string :as str]))

(def pos (->> (slurp "2026/in02") (cons \r)))

(def dict (->> "roygbvr" (map-indexed #(hash-map %2 %1)) (apply merge)))

(defn step->n [step]
  (let [[from to] (map dict step)
        diff (- to from)]
    (if (<= diff 0)
      (+ 6 diff)
      diff)))

(defn pos->sum [pos]
  (->> pos
       (partition 2 1)
       (map step->n)
       (reduce +)))

;; part1
(->> pos
     pos->sum)

;; part2
(->> pos
     (sort-by dict >)
     pos->sum)
