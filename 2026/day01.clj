;advent-of-code-2026.day01
(ns day01
  (:require [clojure.string :as str]))

(def data (slurp "2026/in01"))

(defn cal [order]
  (->> data
       str/split-lines
       (map read-string)
       frequencies
       (sort-by #(order (second %)))
       (take 3)
       (reduce #(* %1 (first %2)) 1)))

;; part1
(cal -)

;; part2
(cal +)