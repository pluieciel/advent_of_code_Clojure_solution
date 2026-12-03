;advent-of-code-2026.day03
(ns day03
  (:require [clojure.string :as str]))

(def grid (->> (slurp "2026/in03") str/split-lines))
(def len (count grid))
(def poss
  (for [r (range len) c (range len) :when (= \# (get-in grid [r c]))]
    [r c]))
(def poss-set (set poss))

;; part1
(->> (for [[r1 c1] poss
           [_ c2] (filter (fn [[r c]] (and (= r r1) (> c c1))) poss)
           :let [r2 (+ r1 (- c2 c1))]
           :when (and (poss-set [r2 c1]) (poss-set [r2 c2]))]
       1)
     (reduce +))

;; part2
(->> (for [[r1 c1] poss
           [r2 c2] (filter (fn [[r c]] (and (>= r r1) (> c c1))) poss)
           :let [d1 (- r2 r1) d2 (- c2 c1)
                 r3 (+ r1 d2) c3 (- c1 d1)
                 r4 (+ r3 d1) c4 (+ c3 d2)]
           :when (and (poss-set [r3 c3]) (poss-set [r4 c4]))]
       1)
     (reduce +))
