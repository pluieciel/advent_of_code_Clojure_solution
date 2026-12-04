;advent-of-code-2026.day04
(ns day04
  (:require [clojure.string :as str]))

(def barcodes (->> (slurp "2026/in04") str/split-lines))

(defn solve [barcode]
  (loop [l 1]
    (let [groups (partition l l (repeat \?) barcode)
          pos-groups (apply map vector groups)]
      (if (every? #(<= (count (disj (set %) \?)) 1) pos-groups)
        l
        (recur (inc l))))))

;; part1
(transduce (map solve) + barcodes)

;; part2
(solve (apply str barcodes))
