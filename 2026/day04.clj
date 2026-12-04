;advent-of-code-2026.day04
(ns day04
  (:require [clojure.string :as str]))

(def barcodes (->> (slurp "2026/in04") str/split-lines))

(defn fits? [barcode l]
  (reduce (fn [seen [i c]]
            (let [k (mod i l)
                  prev (seen k)]
              (cond (= c \?)    seen
                    (nil? prev) (assoc seen k c)
                    (= prev c)  seen
                    :else       (reduced false))))
          {}
          (map-indexed vector barcode)))

(defn solve [barcode]
  (first (filter #(fits? barcode %) (iterate inc 1))))

;; part1
(transduce (map solve) + barcodes)

;; part2
(solve (apply str barcodes))
