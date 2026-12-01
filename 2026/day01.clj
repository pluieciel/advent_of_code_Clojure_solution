;advent-of-code-2026.day01
(ns day01
  (:require [clojure.string :as str]))

(defn parse [path]
  (->> (slurp path) str/split-lines (map parse-long)))

(def ids (parse "2026/in01"))

(defn solve [cmp]
  (->> (frequencies ids)
       (sort-by val cmp)
       (take 3)
       (map key)
       (apply *)))

;; part1
(solve >)

;; part2
(solve <)