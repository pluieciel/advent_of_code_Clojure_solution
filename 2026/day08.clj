;advent-of-code-2026.day08
(ns day08
  (:require [clojure.string :as str]))

(let [[seed start len] (->> (slurp "2026/in08")
                        str/split-lines
                        (map #(-> % (str/split #": ") second)))]
  (def seed seed)
  (def seed-len (count seed))
  (def start (parse-long start))
  (def len (parse-long len)))

(defn sum "n(n+1)/2" [n] (quot (* n (inc n)) 2))

(defn group-of "first n with n(n+1)/2 >= t" [t]
  (long (Math/ceil (/ (dec (Math/sqrt (inc (* 8 t)))) 2))))

(defn pos->char [n]
  (if (<= n seed-len)
    (nth seed (dec n))
    (let [t (- n seed-len)
          g (group-of t)]
      (recur (- (* 2 g) (- t (sum (dec g))))))))

(defn solve [start len]
  (->> (range start (+ start len))
       (map pos->char)
       (apply str)))

;; part1
(solve start len)

;; part2
(solve (+ 100000000000000 start) len)
