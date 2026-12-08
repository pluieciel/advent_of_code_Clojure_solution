;advent-of-code-2026.day08
(ns day08
  (:require [clojure.string :as str]))

(let [[s init len] (->> (slurp "2026/in08")
                        str/split-lines
                        (map #(-> % (str/split #": ") second)))]
  (def s s)
  (def seed-len (count s))
  (def start (parse-long init))
  (def len (parse-long len)))

(defn sum "n(n+1)/2" [n] (quot (* n (inc n)) 2))

(defn group-of "first n with n(n+1)/2 >= t" [t]
  (long (Math/ceil (/ (dec (Math/sqrt (inc (* 8 t)))) 2))))

(defn pos->char [n]
  (if (<= n seed-len)
    (nth s (dec n))
    (let [t (- n seed-len)
          g (group-of t)]
      (recur (- (* 2 g) (- t (sum (dec g))))))))

(defn solve [s len]
  (->> (range s (+ s len))
       (map pos->char)
       (apply str)))

;; part1
(solve start len)

;; part2
(solve (+ 100000000000000 start) len)
