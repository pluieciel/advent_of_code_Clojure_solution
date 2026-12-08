;advent-of-code-2026.day08
(ns day08
  (:require [clojure.string :as str]))

(let [[s init len] (->> (slurp "2026/in08")
                        str/split-lines
                        (map #(-> % (str/split #": ") second)))]
  (def s s)
  (def seed-len (count s))
  (def pos (parse-long init))
  (def len (parse-long len)))

(defn sum [n] (quot (* n (inc n)) 2))

(defn group-of
  "Smallest g with (sum g) >= t."
  [t]
  (long (Math/ceil (/ (dec (Math/sqrt (inc (* 8 t)))) 2))))

(def f
  (memoize
   (fn [n]
     (if (<= n seed-len)
       (nth s (dec n))
       (let [todo (- n seed-len)
             group-idx (group-of todo)
             idx-in-group (- (inc group-idx) (- todo (sum (dec group-idx))))
             idx (+ group-idx idx-in-group -1)]
         (f idx))))))

;; part1
(->> (range pos (+ pos len))
     (map f)
     (apply str))

;; part2
(->> (map #(+ 100000000000000 %)[pos (+ pos len)])
     (apply range)
     (map f)
     (apply str))
