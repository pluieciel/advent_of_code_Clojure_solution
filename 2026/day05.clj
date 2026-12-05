;advent-of-code-2026.day05
(ns day05
  (:require [clojure.string :as str]
            [clojure.math.combinatorics :as combo]))

(def buttons (-> (slurp "2026/in05") (str/split #" ")))

(defn btn->f [btn]
  (let [s (subs btn 1 (dec (count btn)))]
    (condp re-matches s
      #"\d"          #(+ (parse-long s) (* 10 %))
      #"([*/])(\d)"  :>> (fn [[_ op a]] #(({"*" * "/" quot} op) % (parse-long a)))
      #"(\d)->(\d)"  :>> (fn [[_ a b]] #(parse-long (str/replace (str %) a b)))
      #"oct"         #(parse-long (Long/toString % 8))
      #"bksp"        #(quot % 10))))

(def b-fs (map btn->f buttons))

;; part1
(->> (mapcat #(combo/selections b-fs %) (range 4))
     (map (fn [fs] (reduce #(%2 %1) 0 fs)))
     set
     (reduce +))

;; part2
(defn press-each [n]
  (map #(let [r (% n)] (if (> r 9999) n r)) b-fs))

(defn dfs [seen n]
  (reduce (fn [seen r]
            (if (seen r)
              seen
              (dfs (conj seen r) r)))
          seen
          (press-each n)))

(reduce + (dfs #{0} 0))
