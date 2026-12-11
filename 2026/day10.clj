;advent-of-code-2026.day10
(ns day10
  (:require [clojure.string :as str]
            [clojure.data.priority-map :refer [priority-map]]))

(def grids
  (->> (str/split (slurp "2026/in10") #"\n\n")
       (map str/split-lines)))

(def nbs [[0 1] [0 -1] [1 0] [-1 0]])

(defn cells [grid ch]
  (for [r (range (count grid)), c (range (count (first grid)))
        :when (= ch (get-in grid [r c]))]
    [r c]))

(defn move
  "Position after one step in direction d; walls leave it in place."
  [grid p d]
  (let [q (mapv + p d)]
    (if (= \# (get-in grid q)) p q)))

(defn distances
  "BFS from start: every reachable position -> fewest moves."
  [grid start]
  (loop [frontier [start], dist {start 0}, k 0]
    (if (empty? frontier)
      dist
      (let [nxt (distinct (remove dist (for [p frontier, d nbs] (move grid p d))))]
        (recur nxt (into dist (map vector nxt (repeat (inc k)))) (inc k))))))

;; Each robot has its own compartment with one shelter, so it gets that shelter's distance map.
(defn region [grid]
  (let [robots (vec (cells grid \@))
        maps (map #(distances grid %) (cells grid \S))]
    {:grid grid
     :robots robots
     :dists (mapv (fn [r] (first (filter #(contains? % r) maps))) robots)}))

(def regions (map region grids))

;; part1
;; Robots move one at a time, so the total is each robot's own maze distance.
(defn solo [{:keys [robots dists]}]
  (reduce + (map get dists robots)))

(->> regions (map solo) (reduce *))

;; part2
;; A* over all robot positions together. Each instruction moves a robot at most one step,
;; so the largest maze distance is a lower bound on the instructions left.
(defn broadcast [{:keys [grid robots dists]}]
  (let [h (fn [s] (apply max (map get dists s)))]
    (loop [open (priority-map robots (h robots)), g {robots 0}]
      (let [[s _] (peek open)
            k (g s)]
        (if (zero? (h s))
          k
          (let [nexts (for [d nbs
                            :let [n (mapv #(move grid % d) s)]
                            :when (< (inc k) (get g n ##Inf))]
                        n)]
            (recur (reduce #(assoc %1 %2 (+ (inc k) (h %2))) (pop open) nexts)
                   (reduce #(assoc %1 %2 (inc k)) g nexts))))))))

(->> regions (map broadcast) (reduce *))
