;advent-of-code-2026.day09
(ns day09
  (:require [clojure.string :as str]))

(def lines
  (->> (slurp "2026/in09")
       str/split-lines))

(def len (count lines))

;; Edges are keyed by the doubled midpoint between two tiles.
(def nbs [[0 -1] [0 1] [-1 0] [1 0]])   ; up down left right

(defn edge-keys [x y]
  (map #(mapv + [(* 2 x) (* 2 y)] %) nbs))

;; shape -> [up down left right], 1 = connected
(def shapes {\| [1 1 0 0], \- [0 0 1 1], \F [0 1 0 1],
             \7 [0 1 1 0], \L [1 0 0 1], \J [1 0 1 0]})
(def cost {\| 2, \- 3, \F 5, \7 7, \L 11, \J 13})
(def price (into {} (for [[ch v] shapes] [v (cost ch)])))

(def grid
  (into {}
        (for [x (range len) y (range len)
              :let [tile (get-in lines [y x])
                    ks (edge-keys x y)
                    border [(zero? y) (= y (dec len)) (zero? x) (= x (dec len))]]
              kv (cond
                   (shapes tile) (map vector ks (shapes tile))
                   (= tile \#)   (map vector ks (repeat 0))
                   :else         (for [[k b] (map vector ks border) :when b] [k 0]))]
          kv)))

(def tiles (for [x (range len) y (range len) :when (not= \# (get-in lines [y x]))] [x y]))

(defn counts [g [x y]]
  (let [{ones 1 zeros 0} (frequencies (keep g (edge-keys x y)))]
    [(or ones 0) (or zeros 0)]))

;; Each tile has exactly 2 connections: 2 ones -> rest 0, 2 zeros -> rest 1.
(defn degree-rule [g ts]
  (for [t ts
        :let [[ones zeros] (counts g t)]
        :when (or (= 2 ones) (= 2 zeros))
        e (remove g (apply edge-keys t))]
    [e (if (= 2 ones) 0 1)]))

;; Unknown edges count as 0; at the fixpoint, a tile with 2 ones has its other edges set to 0.
(defn print-time [g]
  (->> (for [x (range len) y (range len)
             :let [p (price (mapv #(get g % 0) (edge-keys x y)))]
             :when p]
         (* p (+ 1 y (* 1000 x))))
       (reduce +)))

;; part1
(def final
  (loop [g grid]
    (let [new (into {} (degree-rule g tiles))]
      (if (empty? new) g (recur (into g new))))))

(print-time final)

;; part2
;; Every non-# tile is on one loop. Alternate two rules to a fixpoint, guessing when stuck:
;; degree (exactly 2 connections) and no early loop (an edge can't join the two ends of
;; the same path, found with union-find, unless that path already covers every tile).
(def total (count tiles))

(defn edge-tiles [[ex ey]]
  (if (odd? ex)
    [[(quot (dec ex) 2) (quot ey 2)] [(quot (inc ex) 2) (quot ey 2)]]
    [[(quot ex 2) (quot (dec ey) 2)] [(quot ex 2) (quot (inc ey) 2)]]))

(defn root [parent x]
  (let [p (get parent x x)]
    (if (= p x) x (recur parent p))))

(defn components
  "Union-find [parent size] over the 1-edges, or nil if an early loop closed."
  [g]
  (reduce (fn [[parent size :as uf] e]
            (let [[ra rb] (map #(root parent %) (edge-tiles e))
                  sa (get size ra 1)
                  sb (get size rb 1)]
              (cond
                (not= ra rb) (let [[small big] (if (< sa sb) [ra rb] [rb ra])]
                               [(assoc parent small big) (assoc size big (+ sa sb))])
                (< sa total) (reduced nil)
                :else        uf)))
          [{} {}]
          (for [[e v] g :when (= 1 v)] e)))

(defn loop-rule [g [parent size] ts]
  (for [t ts
        e (remove g (apply edge-keys t))
        :let [[ra rb] (map #(root parent %) (edge-tiles e))]
        :when (and (= ra rb) (< (get size ra 1) total))]
    [e 0]))

(defn propagate
  "Both rules to a fixpoint, or nil on a contradiction."
  [g]
  (loop [g g, ts tiles]
    (when-let [uf (components g)]
      (when-not (some #(let [[ones zeros] (counts g %)] (or (> ones 2) (> zeros 2))) ts)
        (let [ts (filter #(some (complement g) (apply edge-keys %)) ts)
              new (into {} (concat (degree-rule g ts) (loop-rule g uf ts)))]
          (if (empty? new)
            g
            (recur (into g new) ts)))))))

(defn search [g]
  (when-let [g (propagate g)]
    (if-let [e (first (for [t tiles, e (apply edge-keys t) :when (not (contains? g e))] e))]
      (or (search (assoc g e 1)) (search (assoc g e 0)))
      g)))

(print-time (search final))
