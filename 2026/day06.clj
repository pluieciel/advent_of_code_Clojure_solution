;advent-of-code-2026.day06
(ns day06
  (:require [clojure.string :as str]
            [clojure.set :as set]))

(def connections
  (->> (slurp "2026/in06")
       str/split-lines
       (map #(re-seq #"\d+" %))))

(def grid
  (reduce (fn [g [a b]]
            (-> g
                (update a (fnil conj #{}) b)
                (update b (fnil conj #{}) a)))
          {}
          (for [[node & nodes] connections, n nodes] [node n])))

(def corners (filter #(= 2 (count (val %))) grid))

;; part1
;; BFS from all 4 corners at once; the last node reached is the center.
;; Subtracting only `visited` (not `current`) is enough because nodes in the
;; same BFS level are never adjacent in a square grid.
;; Stopping at 1 unvisited node assumes an odd side length.
(defn bfs-step [visited current unvisited]
  (if (= 1 (count unvisited))
    (first unvisited)
    (let [neighbors (->> current (map grid) (apply set/union))
          new-neighbors (set/difference neighbors visited)]
      (recur (into visited current) new-neighbors (apply disj unvisited current)))))

(bfs-step #{} (map key corners) (set (keys grid)))

;; part2
(defn nxt-nbs [current done]
  (->> current (map grid) (apply set/union) (remove done) set))

;; Assign coordinates outward from a corner at [0 0].
;; An edge node has one placed neighbor and extends along that axis.
;; An interior node's placed neighbors are at (x-1, y) and (x, y-1),
;; so the max of each coordinate gives (x, y).
(defn bfs-dp-step [done frontier]
  (if (empty? frontier)
    done
    (recur (into done
                 (for [node frontier
                       :let [done-nbs (filter done (grid node))]]
                   (if (= 1 (count done-nbs))
                     (let [[x y] (done (first done-nbs))]
                       [node (if (zero? x) [0 (inc y)] [(inc x) 0])])
                     (let [[[x1 y1] [x2 y2]] (map done done-nbs)]
                       [node [(max x1 x2) (max y1 y2)]]))))
           (nxt-nbs frontier done))))

(def transforms
  [(fn [[x y]] [x y])            ; identity
   (fn [[x y]] [(- y) x])        ; rotate 90°
   (fn [[x y]] [(- x) (- y)])    ; rotate 180°
   (fn [[x y]] [y (- x)])        ; rotate 270°
   (fn [[x y]] [x (- y)])        ; mirror across the x axis
   (fn [[x y]] [(- x) y])        ; mirror across the y axis
   (fn [[x y]] [y x])            ; mirror across y = x
   (fn [[x y]] [(- y) (- x)])])  ; mirror across y = -x

(defn find-transform [olds news]
  (->> transforms
       (map (fn [r]
              (let [t (mapv - (first news) (r (first olds)))]   ; shift from point 1
                (fn [p] (mapv + (r p) t)))))
       (filter (fn [f] (= (map f olds) news)))
       first))

(let [[a bc] (first corners)
      [b c] (seq bc)
      done {a [0 0] b [0 1] c [1 0]}
      coords (bfs-dp-step done (nxt-nbs [b c] done))
      olds (map coords ["1" "2" "3"])
      news [[47 30] [29 59] [56 35]]
      transform (find-transform olds news)]
  (transform (coords "2026")))
