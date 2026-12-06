;advent-of-code-2026.day05
(ns day06
  (:require [clojure.string :as str]
            [clojure.set :as set]))

(def connections
  (->> (slurp "2026/in06")
       str/split-lines
       (map #(->> % (re-seq #"\d+")))))

(def grid
  (reduce (fn [dict [node & nodes]]
            (-> dict
                ((fn [d]
                  (reduce #(assoc % %2 (conj (get % %2 #{}) node))
                          d
                          nodes)))
                (#(assoc % node (set/union (set nodes) (get % node #{}))))))
          {}
          connections))

(def corners (filter #(= 2 (count (val %))) grid))

;; part1
(defn bfs-step [visited current unvisited]
  (if (= 1 (count unvisited))
    (first unvisited)
    (let [neighbors (->> current (map grid) (apply set/union))
          new-neighbors (set/difference neighbors visited)]
      (recur (into visited current) new-neighbors (apply disj unvisited current)))))

(bfs-step #{} (keys corners) (set (keys grid)))

;; part2
(defn nxt-nbs [current done]
 (as-> current a
   (map grid a)
   (apply set/union a)
   (set/difference a (set (keys done)))))

(def relative-base
  (let [[a bc] (first corners)
        [b c] (into '() bc)
        done {a [0 0] b [0 1] c [1 0]}]
    [done
     (nxt-nbs [b c] done)]))

(defn bfs-step2 [done frontier]
  (if (empty? frontier)
    done
    (recur (into done
                 (for [node frontier
                       :let [done-nbs (set/intersection (set (keys done)) (grid node))]]
                   (if (= 1 (count done-nbs))
                     (let [[x y] (done (first done-nbs))]
                       {node (if (zero? x) [0 (inc y)] [(inc x) 0])})
                     (let [[[x1 y1] [x2 y2]] (map done done-nbs)]
                       {node [(max x1 x2) (max y1 y2)]}))))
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

(let [relative-coordinates (apply bfs-step2 relative-base)
      olds (map relative-coordinates ["1" "2" "3"])
      news [[47 30] [29 59] [56 35]]
      transform (find-transform olds news)]
  (transform (relative-coordinates "2026")))
