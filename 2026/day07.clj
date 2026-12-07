;advent-of-code-2026.day07
(ns day07
  (:require [clojure.string :as str]))

(def conditions
  (->> (slurp "2026/in07")
       str/split-lines))

;; part1
;; Each light is a delay that forces its dependencies, so they resolve in order on demand.
(def ops {"+" + "-" -})

(def delay-dict
  (reduce (fn [dict condition]
            (condp re-find condition
              #"at"      (let [[node x y] (re-seq #"[A-Z]+|\d+" condition)]
                           (assoc dict node (delay [(parse-long x) (parse-long y)])))
              #"from"    (let [[node sx dx sy dy from] (re-seq #"[A-Z]+|[+-]|\d+" condition)
                               [opx opy] (map ops [sx sy])
                               [dx dy]   (map parse-long [dx dy])]
                           (assoc dict node
                                  (delay (let [[fx fy] @(delay-dict from)]
                                           [(opx fx dx) (opy fy dy)]))))
              #"between" (let [[node a b] (re-seq #"[A-Z]+" condition)]
                           (assoc dict node
                                  (delay (let [[xa ya] @(delay-dict a)
                                               [xb yb] @(delay-dict b)]
                                           [(quot (+ xa xb) 2) (quot (+ ya yb) 2)]))))))
          {}
          conditions))

@(delay-dict "SHOVEL")

;; part2
;; Gaussian elimination per axis with exact ratios; an equation [row c] means sum(coef * var) = c.
;; Midpoints are treated as exact (a + b = 2m).
(defn clean [row]
  (into {} (remove (comp zero? val) row)))

(defn equations
  "[x-eq y-eq] for one line."
  [condition]
  (condp re-find condition
    #"at"      (let [[node x y] (re-seq #"[A-Z]+|\d+" condition)]
                 [[{node 1} (parse-long x)]
                  [{node 1} (parse-long y)]])
    #"from"    (let [[node sx dx sy dy from] (re-seq #"[A-Z]+|[+-]|\d+" condition)
                     row (clean (merge-with + {node 1} {from -1}))]
                 [[row ((ops sx) (parse-long dx))]
                  [row ((ops sy) (parse-long dy))]])
    #"between" (let [[node a b] (re-seq #"[A-Z]+" condition)
                     row (clean (merge-with + {a 1} {b 1} {node -2}))]
                 [[row 0] [row 0]])))

(defn eliminate
  "Removes v from eq using v's pivot p."
  [[row c :as eq] v [prow pc]]
  (let [k (get row v 0)]
    (if (zero? k)
      eq
      [(clean (merge-with + row (update-vals prow #(* (- k) %))))
       (- c (* k pc))])))

(defn add-equation
  "Reduces eq by the pivots; any var left becomes a new pivot."
  [pivots eq]
  (let [[row c] (reduce (fn [eq v] (if-let [p (pivots v)] (eliminate eq v p) eq))
                        eq
                        (keys (first eq)))]
    (if (empty? row)
      pivots                                   ; redundant
      (let [[v k] (first row)
            p [(update-vals row #(/ % k)) (/ c k)]]
        (-> (update-vals pivots #(eliminate % v p))
            (assoc v p))))))

(defn solve-axis
  "Values of the fully determined vars."
  [eqs]
  (into {}
        (for [[v [row c]] (reduce add-equation {} eqs)
              :when (= 1 (count row))]
          [v c])))

(let [eqs (map equations conditions)
      xs (solve-axis (map first eqs))
      ys (solve-axis (map second eqs))]
  (mapv long [(xs "X") (ys "X")]))
