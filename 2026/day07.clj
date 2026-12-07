;advent-of-code-2026.day07
(ns day07
  (:require [clojure.string :as str]))

(def conditions
  (->> (slurp "2026/in07")
       str/split-lines))

;; part1
;; Each light is a delay that forces its dependencies, so they resolve in order on demand.
(def delay-dict
  (reduce (fn [dict condition]
            (let [[node & args] (re-seq #"[A-Z]+|[+-]?\d+" condition)]
              (assoc dict node
                     (condp re-find condition
                       #"at"      (delay (mapv parse-long args))
                       #"from"    (let [[dx dy from] args
                                        d (map parse-long [dx dy])]
                                    (delay (mapv + @(delay-dict from) d)))
                       #"between" (let [[a b] args]
                                    (delay (mapv #(quot (+ %1 %2) 2) @(delay-dict a) @(delay-dict b))))))))
          {}
          conditions))

@(delay-dict "SHOVEL")

;; part2
;; Every line is a linear constraint; Z3 solves them all at once (midpoints treated as exact).
;; Without Z3, manual Gaussian elimination per axis with exact ratios works too.
(import '[com.microsoft.z3 Context Expr Status])

(def ctx (Context.))
(defn pos [node] [(.mkRealConst ctx (str node "_x")) (.mkRealConst ctx (str node "_y"))])
(defn lit [x] (.mkReal ctx (long x)))
(defn sum [& xs] (.mkAdd ctx (into-array Expr xs)))
(defn eq [a b] (.mkEq ctx a b))

(defn constraints [condition]
  (let [t (re-seq #"[A-Z]+|[+-]?\d+" condition)]
    (condp re-find condition
      #"at"      (let [[node x y] t]
                   (map eq (pos node) (map (comp lit parse-long) [x y])))
      #"from"    (let [[node dx dy from] t]
                   (map #(eq %1 (sum %2 (lit (parse-long %3)))) (pos node) (pos from) [dx dy]))
      #"between" (let [[node a b] t]
                   (map #(eq (sum %1 %1) (sum %2 %3)) (pos node) (pos a) (pos b))))))

(let [s (.mkSolver ctx)
      _ (.add s (into-array Expr (mapcat constraints conditions)))
      _ (.check s)
      xy (pos "X")
      vals (map #(.eval (.getModel s) % false) xy)]
  ;; X is only determined if no other solution moves it.
  (.add s (into-array Expr [(.mkOr ctx (into-array Expr (map #(.mkNot ctx (eq %1 %2)) xy vals)))]))
  {:x (mapv #(Math/round (double (/ (bigint (.getBigIntNumerator %)) (bigint (.getBigIntDenominator %))))) vals)
   :unique (= Status/UNSATISFIABLE (.check s))})
