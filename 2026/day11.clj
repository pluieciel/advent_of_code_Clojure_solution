;advent-of-code-2026.day11
(ns day11
  (:require [clojure.string :as str]))

(defn parse [line]
  (let [[_ add sub cmp y] (re-matches #"acc = (?:acc \+ (-?\d+)|(-?\d+) - acc)(?: if acc ([<>]) (-?\d+))?" line)]
    {:add (some-> add parse-long)    ; acc = acc + add
     :sub (some-> sub parse-long)    ; acc = sub - acc
     :cmp cmp                        ; "<", ">", or nil
     :y   (some-> y parse-long)}))

(def cmds (->> (slurp "2026/in11") str/split-lines (map parse)))

;; part1
(def cmp-fn {"<" < ">" >})

(defn run [acc {:keys [add sub cmp y]}]
  (if (or (nil? cmp) ((cmp-fn cmp) acc y))
    (if add (+ acc add) (- sub acc))
    acc))

(reduce run 2026 cmds)

;; part2
;; Track, for each acc value, how many starting IDs lead to it, as [lo hi count] segments.
;; Each instruction shifts or reflects the segments; overlapping counts are added up,
;; so the list stays short even though the answer is huge.
(def inf 100000000000000000)   ; far beyond any value the input can reach

(defn normalize
  "Adds up overlapping [lo hi count] segments, then merges neighbors with equal counts."
  [segs]
  (let [events (reduce (fn [m [lo hi c]]
                         (-> m (update lo (fnil + 0) c) (update (inc hi) (fnil + 0) (- c))))
                       (sorted-map)
                       segs)]
    (reduce (fn [acc [lo hi c :as seg]]
              (let [[plo phi pc] (peek acc)]
                (if (and (= pc c) (= phi (dec lo)))
                  (conj (pop acc) [plo hi c])
                  (conj acc seg))))
            []
            (for [[[lo nxt] c] (map vector (partition 2 1 (keys events)) (reductions + (vals events)))
                  :when (pos? c)]
              [lo (dec nxt) c]))))

(defn step [segs {:keys [add sub cmp y]}]
  (let [f (if add
            (fn [lo hi] [(+ lo add) (+ hi add)])
            (fn [lo hi] [(- sub hi) (- sub lo)]))]
    (normalize
     (for [[lo hi cnt] segs
           [l h run?] (case cmp
                        nil [[lo hi true]]
                        "<" [[lo (min hi (dec y)) true] [(max lo y) hi false]]
                        ">" [[(max lo (inc y)) hi true] [lo (min hi y) false]])
           :when (<= l h)]
       (if run? (conj (f l h) cnt) [l h cnt])))))

(->> (reduce step [[(- inf) inf 1]] cmds)
     (keep (fn [[lo hi c]] (when (<= lo 2026 hi) c)))
     (reduce +))
