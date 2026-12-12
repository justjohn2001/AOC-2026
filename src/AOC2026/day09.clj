(ns AOC2026.day09
  (:require [clojure.java.io :as io]
            [clojure.string :as s]))


(defn ijth [board [i j]]
  (cond (or (< j 0) (>= j (count board))) \#
        (or (< i 0) (>= i (count (nth board j)))) \#
        :else
        (-> board
            (nth j)
            (nth i))))

(def needs {[#{:need} #{:need} #{:blocked :empty} #{:blocked :empty}] \J
            [#{:need :empty} #{:need :empty} #{:blocked} #{:blocked}] \J
            [#{:need} #{:blocked :empty} #{:need} #{:blocked :empty}] \L
            [#{:need :empty} #{:blocked} #{:need :empty} #{:blocked}] \L
            [#{:need} #{:blocked :empty} #{:blocked :empty} #{:need}] \|
            [#{:need :empty} #{:blocked} #{:blocked} #{:need :empty}] \|
            [#{:blocked :empty} #{:need} #{:need} #{:blocked :empty}] \-
            [#{:blocked} #{:need :empty} #{:need :empty} #{:blocked}] \-
            [#{:blocked :empty} #{:need} #{:blocked :empty} #{:need}] \7
            [#{:blocked} #{:need :empty} #{:blocked} #{:need :empty}] \7
            [#{:blocked :empty} #{:blocked :empty} #{:need} #{:need}] \F
            [#{:blocked} #{:blocked} #{:need :empty} #{:need :empty}] \F
            })

(defn match-needs [all-needs]
  (reduce-kv (fn [n need result]
               (when (every? true? (map contains? need all-needs))
                 (reduced result)))
             nil
             needs))

(defn find-repairable
  [board i j]
  (let [up-ij [i (dec j)]
        up (cond (#{\# \- \L \J} (ijth board up-ij)) :blocked
                 (= \. (ijth board up-ij)) :empty
                 (#{\F \7 \|} (ijth board up-ij)) :need)
        left-ij [(dec i) j]
        left (cond (#{\# \| \7 \J} (ijth board left-ij)) :blocked
                   (= \. (ijth board left-ij)) :empty
                   (#{\L \F \-} (ijth board left-ij)) :need)
        right-ij [(inc i) j]
        right (cond (#{\# \| \F \L} (ijth board right-ij)) :blocked
                    (= \. (ijth board right-ij)) :empty
                    (#{\J \7 \-} (ijth board right-ij)) :need)
        down-ij [i (inc j)]
        down (cond (#{\# \- \F \7} (ijth board down-ij)) :blocked
                   (= \. (ijth board down-ij)) :empty
                   (#{\L \J \|} (ijth board down-ij)) :need)
        all-needs [up left right down]]
    (if-let [fixup (match-needs all-needs)]
      (let [row (nth board j)]
        (vector (into []
                      (concat (take j board)
                              [(into [] (concat (take i row)
                                                [fixup]
                                                (drop (inc i) row)))]
                              (drop (inc j) board)))
                (max (dec i) 0)
                (max (dec j) 0)))
      [board (inc i) j])))

(defn walk
  [b]
  (loop [board b
         i 0
         j 0]
    (cond
      (>= j (count board))
      board

      (>= i (count (nth board j)))
      (recur board 0 (inc j))

      (not= (ijth board [i j]) \.)
      (recur board (inc i) j)

      :else
      (let [[repaired i j] (find-repairable board i j)]
        (recur repaired i j)))))

(def print-cost
  {\| 2
   \- 3
   \F 5
   \7 7
   \L 11
   \J 13
   \. 0
   \# 0})

(defn position-factor
  [i j]
  (+ 1 (* 1000 i) j))

(defn calc-print-cost
  [board]
  (mapv #(println (apply str %)) board)
  (loop [cost 0
         i 0
         j 0]
    (cond
      (>= j (count board)) cost
      (>= i (count (nth board j))) (recur cost 0 (inc j))
      :else (let [i-cost (print-cost (ijth board [i j]))
                  p-factor (position-factor i j)
                  pos-cost (* i-cost p-factor)]
              (recur (+ cost pos-cost)
                     (inc i)
                     j))
      )))

(defn part1
  [file-name]
  (let [lines (-> file-name
                  io/resource
                  io/reader
                  line-seq)
        board (reduce (fn [b line]
                        (conj b (into [] (seq line))))
                      []
                      lines)
        fixed-board (walk board)]
    (calc-print-cost fixed-board)))
