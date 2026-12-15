(ns AOC2026.day10
  (:require [clojure.java.io :as io]
            [clojure.string :as s]))

(defn ijth
  [board [i j]]
  (cond (or (< j 0) (>= j (count board))) \#
        (or (< i 0) (>= i (count (nth board j)))) \#
        :else
        (-> board
            (nth j)
            (nth i))))

(defn set-ij
  [board [i j] value]
  (let [row (nth board j)]
    (into []
          (concat (take j board)
                  [(into [] (concat (take i row)
                                    [value]
                                    (drop (inc i) row)))]
                  (drop (inc j) board)))))

(defn add-vec
  [a b]
  (mapv + a b))

(defn walk-maze1
  [b start]
  (loop [[[board pos dist] & rest-of-queue] [[b start 0]]]
    (let [neighbors (reduce (fn [queue delta]
                              (let [neighbor (add-vec pos delta)
                                    neighbor-val (ijth board neighbor)]
                                (cond
                                  (and (number? neighbor-val)
                                       (> neighbor-val (inc dist)))
                                  (conj queue
                                        [(set-ij board pos dist)
                                         neighbor (inc dist)])

                                  (= neighbor-val \S)
                                  (reduced {:dist (inc dist)
                                            :location neighbor})

                                  (= neighbor-val \.)
                                  (conj queue
                                        [(set-ij board pos dist)
                                         neighbor (inc dist)])

                                  :else queue)))
                            []
                            [[-1 0] [0 -1] [1 0] [0 1]])]
      (cond
        (map? neighbors) (:dist neighbors)
        (seq neighbors) (recur (concat rest-of-queue neighbors))
        :else (recur rest-of-queue)))))

(defn part1
  [file-name]
  (let [lines (-> file-name
                  io/resource
                  io/reader
                  line-seq)]
    (apply *
           (loop [maze (into [] (take-while #(not= % "") lines))
                  more-mazes (rest (drop-while #(not= % "") lines))
                  distances []]
             (doseq [l maze]
               (println l))
             (if (seq maze)
               (let [starts (keep-indexed (fn [i p] (when (= p \@) i))
                                          (nth maze 1))
                     dist (apply + (map #(walk-maze1 maze [% 1])
                                        starts))]
                 (println dist)
                 (recur (take-while #(not= % "") more-mazes)
                        (rest (drop-while #(not= % "") more-mazes))
                        (conj distances dist)))
               distances)))))

(defn from-ends
  [locs ends]
  (apply + (map abs (map - locs ends))))

(defn walk-maze2
  [b starts ends]
  (let [target (apply str (repeat (count starts) "S"))
        start (apply concat starts)
        end (apply concat end)
        candidate-dist nil]
    (loop [positions {(apply concat start) 0
                      (apply concat end) 1000000000}
           [[to-target [[loc dist] & more-locs]] & more-queue :as queue] (sorted-map {(from-ends start end)})]
      (if (= loc end)
        (if (nil? (some #(< (second %) dist) (apply concat vals queue)))
          dist
          (recur (assoc positions loc dist))))
      )))

(defn part2
  [file-name]
  (let [lines (-> file-name
                  io/resource
                  io/reader
                  line-seq)]
    (loop [maze (into [] (take-while #(not= % "") lines))
           more-mazes (rest (drop-while #(not= % "") lines))
           distances []]
      (doseq [l maze]
        (println l))
      (if (seq maze)
        (let [starts (keep-indexed (fn [i p] (when (= p \@) [i 1]))
                                   (nth maze 1))
              ends (keep-indexed (fn [i p] (when (= p \S) [i (- (count maze) 2)]))
                                 (nth maze (- (count maze) 2)))
              ]
          (println starts)
          (println ends)
          )))))

