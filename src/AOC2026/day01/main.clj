(ns AOC2026.day01
  (:require [clojure.java.io :as io]))

(defn part1
  [file]
  (let [r (clojure.java.io/reader (io/resource file))
        lines (line-seq r)]
    (->> lines
         (reduce (fn [m l]
                   (update m (Integer/parseInt l) (fnil inc 0)))
                 {})
         (sort-by (comp - second))
         (take 3)
         keys
         (apply *))))

(defn part2
  [file]
  (let [r (clojure.java.io/reader (io/resource file))
        lines (line-seq r)]
    (->> lines
         (reduce (fn [m l]
                   (update m (Integer/parseInt l) (fnil inc 0)))
                 {})
         (sort-by second)
         (take 3)
         keys
         (apply *))))
