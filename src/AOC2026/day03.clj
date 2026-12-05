(ns AOC2026.day03
  (:require [clojure.string :as s]
            [clojure.java.io :as io]))

(defn part1
  [file-name]
  (let [ls (-> file-name
               io/resource
               io/reader
               line-seq)
        a (mapv #(into [] (seq %)) ls)]
    (apply + (for [i (range (count a))
                   j (range (count (nth a i)))
                   size (range 1 (inc (min i j)))]
               (if (and (= \# (nth (nth a i) j))
                        (= \# (nth (nth a i) (- j size)))
                        (= \# (nth (nth a (- i size)) j))
                        (= \# (nth (nth a (- i size)) (- j size))))
                 1
                 0)))))

(defn part2
  [file-name]
  (let [ls (-> file-name
               io/resource
               io/reader
               line-seq)
        a (mapv #(into [] (seq %)) ls)]
    (apply + (for [i (range (count a))
                   j (range (count (nth a i)))
                   size (range 1 (inc (min i j)))
                   rotation (range size)]
               (if (and (= \# (nth (nth a i) (- j rotation)))
                        (= \# (nth (nth a (- i rotation)) (- j size)))
                        (= \# (nth (nth a (+ (- i size) rotation)) j))
                        (= \# (nth (nth a (- i size)) (+ (- j size) rotation))))
                 1
                 0)))))
