(ns AOC2026.day10
  (:require [clojure.java.io :as io]
            [clojure.string :as s]))

(defn a*
  [maze loc dest]
  )

(defn part1
  [file-name]
  (let [lines (-> file-name
                  io/resource
                  io/reader
                  line-seq)
        maze1 (take-while #(not= (s/trim %) "") lines)
        maze2 (take-while #(not= (s/trim %) "") lines)
        maze3 (take-while #(not= (s/trim %) "") lines)
        maze4 (take-while #(not= (s/trim %) "") lines)
        maze5 (take-while #(not= (s/trim %) "") lines)
        ]
    (doseq [l maze1]
      (println l))))
