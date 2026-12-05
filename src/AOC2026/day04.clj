(ns AOC2026.day04
  (:require [clojure.string :as s]
            [clojure.java.io :as io]))

(def instructions (seq "roygbv"))

(defn =or?
  ([a]
   (first
    (reduce (fn [[success? found-c :as r] c]
              (cond
                (= c \?) r
                (nil? found-c) [true c]
                (= c found-c) r
                :else (reduced [false])))
            [true nil]
            a))))

(defn process1
  [s]
  (let [s-length (count s)
        chars (into #{} (seq s))
        min-size (count (disj chars \?))]
    (if (<= min-size 1)
      1
      (loop [k min-size]
        (let [subseqs (partition k (concat s (repeat (mod (- k (mod s-length k)) k) \?)))]
          (if (every? =or? (apply map vector subseqs))
            (-> subseqs
                first
                count)
            (recur (inc k))))))))

(defn part1
  [file-name]
  (let [ls (-> file-name
               io/resource
               io/reader
               line-seq)]
    (apply + (map process1 ls))))

(defn part2
  [file-name]
  (let [ls (-> file-name
               io/resource
               io/reader
               line-seq)]
    (process1 (apply str ls))))
