(ns AOC2026.day11
  (:require [clojure.java.io :as io]
            [clojure.string :as s]))


(defn parsed-value
  [v a]
  (if (= v "acc")
    a
    (Long/parseLong v)))

(defn part1
  [file-name]
  (let [lines (-> file-name
                  io/resource
                  io/reader
                  line-seq)]
    (reduce (fn [acc inst]
              (let [[_ arg1 op1 arg2 op2 arg3 :as parsed] (re-matches #"acc = ([^\s]+) ([^\s]) ([^\s]+)(?: if acc ([^\s]) ([^\s]+))?" inst)
                    check-fn (fn [a]
                               (case op2
                                 nil true
                                 ">" (> a (Long/parseLong arg3))
                                 "<" (< a (Long/parseLong arg3))))]
                (prn parsed)
                (if (check-fn acc)
                  (case op1
                    "+" (+ (parsed-value arg1 acc) (parsed-value arg2 acc))
                    "-" (- (parsed-value arg1 acc) (parsed-value arg2 acc)))
                  acc)))
            2026
            lines)))
