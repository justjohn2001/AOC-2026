(ns AOC2026.day05
  (:require [clojure.java.io :as io]
            [clojure.string :as s]))

(defn a
  [a]
  (fn [d]
    (-> d
        (* 10)
        (+ a))))

(defn a->b
  [a b]
  (fn [d]
    (Integer/parseInt (s/replace (str d) (re-pattern (str a)) (str b)))))

(defn mult-a
  [a]
  (fn [d]
    (* d a)))

(defn div-a
  [a]
  (fn [d]
    (int (/ d a))))

(defn bksp
  []
  (fn [d]
    (int (/ d 10))))

(defn oct
  []
  (fn [d]
    (Integer/parseInt (format "%o" d))))

(def cmds ["[0->9]" "[oct]" "[1->9]" "[*6]" "[7]" "[bksp]" "[5]" "[*9]" "[/2]"])
#_(def cmds ["[9]" "[*9]" "[/2]" "[1->9]" "[oct]" "[bksp]"])
#_(def cmds ["[9]" "[9->1]"])

(def parser #"\[(oct|bksp|(\d)|(\*)(\d)|(/)(\d)|(\d)(->)(\d))\]")

(def parsed-cmds
  (reduce (fn [cmds cmd]
            (let [[_ direct-cmd d times times-d div div-d map-a map-> map-b] (re-matches parser cmd)]
              (cond
                (some? d) (conj cmds (a (Integer/parseInt d)))
                (some? times) (conj cmds (mult-a (Integer/parseInt times-d)))
                (some? div) (conj cmds (div-a (Integer/parseInt div-d)))
                (some? map->) (conj cmds (a->b (Integer/parseInt map-a) (Integer/parseInt map-b)))
                (= "oct" direct-cmd) (conj cmds (oct))
                (= "bksp" direct-cmd) (conj cmds (bksp)))))
          []
          cmds))

(defn part1
  []
  (apply + (into #{}
                 (for [cmd-a parsed-cmds
                       cmd-b parsed-cmds
                       cmd-c parsed-cmds]
                   (let [r (-> 0
                               cmd-a
                               cmd-b
                               cmd-c)]
                     r)))))

(defn part2-recurse
  [s [n & queue]]
  (let [next-level (reduce (fn [s c]
                             (let [v (c n)
                                   v' (if (< v 10000) v n)]
                               (conj s v')))
                           []
                           parsed-cmds)
        new-s (conj s n)
        new-queue (reduce conj queue (filter (complement new-s) next-level))]
    (if (seq new-queue)
      (recur new-s new-queue)
      new-s)))

(defn part2
  []
  (reduce + 0 (part2-recurse #{} [0])))
