(ns AOC2026.day08
  (:require [clojure.java.io :as io]
            [clojure.string :as s]))

(def input "Seed: jshtfdmc
Password start: 1345
Password length: 16")

(def seed "jshtfdmc")

(defn password-gen
  [seed start pass-len]
  (loop [ppass seed
         n 1]
    (if (> (count ppass) (+ start pass-len))
      (apply str (into [] (comp (drop (dec start))
                                (take pass-len))
                       ppass))
      (let [next-block (->> ppass
                            (drop (dec n))
                            (take n)
                            reverse)]
        (recur (concat ppass next-block)
               (inc n))))
    ))

(defn part1
  []
  (password-gen "jshtfdmc" 1345 16))

;; 0  (0) -  0
;; 1  (1) -  2  1
;; 3  (2) -  4  3  2
;; 6  (3) -  6  5  4  3
;; 10 (4) -  8  7  6  5  4
;; 15 (5) - 10  9  8  7  6  5
;; 21 (6) - 12 11 10  9  8  7  6
;; 28 (7) - 14 13 12 11 10  9  8  7
;; tn = ((2n + 1)^2 - 1) / 8
(defn triangle [n]
  (long (/ (- (* (+ (* n 2) 1) (+ (* n 2) 1)) 1) 8)))

(defn inverse-triangle [t]
  (long (/ (- (Math/sqrt (+ (* t 8) 1)) 1) 2)))

(defn triangle-mod
  [c n]
  (let [k (inverse-triangle n)
        t (triangle k)
        r (- (+ t k k) n)]
    (cond (>= r c) (triangle-mod c (- r c))
          :else r)))

(defn part2
  [seed start n]
  (let [start (dec start) ; 0 based
        c (count seed)]
    (apply str
           (map (partial nth seed)
                (map (fn [i]
                       (if (< i c) i (triangle-mod c (- i c))))
                     (range start
                            (+ start n)))))))

#_(do
    ["abcdeacbedccaedebcaecdebcaaccdebcdeaccdebbedeaccdeacbedeaccdceacbedeacc"
     (password-gen "abcde" 1 71)
     (str "abcde" (part2 "abcde" 1 71))]
    )
