(ns AOC2026.day02
  (:require [clojure.string :as s]
            [clojure.java.io :as io]))

(def positions
  {\r 0
   \o 1
   \y 2
   \g 3
   \b 4
   \v 5})

(def w (cycle (seq "roygbv")))

(defn part1
  [s]
  (loop [[c & more-c :as inst] (seq s)
         [waypoint & more-w :as waypoints] (rest w)
         steps 0]
    (cond
      (nil? c) steps
      (= c waypoint) (recur more-c more-w (inc steps))
      :else (recur inst more-w (inc steps)))))

(defn part2
  "Every waypoint in the set contributes 6, except the first one after a transition
   when ordered in the reverse of the sequence.
   The transitions contributes the - 5. However if a waypoint is never transitioned to
   or past, then it doesn't contribute to the -5, so the +offset"
  [s]
  (let [freq (frequencies (seq s))
        offset (->> (keys freq)
                    (remove #(= \r %)) ; start on \r, so if it is missing you still transition past it
                    (sort-by positions)
                    first              ; the lowest position waypoint
                    positions          ; get its position
                    dec                ; The number missing is one less than the position
                    )]
    (+ (- (* 6
             (count s))
          5)
       offset)
    ))
