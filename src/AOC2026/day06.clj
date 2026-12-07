(ns AOC2026.day06
  (:require [clojure.java.io :as io]
            [clojure.set :as set]
            [clojure.string :as s]))


(defn part1
  [file-name]
  (let [ls (-> file-name
               io/resource
               io/reader
               line-seq)
        m (reduce (fn [m line]
                    (let [[start dests] (s/split line #"-")]
                      (reduce (fn [m' d]
                                (-> m'
                                    (update start (fnil conj []) d)
                                    (update d (fnil conj []) start)))
                              m
                              (s/split dests #","))))
                  {}
                  ls)]
    (loop [[starting-corner neighbors :as light] (first (filter #(= 2 (-> % second count)) m))
           i (dec (/ (Math/sqrt (count m)) 2))
           diag (list light)]
      (if (pos? i)
        (let [new-neighbors (mapv (fn [v] (into #{}
                                                (filterv (partial not= starting-corner)
                                                         (get m v))))
                                  neighbors)
              next-corner (first (apply set/intersection
                                        new-neighbors))
              next-neighbors (filterv (complement (set neighbors))
                                      (get m next-corner))]
          (recur [next-corner
                  next-neighbors]
                 (dec i)
                 (conj diag [next-corner (get m next-corner)])))
        starting-corner))
    ))

(defn assign-diag
  [m [corner {:keys [neighbors]} :as light] coords]
  (let [filtered-neighbors (filter (fn [n] (let [c (get-in m [n :pos] [10000 10000])]
                                             (every? true?
                                                     (map (fn [a b] (>= a b))
                                                          c coords))))
                                   neighbors)]
    (if (>= (count filtered-neighbors) 2)
      (let [new-neighbors (mapv (fn [v] (into #{}
                                              (filter #(not= corner %)
                                                      (get-in m [v :neighbors]))))
                                filtered-neighbors)
            next-corner (first (apply set/intersection
                                      new-neighbors))
            next-neighbors (filterv (complement (set neighbors))
                                    (get-in m [next-corner :neighbors]))]
        (recur (update m corner assoc :pos coords)
               [next-corner
                {:neighbors next-neighbors}]
               (mapv inc coords)))
      (update m corner assoc :pos coords))))

(comment "
4--9--2--10
|  |  |  |
1--6--5--11
|  |  |  |
3--8--7--12
|  |  |  |
16-15-14-13

10-2--9--4
|  |  |  |
11-5--6--1
|  |  |  |
12-7--8--3
|  |  |  |
13-14-15-16
")

(defn part2
  [file-name]
  (let [ls (-> file-name
               io/resource
               io/reader
               line-seq)
        m (reduce (fn [m line]
                    (let [[start dests] (s/split line #"-")]
                      (reduce (fn [m' d]
                                (-> m'
                                    (update-in [start :neighbors] (fnil conj []) d)
                                    (update-in [d :neighbors] (fnil conj []) start)))
                              m
                              (s/split dests #","))))
                  (sorted-map)
                  ls)]
    (for [starting-corner (filter #(= 2 (-> % second :neighbors count)) m)]
      (let [[neighbor-1 neighbor-2] (map #(vector % (get m %)) (:neighbors (second starting-corner)))]
        (for [[right-neighbor down-neighbor] [[neighbor-1 neighbor-2] [neighbor-2 neighbor-1]]]
          (let [m-diag-done (assign-diag m starting-corner [0 0])
                m-upper-done (loop [m m-diag-done
                                    start right-neighbor
                                    coord [0 1]]
                               (let [new-m (assign-diag m start coord)
                                     new-start (filter #(nil? (get-in new-m [% :pos]))
                                                       (-> start second :neighbors))]
                                 (if (seq new-start)
                                   (recur new-m [(first new-start) (get new-m (first new-start))] [0 (-> coord second inc)])
                                   new-m)))
                m-lower-done (loop [m m-upper-done
                                    start down-neighbor
                                    coord [1 0]]
                               (let [new-m (assign-diag m start coord)
                                     new-start (filter #(nil? (get-in new-m [% :pos]))
                                                       (-> start second :neighbors))]
                                 (if (seq new-start)
                                   (recur new-m [(first new-start) (get new-m (first new-start))] [(-> coord first inc) 0])
                                   new-m)))]
            (select-keys m-lower-done ["1" "2" "3" "2026"])))))
    )
  )
