(ns AOC2026.day07
  (:require [clojure.java.io :as io]
            [clojure.string :as s]))

(def parser-re #"(\w+) is (?:(?:at ([\d]+),([\d]+))|(?:([-+\d]+),([-+\d]+) from (\w+))|(?:between (\w+) and (\w+)))")

(defn at-fn
  [x y])

(defn parser
  [m s]
  (let [[loc inst] (s/split s #" is ")
        inst-details (re-matcher parser-re inst)]))

#_(defn loc-walk
    [loc-map last-loc p]
    (prn "at" p (get loc-map p))
    (let [{:keys [from at between alt-from]} (get loc-map p)
          new-loc (cond
                    at (:xy at)

                    between (let [new-locs (map (partial loc-walk loc-map p)
                                                (:locs between))]
                              (when (every? some? new-locs)
                                (mapv #(/ % 2) (apply map + new-locs))))

                    (and from (or (nil? last-loc) (not= last-loc (:loc from))))
                    (when-let [new-loc (loc-walk loc-map p (:loc from))]
                      (mapv + (:xy from) new-loc))

                    (seq (filter #(not= last-loc (get % :loc)) alt-from))
                    (reduce (fn [l {:keys [loc xy] :as candidate}]
                              (when-let [pos (loc-walk loc-map p loc)]
                                (reduced (mapv + loc pos))))
                            nil
                            (filter #(not= last-loc (get % :loc)) alt-from)))]
      (prn p new-loc)
      new-loc))

(defn loc-walk
  [loc-map last-loc p]
  (prn "at" p (get loc-map p))
  (reduce (fn [_ [type details]]
            (case type
              :at (reduced (:xy details))
              :from (when (not= last-loc (:loc details))
                      (when-let [pos (loc-walk loc-map p (:loc details))]
                        (reduced (mapv + pos (:xy details)))))
              :between (let [[a b] (:locs details)
                             a-pos (loc-walk loc-map p a)
                             b-pos (when a-pos (loc-walk loc-map p b))]
                         (when (and a-pos b-pos)
                           (reduced (mapv #(/ % 2) (map + a-pos b-pos)))))
              :alt-between (let [[a b] (:locs details)]
                             (if (and (not= a last-loc) (not= b last-loc))
                               (let [a-pos (loc-walk loc-map p a)
                                     b-pos (when a-pos (loc-walk loc-map p b))]
                                 (when (and a-pos b-pos)
                                   (reduced (mapv - (map + a-pos a-pos) b-pos))))))))
          nil
          (get loc-map p)))

(defn read-input
  [file-name]
  (let [lines (-> file-name
                  io/resource
                  io/reader
                  line-seq)]
    (reduce (fn [m line]
              (let [[_ loc at-x at-y from-x from-y from-loc between-a between-b] (re-matches parser-re line)]
                (cond
                  (and at-x at-y)
                  (update m
                          loc
                          (fnil conj [])
                          [:at
                           {:xy [(Integer/parseInt at-x) (Integer/parseInt at-y)]}])

                  (and from-x from-y from-loc)
                  (do (-> m
                          (update loc
                                  (fnil conj [])
                                  [:from
                                   {:loc from-loc
                                    :xy [(Integer/parseInt from-x) (Integer/parseInt from-y)]}])
                          (update from-loc
                                  (fnil conj [])
                                  [:from
                                   {:loc loc
                                    :xy [(- (Integer/parseInt from-x))
                                         (- (Integer/parseInt from-y))]}])))

                  (and between-a between-b)
                  (do (-> m
                          (update loc (fnil conj []) [:between {:locs [between-a between-b]}])
                          (update between-a
                                  (fnil conj [])
                                  [:alt-between
                                   {:locs [loc between-b]}])
                          (update between-b
                                  (fnil conj [])
                                  [:alt-between
                                   {:locs [loc between-a]}]))))))
            (sorted-map)
            lines)))

(defn step1
  [file-name]
  (loc-walk (read-input file-name) nil "SHOVEL"))

(defn build-paths
  [loc-map target]
  (loop [[[loc inst :as l] & more-locs] (into [] loc-map)
         ats {}
         i 0
         k 0]
    (when (zero? (mod k 1000))
      (prn k i loc  (count more-locs) (count ats))  inst)
    (if-let [location (get ats target)]
      location
      (if (and loc (< i (+ 2000 (count loc-map))))
        (if-let [new-loc (reduce (fn [_ [inst-type {:keys [loc locs xy] :as inst-details}]]
                                   (case inst-type
                                     :at (reduced xy)
                                     :from (when (contains? ats loc)
                                             (reduced (mapv + xy (get ats loc))))
                                     :between (let [[a b] locs]
                                                (when (and (contains? ats a) (contains? ats b))
                                                  (reduced (mapv #(/ % 2) (map + (ats a) (ats b))))))
                                     :alt-between (let [[a b] locs]
                                                    (when (and (contains? ats a) (contains? ats b))
                                                      (reduced (mapv - (map + (ats a) (ats a))
                                                                     (ats b)))))))
                                 nil
                                 inst)]
          (recur (into [] more-locs) (assoc ats loc new-loc) 0 (inc k))
          (recur (conj (into [] more-locs) l) ats (inc i) (inc k))
          )
        ats))
    )
  )


;; I think this needs to be solved symbolically first
;; in order to eliminate some loops that prevent the

;; I think this needs to be solved symbolically first
;; in order to eliminate some loops that prevent the
;; graph walking solution. I expect they have factors
;; that sum to 0 from different paths. Moving on to
;; Day 8 and may come back.
(defn step2
  [file-name]
  (build-paths (read-input file-name) "X"))

