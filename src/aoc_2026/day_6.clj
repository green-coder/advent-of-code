(ns aoc-2026.day-6
  (:require [clojure.java.io :as io]
            [clojure.set :as set]
            [mate.core :as m]))

(def input
  (->> (io/resource "2026/day6.txt")
       io/reader ;; Note: use `with-open` to properly release the reader
       line-seq
       (mapv (fn [line]
               (let [[k & vs] (->> line
                                   (re-seq #"\d+")
                                   (map parse-long))]
                 [k (vec vs)])))
       (into {})))

;; Part 1
(let [edges (->> input
                 (mapcat (fn [[k vs]]
                           (for [v vs
                                 edge [[k v] [v k]]]
                             edge)))
                 (m/group-by first second))]
  (loop [edges edges]
    (let [outter-edges (->> edges
                            (keep (fn [[k vs]]
                                    (when (< (count vs) 4)
                                      k)))
                            set)
          inner-edges (->> edges
                           (keep (fn [[k vs]]
                                   (when (not (contains? outter-edges k))
                                     [k (->> vs (filterv (complement outter-edges)))]))))]
      (if (<= (count inner-edges) 2)
        (ffirst inner-edges)
        (recur inner-edges)))))
;; => 1538



;; Part 2
(def pos->id
  (let [all-edges (->> input
                       (mapcat (fn [[k vs]]
                                 (for [v vs
                                       edge [[k v] [v k]]]
                                   edge)))
                       (m/group-by first second conj #{}))
        size (int (Math/sqrt (count all-edges)))]
    (loop [pos->id {}
           pos-left (set (for [x (range size)
                               y (range size)]
                           [x y]))
           ids-left (set (keys all-edges))]
      ;; My idea:
      ;; Pick one of the top-left-most position.
      ;; Find one id that could fit there, compatible with existing pos->id.
      ;; Assign the position to the id, and iterate.
      (if (empty? ids-left)
        pos->id
        (let [[x y :as pos] (->> pos-left
                                 (sort-by (fn [[x y]] (+ x y)) <)
                                 first)
              assigned-neighbor-ids (->> [[(dec x) y]
                                          [(inc x) y]
                                          [x (dec y)]
                                          [x (inc y)]]
                                         (keep pos->id)
                                         set)
              expected-neighbor-count (cond-> 0
                                              (> x 0) inc
                                              (< x (dec size)) inc
                                              (> y 0) inc
                                              (< y (dec size)) inc)
              id (->> ids-left
                      (filter (fn [id]
                                (let [neighbors (-> id all-edges)]
                                  (and (= (count neighbors) expected-neighbor-count)
                                       (set/subset? assigned-neighbor-ids neighbors)))))
                      first)]
          (recur (assoc pos->id pos id)
                 (disj pos-left pos)
                 (disj ids-left id)))))))


;; Last part solved by hand via the REPL
(->> pos->id
     (filterv (fn [[pos id]]
                (contains? #{1 2 3 2026} id)))
     (mapv (fn [[pos id]] [id pos])))
;; => [[2026 [17 28]] [2 [31 7]] [1 [13 36]] [3 [4 31]]]

{1    [13 36]   ;; 47,30
 2    [31 7]    ;; 29,59
 3    [4 31]    ;; 56,35
 2026 [17 28]}  ;; ?, ?

{1    [(- 41 13) (- 41 36)]   ;; 47,30
 2    [(- 41 31) (- 41 7)]    ;; 29,59
 3    [(- 41 4)  (- 41 31)]   ;; 56,35
 2026 [(- 41 17) (- 41 28)]}  ;; ?, ?

(-> {1 [28 5]      ;; 47,30
     2 [10 34]     ;; 29,59
     3 [37 10]     ;; 56,35
     2026 [24 13]}
    (update-vals (fn [[x y]]
                   [(+ x (- 47 28))
                    (+ y (- 30 5))])))
;; => {1 [47 30], 2 [29 59], 3 [56 35], 2026 [43 38]}

;; Solution: "43,38"
