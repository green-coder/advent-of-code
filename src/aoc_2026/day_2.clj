(ns aoc-2026.day-2
  (:require [clojure.java.io :as io]))

(def color->index
  (into {}
        (map-indexed (fn [index letter]
                       [letter index]))
        "roygbv"))

(def input
  (->> (io/resource "2026/day2.txt")
       io/reader ;; Note: use `with-open` to properly release the reader
       line-seq
       first
       (mapv color->index)))

(defn get-distance [current-index target-index]
  (-> (- target-index (inc current-index))
      (mod 6)
      inc))

;; Part 1
(reduce (fn [current-index target-index]
          (+ current-index (get-distance current-index target-index)))
        0
        input)
;; => 3546

;; Part 2
(reduce (fn [current-index target-index]
          (+ current-index (get-distance current-index target-index)))
        0
        (sort-by (partial get-distance 0) > input))
;; => 5761

;; Part 2, slightly optimized version
(- (* (count input) 6)
   (- 6
      (->> (distinct input)
           (sort-by (partial get-distance 0) <)
           first)))
;; => 5761
