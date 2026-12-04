(ns aoc-2026.day-4
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [mate.core :as m]))

(def input
  (->> (io/resource "2026/day4.txt")
       io/reader ;; Note: use `with-open` to properly release the reader
       line-seq
       vec))

;; Part 1
(defn solve [barcode]
  (loop [n 1]
    (if (->> (m/seq-indexed barcode)
             (m/group-by (comp (fn [x] (mod x n)) first)
                         second
                         conj
                         #{})
             vals
             (every? (fn [x] (<= (count (disj x \?)) 1))))
      n
      (recur (inc n)))))

(->> input
     (mapv solve)
     (apply +))
;; => 8019

;; Part 2
(->> input
     (str/join)
     solve)
;; => 1561