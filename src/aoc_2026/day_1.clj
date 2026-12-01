(ns aoc-2026.day-1
  (:require [clojure.java.io :as io]))

(def input
  (->> (io/resource "2026/day1.txt")
       io/reader ;; Note: use `with-open` to properly release the reader
       line-seq
       (mapv parse-long)))

;; Part 1
(->> input
     (frequencies)
     (sort-by second >)
     (take 3)
     (mapv first)
     (apply *))
;; => 485695285

;; Part 2
(->> input
     (frequencies)
     (sort-by second <)
     (take 3)
     (mapv first)
     (apply *))
;; => 104035328
