(ns aoc-2026.day-3
  (:require [clojure.java.io :as io]))

(def input
  (->> (io/resource "2026/day3.txt")
       io/reader ;; Note: use `with-open` to properly release the reader
       line-seq
       vec))

(def max-size 141)

(defn is-square? [input x y size]
  (let [x2 (+ x size)
        y2 (+ y size)]
    (and (< x2 max-size) (< y2 max-size)
         (= (-> input (nth x) (nth y)) \#)
         (= (-> input (nth x2) (nth y)) \#)
         (= (-> input (nth x) (nth y2)) \#)
         (= (-> input (nth x2) (nth y2)) \#))))

;; Part 1
(count
  (for [x (range max-size)
        y (range max-size)
        size (range 1 (inc max-size))
        :when (is-square? input x y size)]
    1))
;; => 327

(defn is-rotated-square? [input x0 y0 vx vy] ;; vx vy is in the right-down-ish quadrant
  (let [x1 (+ x0 vx)
        y1 (+ y0 vy)

        x2 (- x0 vy)
        y2 (+ y0 vx)

        x3 (- x1 vy)
        y3 (+ y1 vx)]
    (and (< -1 x1 max-size)
         (< -1 y1 max-size)
         (< -1 x2 max-size)
         (< -1 y2 max-size)
         (< -1 x3 max-size)
         (< -1 y3 max-size)
         (= (-> input (nth x0) (nth y0)) \#)
         (= (-> input (nth x1) (nth y1)) \#)
         (= (-> input (nth x2) (nth y2)) \#)
         (= (-> input (nth x3) (nth y3)) \#))))

;; Part 2
(count
  (for [x (range max-size)
        y (range max-size)
        vx (range 1 max-size) ;; 0 in avoid in order not to count squares twice (I fell for it) and also to avoid the [0 0] vector
        vy (range 0 max-size)
        :when (is-rotated-square? input x y vx vy)]
    1))
;; => 1242
