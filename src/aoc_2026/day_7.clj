(ns aoc-2026.day-7
  (:require [clojure.java.io :as io])

  ;; Disclaimer: Claude helped me finding the right library (in Java -_-") for solving the equation M x A = B,
  ;; as many other Clojure libs did not like that M contained more (useless) unknowns than equations.
  ;; Claude wrote the part which calls the matrix solver, everything else is from me.
  ;; Is that cheating? I don't know. I was really fed up with trying by hand the many other libs,
  ;; it was not fun to do so, so I gave up on this part.
  (:import [org.apache.commons.math3.linear Array2DRowRealMatrix
                                            ArrayRealVector
                                            SingularValueDecomposition]))

(def input
  (->> (io/resource "2026/day7.txt")
       io/reader ;; Note: use `with-open` to properly release the reader
       line-seq
       (keep (fn [line]
               (if-some [[_ a x y] (re-matches #"([A-Z]+) is at ([-+]?\d+),([-+]?\d+)" line)]
                 [:at a (parse-long x) (parse-long y)]
                 (if-some [[_ a x y b] (re-matches #"([A-Z]+) is ([-+]?\d+),([-+]?\d+) from ([A-Z]+)" line)]
                   [:from a (parse-long x) (parse-long y) b]
                   (if-some [[_ a b c] (re-matches #"([A-Z]+) is between ([A-Z]+) and ([A-Z]+)" line)]
                     [:between a b c]
                     nil)))))
       set))

;; Part 1
;; The code was only good enough for part 1, I got rid of it while trying to implement it correctly for part 2.
;; => "19959,11185"

;; Part 2
(defn solve [input location]
  (let [location->instruction-index (->> input
                                         (mapcat identity)
                                         (filter string?)
                                         set
                                         sort
                                         (map-indexed (fn [index location]
                                                        [location index]))
                                         (into {}))
        width (count location->instruction-index) ;; => 920
        height (count input) ;; => 811
        zero-line (vec (repeat width 0))
        coefficients (->> input
                          (mapv (fn [[type :as instruction]]
                                  (case type
                                    :at (let [[_ a x y] instruction]
                                          [(-> zero-line
                                               (assoc (location->instruction-index a) 1))
                                           [x y]])
                                    :from (let [[_ a x y b] instruction]
                                            [(-> zero-line
                                                 (assoc (location->instruction-index a) 1)
                                                 (assoc (location->instruction-index b) -1))
                                             [x y]])
                                    :between (let [[_ a b c] instruction]
                                               [(-> zero-line
                                                    (assoc (location->instruction-index a) 2)
                                                    (assoc (location->instruction-index b) -1)
                                                    (assoc (location->instruction-index c) -1))
                                                [0 0]])))))
        matrix      (->> coefficients (mapv (fn [[coefs [x y]]] coefs)))
        x-constants (->> coefficients (mapv (fn [[coefs [x y]]] x)))
        y-constants (->> coefficients (mapv (fn [[coefs [x y]]] y)))

        ;; The stuffs below this line was written by Claude. Everything else is from me, thinking alone.
        solver      (-> (Array2DRowRealMatrix. ^"[[D" (into-array (map double-array matrix)))
                        SingularValueDecomposition.
                        .getSolver)
        solve-for   (fn [constants]
                      (-> (.solve solver (ArrayRealVector. (double-array constants)))
                          (.getEntry (location->instruction-index location))
                          Math/round))]
    (str (solve-for x-constants) "," (solve-for y-constants))))

(solve input "SHOVEL")
;; => "19959,11185"

(solve input "X")
;; => "17537,13787"
