(ns aoc-2026.day-11
  (:require [clojure.java.io :as io]))

(def input
  (->> (io/resource "2026/day11.txt")
       io/reader ;; Note: use `with-open` to properly release the reader
       line-seq
       (keep (fn [line]
               (if-some [[_ a _ sign b] (re-matches #"acc = acc \+ ([-+]?\d+)( if acc (<|>)? ([-+]?\d+))?" line)]
                 [:add (parse-long a) (some-> sign keyword) (some-> b parse-long)]
                 (if-some [[_ a _ sign b] (re-matches #"acc = ([-+]?\d+) - acc( if acc (<|>)? ([-+]?\d+))?" line)]
                   [:sub (parse-long a) (some-> sign keyword) (some-> b parse-long)]
                   nil))))
       vec))


;; Part 1
(reduce (fn [acc [type a sign b :as inst]]
          (case type
            :add
            (cond-> acc
              (cond
                (= sign :>) (> acc b)
                (= sign :<) (< acc b)
                :else true)
              (+ a))
            :sub
            (cond-> acc
              (cond
                (= sign :>) (> acc b)
                (= sign :<) (< acc b)
                :else true)
              (-> -
                  (+ a)))))
        2026
        input)
;; => 5083369

;; Part 2
(defn reverse-add [result a sign b]
  ;result = acc + a
  ;acc = result - a
  (let [acc (- result a)]
    (->> (cond
           (= sign :>) [(when (> acc b) acc)
                        (when-not (> result b) result)]
           (= sign :<) [(when (< acc b) acc)
                        (when-not (< result b) result)]
           :else [acc])
         (filterv some?))))

(defn reverse-sub [result a sign b]
  ;result = a - acc
  ;acc = a - result
  (let [acc (- a result)]
    (->> (cond
           (= sign :>) [(when (> acc b) acc)
                        (when-not (> result b) result)]
           (= sign :<) [(when (< acc b) acc)
                        (when-not (< result b) result)]
           :else [acc])
         (filterv some?))))

;; RIP Part 2, this is too much to compute.
#_
(-> (reduce (fn [results [type a sign b :as inst]]
              (prn [:results results])
              (set
                (case type
                  :add (for [result results
                             acc (reverse-add result a sign b)]
                         acc)
                  :sub (for [result results
                             acc (reverse-sub result a sign b)]
                         acc))))
            #{2026}
            (reverse input))
    count)

;; Part 3
(defn range+ [[min0 max0] [min1 max1]]
  [(+ min0 min1)
   (+ max0 max1)])
#_ (range+ [10 20] [5 8])

(defn range- [[min0 max0] [min1 max1]]
  [(- min0 max1)
   (- max0 min1)])
#_ (range- [10 20] [5 8])

(defn range> [[min0 max0] b]
  (when (< b max0)
    [(max (inc b) min0) max0]))

;(range> [10 20] 5)  ;; [10 20]
;(range> [10 20] 15) ;; [16 20]
;(range> [10 20] 19) ;; nil
;(range> [10 20] 20) ;; nil
;(range> [10 20] 25) ;; nil

(defn range< [[min0 max0] b]
  (when (> b min0)
    [min0 (min (dec b) max0)]))

;(range< [10 20] 5)  ;; nil
;(range< [10 20] 10) ;; nil
;(range< [10 20] 11) ;; [10 10]
;(range< [10 20] 20) ;; nil
;(range< [10 20] 21) ;; nil
;(range< [10 20] 22) ;; nil

(defn reverse-add-range [result-range a sign b]
  ;result = acc + a
  ;acc = result - a
  (let [acc-range (range- result-range [a a])]
    (->> (cond
           (= sign :>) [(range> acc-range b)
                        (range< result-range (inc b))]
           (= sign :<) [(range< acc-range b)
                        (range> result-range (dec b))]
           :else [acc-range])
         (filterv some?))))

(defn reverse-sub-range [result-range a sign b]
  ;result = a - acc
  ;acc = a - result
  (let [acc-range (range- [a a] result-range)]
    (->> (cond
           (= sign :>) [(range> acc-range b)
                        (range< result-range (inc b))]
           (= sign :<) [(range< acc-range b)
                        (range> result-range (dec b))]
           :else [acc-range])
         (filterv some?))))

(defn merge-2-ranges [[min0 max0 :as r0] [min1 max1 :as r1]]
  (if (<= min1 (inc max0))
    [[min0 max1]]
    [r0 r1]))
;(merge-2-ranges [1 10] [5 15])
;(merge-2-ranges [1 10] [20 30])

(defn merge-ranges [ranges]
  (loop [result #{}
         ranges (->> ranges
                     (sort-by first))]
    (let [[[min0 max0 :as r0] [min1 max1 :as r1] & rs] ranges]
      (if (nil? r1)
        (conj result r0)
        (if (<= min1 (inc max0))
          (recur result
                 (cons [min0 max1] rs))
          (recur (conj result r0)
                 (cons r1 rs)))))))

;(merge-ranges #{[1 10] [5 15] [20 30]}) ;; #{[1 15] [20 30]}

(-> (reduce (fn [result-ranges [type a sign b :as inst]]
              (merge-ranges
                (case type
                  :add (for [result-range result-ranges
                             acc-range (reverse-add-range result-range a sign b)]
                         acc-range)
                  :sub (for [result-range result-ranges
                             acc-range (reverse-sub-range result-range a sign b)]
                         acc-range))))
            #{[2026 2026]}
            (reverse input))
    (->> (mapv (fn [[min0 max0]]
                 (inc (- max0 min0))))
         (apply +)))
;; => 175503000579814
