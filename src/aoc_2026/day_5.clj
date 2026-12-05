(ns aoc-2026.day-5
  (:require [clojure.string :as str]))

(defn num-append [n x]
  (if (zero? x)
    n
    (parse-long (str x n))))

(defn num-mul [n x]
  (* x n))

(defn num-div  [n x]
  (quot x n))

(defn num-replace [a-char b-char x]
  (-> (str x)
      (str/replace a-char b-char)
      parse-long))

(defn num-octal [x]
  (-> (format "%o" x)
      parse-long))

(defn num-backspace [x]
  (let [s (str x)]
    (if (<= (count s) 1)
      0
      (-> s
          (subs 0 (dec (count s)))
          parse-long))))

;; [5] [*6] [1->9] [oct] [/3] [3] [*7] [bksp] [0->9]
(def input
  [(partial num-append 5)
   (partial num-mul 6)
   (partial num-replace \1 \9)
   (partial num-octal)
   (partial num-div 3)
   (partial num-append 3)
   (partial num-mul 7)
   (partial num-backspace)
   (partial num-replace \0 \9)])

;; I ran into many small button function bugs and had to debug with the test data.
;; Note for self: sleep earlier.
;;; [9] [*9] [/2] [1->9] [oct] [bksp]
;(def input-test
;  [(partial num-append 9)
;   (partial num-mul 9)
;   (partial num-div 2)
;   (partial num-replace \1 \9)
;   (partial num-octal)
;   (partial num-backspace)])

;; Part 1
(defn solve1 [input]
  (reduce (fn [s _]
            (into s
                  (for [x s
                        f input]
                    (f x))))
          #{0}
          (range 3)))

(apply +
  (solve1 input))
;; => 19411

;; Part 2
(defn step2 [input s]
  (into s
        (for [x s
              f input]
          (let [y (f x)]
            (if (> (count (str y)) 4)
              x
              y)))))

(defn solve2 [input]
  (loop [s #{0}]
    (let [s-next (step2 input s)]
      (if (= s-next s)
        s
        (recur s-next)))))

(apply +
  (solve2 input))
;; => 40602650
