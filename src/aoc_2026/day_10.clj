(ns aoc-2026.day-10
  (:require [clojure.java.io :as io]
            [clojure.set :as set]
            [clojure.string :as str]
            [clojure.data.priority-map :as p]
            [mate.core :as m]))

(def input
  (->> (io/resource "2026/day10.txt")
       io/reader ;; Note: use `with-open` to properly release the reader
       line-seq
       (partition-by str/blank?)
       (remove #{[""]})
       (mapv (fn [region] (vec region)))))

(defn neighbor-positions [[x y]]
  [[(dec x) y]
   [(inc x) y]
   [x (inc y)]
   [x (dec y)]])

(defn pos->distance-to-shelter [shelter-pos pos->char]
  (loop [walkable-positions (-> pos->char
                                (->> (keep (fn [[pos c]]
                                             (when (contains? #{\. \@ \S} c)
                                               pos))))
                                set
                                (disj shelter-pos))
         distance 1
         visiting-positions #{shelter-pos}
         result {shelter-pos 0}]
    (let [next-positions (set
                           (for [visiting-position visiting-positions
                                 pos (neighbor-positions visiting-position)
                                 :when (contains? walkable-positions pos)]
                             pos))]
      (if (empty? next-positions)
        result
        (recur (set/difference walkable-positions next-positions)
               (inc distance)
               next-positions
               (into result
                     (map (fn [pos] [pos distance]))
                     next-positions))))))

;; Part 1
(defn solve1-region [region]
  (let [height (count region)
        width (apply max (mapv count region))
        pos->char (into {}
                        (for [x (range width)
                              y (range height)]
                          [[x y] (-> region (get y) (get x))]))
        {shelters \S
         robots \@} (->> pos->char
                         (m/group-by second first))
        shelter->pos->distance (into {}
                                     (for [shelter shelters]
                                       [shelter (pos->distance-to-shelter shelter pos->char)]))
        robot->shelter->distance (into {}
                                       (for [robot-pos robots]
                                         [robot-pos
                                          (into {}
                                                (for [shelter-pos shelters]
                                                  [shelter-pos (-> shelter->pos->distance (get shelter-pos) (get robot-pos))]))]))]
    robot->shelter->distance))

(->> (for [region input]
       (-> (solve1-region region)
           vals
           (->> (map (fn [x]
                       (->> (vals x)
                            (remove nil?)
                            (apply min))))) ;; <-- This was a "I feel lucky" attempt. All the robots are actually on their own separate maze.
           (->> (apply +))))
     (apply *))
;; => 45237104640



;; Part 2
(defn distance-to-goal [state pos->distance]
  ;(apply + (map pos->distance state)) ;; PRKL !!!! Not admissible because it can increase more than 1 after 1 step
  (apply max (map pos->distance state)))

(defn get-next-states [state pos->distance]
  (set
    (for [[dir-x dir-y] [[-1 0]
                         [1 0]
                         [0 -1]
                         [0 1]]]
      (vec
        (for [[robot-x robot-y :as robot-pos] state]
          (let [new-pos [(+ robot-x dir-x) (+ robot-y dir-y)]]
            (if (nil? (pos->distance new-pos))
              robot-pos
              new-pos)))))))

(defn solve2-region [region]
  (let [height (count region)
        width (apply max (mapv count region))
        pos->char (into {}
                        (for [x (range width)
                              y (range height)]
                          [[x y] (-> region (get y) (get x))]))
        {shelters \S
         robots \@} (->> pos->char
                         (m/group-by second first))
        shelter->pos->distance (into {}
                                     (for [shelter shelters]
                                       [shelter (pos->distance-to-shelter shelter pos->char)]))
        pos->distance (into {} (mapcat second) shelter->pos->distance)]
    (loop [state->min-step {robots 0}
           open-states (p/priority-map robots (+ 0 (distance-to-goal robots pos->distance)))]
      (let [[state _score] (peek open-states)
            step (get state->min-step state)
            next-step (inc step)]
        (if (zero? (distance-to-goal state pos->distance))
          step
          (let [next-states (->> (get-next-states state pos->distance)
                                 ;; Only keep the states which we did not already visit with a smaller number of steps.
                                 (filter (fn [state]
                                           (or (not (contains? state->min-step state))
                                               (< next-step (get state->min-step state))))))]
            (recur (reduce (fn [acc state]
                             (update acc state (fn [prev-s]
                                                 (if (nil? prev-s)
                                                   next-step
                                                   (min prev-s next-step)))))
                           state->min-step
                           next-states)
                   (reduce (fn [acc state]
                             (update acc state (fn [prev-h]
                                                 (let [heuristic (+ next-step (distance-to-goal state pos->distance))]
                                                   (if (nil? prev-h)
                                                     heuristic
                                                     (min heuristic prev-h))))))
                           (pop open-states)
                           next-states))))))))

(->> input
     (mapv solve2-region)
     (apply *)
     ,)
;; => 949939200
