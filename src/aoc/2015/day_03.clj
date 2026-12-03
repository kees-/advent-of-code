(ns aoc.2015.day-03
  (:require [aoc.util :as util]))

(defonce input (util/get-input 2015 3))

(def movements
  {\^ [0 1]
   \v [0 -1]
   \> [1 0]
   \< [-1 0]})

(defn visitation
  [visits [x2 y2]]
  (let [[x1 y1] (last visits)]
    (conj visits [(+ x1 x2) (+ y1 y2)])))

(def part1
  (->> input
       vec
       (mapv movements)
       (reduce visitation [[0 0]])
       frequencies
       count))

(def part2
  (let [steps (mapv movements (vec input))
        santa (take-nth 2 steps)
        robo (take-nth 2 (rest steps))]
    (->> (reduce visitation [[0 0]] santa)
         (concat (reduce visitation [[0 0]] robo))
         frequencies
         count)))

(comment
  part1
  part2)