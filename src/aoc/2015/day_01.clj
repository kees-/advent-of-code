(ns aoc.2015.day-01
  (:require [aoc.util :as util]))

(defonce input (util/get-input 2015 1))

(def part1
  (->> input
       vec
       (map {\( 1
             \) -1})
       (reduce +)))

(def part2
  (->> input
       vec
       (map {\( 1
             \) -1})
       (reduce (fn [coll val]
                 (conj coll (+ (last coll) val)))
               [0])
       (take-while (comp not neg?))
       count))

(comment
  part1
  part2)