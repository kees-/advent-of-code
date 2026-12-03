(ns aoc.2015.day-02
  (:require [aoc.util :as util]
            [clojure.string :as s]))

(defonce input (util/get-input 2015 2))

(def part1
  (->> input
       util/sl
       (mapv (comp (fn [areas]
                     (reduce + (/ (apply min areas) 2) areas))
                   (fn [[l w h]]
                     [(* 2 l w)
                      (* 2 w h)
                      (* 2 h l)])
                   (fn [s] (mapv parse-long (s/split s #"x")))))
       (reduce +)))

(def part2
  (->> input
       util/sl
       (mapv (comp (fn [[v & p]]
                     (+ (apply min p) v))
                   (fn [[l w h]]
                     [(* l w h)
                      (+ l l w w)
                      (+ w w h h)
                      (+ h h l l)])
                   (fn [s] (mapv parse-long (s/split s #"x")))))
       (reduce +)))

(comment
  part1
  part2)
