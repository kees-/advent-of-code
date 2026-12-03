(ns aoc.2015.day-05
  (:require [aoc.util :as util]))

(defonce input (util/get-input 2015 5))

(def part1
  (->> input
       util/sl
       (filter #(and (re-find #"[aeiou].*[aeiou].*[aeiou]" %)
                     (re-find #"([a-z])\1" %)
                     (not (re-find #"ab|cd|pq|xy" %))))
       count))

(def part2
  (->> input
       util/sl
       (filter #(and (re-find #"([a-z][a-z]).*\1" %)
                     (re-find #"([a-z]).\1" %)))
       count))

(comment
  part1
  part2)
