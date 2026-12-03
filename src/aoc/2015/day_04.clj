(ns aoc.2015.day-04
  (:require [aoc.util :as util]
            [clj-commons.digest :as digest]))

(defonce input (util/get-input 2015 4))

(defonce secret-key (first (util/sl input)))

(defn five-leading-zeroes?
  [advent-hash]
  (when (= '(\0 \0 \0 \0 \0)
           (take 5 (digest/md5 advent-hash)))
    advent-hash))

(defn six-leading-zeroes?
  [advent-hash]
  (when (= '(\0 \0 \0 \0 \0 \0)
           (take 6 (digest/md5 advent-hash)))
    advent-hash))

(def part1
  (->> (range)
       (map #(str secret-key %))
       (some five-leading-zeroes?)
       (drop (count secret-key))
       (reduce str)))

(def part2
  (->> (range)
       (map #(str secret-key %))
       (some six-leading-zeroes?)
       (drop (count secret-key))
       (reduce str)))

(comment
  part1
  part2)
