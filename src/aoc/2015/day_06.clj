(ns aoc.2015.day-06
  (:require [aoc.util :as util]))

(defonce input (util/get-input 2015 6))

(defn operationalize
  [ops s]
  (let [[op & coords] (->> s
                           (re-find #"([a-z]+) (\d+),(\d+) through (\d+),(\d+)")
                           rest
                           vec)
        [x1 y1 x2 y2] (map parse-long coords)]
    (vec (for [x (range x1 (inc x2))
               y (range y1 (inc y2))]
           [[x y] (ops op)]))))

(defn operate
  [board [coord operation]]
  (update-in board coord operation))

(defn empty-board
  [initial]
  (vec (repeat 1000 (vec (repeat 1000 initial)))))

(def part1
  (->> input
       util/sl
       (mapv (partial operationalize {"on" abs
                                      "off" (comp - abs)
                                      "toggle" -}))
       (reduce into)
       (reduce operate (empty-board -1))
       flatten
       (filter pos?)
       count))

(def part2
  (->> input
       util/sl
       (mapv (partial operationalize {"on" inc
                                      "off" #(max 0 (dec %))
                                      "toggle" (partial + 2)}))
       (reduce into)
       (reduce operate (empty-board 0))
       flatten
       (reduce +)))

(comment
  part1
  part2)
