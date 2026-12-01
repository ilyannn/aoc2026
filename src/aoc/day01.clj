(ns aoc.day01
  "Day 1: Dusty Shed. https://adventofcode.com/2026/day/1"
  #_{:clj-kondo/ignore [:unused-namespace]}
  (:require [aoc.util :as u]
            [clojure.string :as str]))

(defn part1
  "Product of the three IDs that appear most often in the list.
  Takes the input as a string, trailing newlines trimmed. Return nil while unsolved."
  [input]
  (->> input
       str/split-lines
       (mapv parse-long)
       (reduce
        (fn [acc v] (update acc v (fnil inc 0)))
        {})
       (sort-by val >)
       (take 3)
       (map first)
       (reduce * 1)))

(def part2
  "Takes the input as a string, trailing newlines trimmed. Return nil while unsolved."
  #(->> %
        str/split-lines
        (mapv parse-long)
        frequencies
        (sort-by val <)
        (take 3)
        (map first)
        (apply *)))
