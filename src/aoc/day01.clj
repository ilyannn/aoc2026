(ns aoc.day01
  "Day 1: Dusty Shed. https://adventofcode.com/2026/day/1"
  #_{:clj-kondo/ignore [:unused-namespace]}
  (:require [aoc.util :as u]
            [clojure.string :as str]))

(defn part1-v1
  "Product of the three IDs that appear most often in the list.
  Takes the input as a string, trailing newlines trimmed. Return nil while unsolved."
  [input]
  ;; This one i did mostly myself, reading Clojure tutorial and only asking Claude for examples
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

(defn both-parts
  "Factory for the functions that return the product of the three IDs that appear most often or least often in the list"
  [cmp]
  ;; For this one I was consulting Claude Code more to check the best practices.
  #(->> % ; Ok so this is how we write anonymous functions
        str/split-lines
        (mapv parse-long) ; Would be using bigint past Long/MAX_VALUE
        frequencies ; Yay turns out this is a built-in
        (sort-by val cmp) ; Have this as a parameter to solve both parts in one function
        (take 3) ; This stays the same
        (map first)
        (apply *'))) ; Nice suggestion from Claude about apply; also let's promote to BigInt for correctness

(def part1-v2 (both-parts >))
(def part2-v2 (both-parts <))
