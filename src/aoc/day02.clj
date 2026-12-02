(ns aoc.day02
  "Day 2: Fulminating Farmland. https://adventofcode.com/2026/day/2"
  #_{:clj-kondo/ignore [:unused-namespace]}
  (:require [aoc.util :as u]
            [clojure.string :as str]))

;; More versions named part1-<anything> or part2-<anything> run too and must agree.
(def order "roygbv")

(defn to-position
  "Computes the letter position, starting from 0"
  [letter]
  (str/index-of order letter))

(defn distance
  "Computes the distance between two positions returning from 1 to length of order"
  [source dest]
  (+ (mod (- dest source 1) (count order)) 1))

(defn total-distance
  "Total distance starting from a sequence of positions" ; Factor out the common core
  [positions]
  (->> positions
       (cons 0) ; Nicer than (concat [0])
       (#(map distance % (rest %))) ; One cannot nest anonymous functions, so we make outer fn into a real one
       (apply +)))

(defn part1
  "Total distance the robot travels, starting at red on the repeating roygbv waypoints.
  Takes the input as a string, trailing newlines trimmed. Return nil while unsolved."
  [input]
  (->> input
       (map to-position)
       total-distance))

(defn part2-v1
  "Maximum possible total distance after reordering"
  [input]
  (->> input
       (map to-position)
       (map (partial distance 0)) ; Turn the 0 into 6, so red sorts first
       frequencies
       (sort-by key >)
       (mapcat (fn [[k n]] (repeat n k))) ; Ok this one was a suggestion from Claude
       total-distance))

(defn part2-v2
  "Maximum possible total distance after reordering"
  [input]
  (->> input
       (map to-position)
       (map (partial distance 0))
       (sort >) ; Turns out (thanks, Claude!) this can be simplified!
       total-distance))
