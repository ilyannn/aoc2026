(ns aoc.day03
  "Day 3: Foggy Forest. https://adventofcode.com/2026/day/3"
  (:require [aoc.util :as u]
            [clojure.string :as str]))

;; Examples and their answers go in examples/day03.edn, which isn't committed.
;; More versions named part1-<anything> or part2-<anything> run too and must agree.

(defn tree? [ch] (= ch \#))

(defn part1
  "Number of grid-aligned squares with a tree at all four corners."
  [input]
  (let [grid (u/grid input)]                                                ; Visualize [0 0] as left top corner
    (count (for [[top top-row] (map-indexed vector grid)                    ; Iterate over top rows
                 [size btm-row] (rest (map-indexed vector (drop top grid))) ; Iterate over bottom rows
                 corners (map vector top-row btm-row (drop size top-row) (drop size btm-row))
                 :when (every? tree? corners)]
             [top size]))))

(defn part2-v1
  "Number of possibly rotated squares with a tree at all four corners."
  [input]
  (let [grid (u/grid input)
        trees (vec (for [[r row] (map-indexed vector grid) [c value] (map-indexed vector row) :when (tree? value)] [r c]))]
    (count (for [corner-1 trees                               ; Iterate over the first tree
                 corner-2 trees                               ; Iterate over the second tree
                 :let [[delta-r delta-c] (mapv - corner-2 corner-1)]
                 :when (and (<= 0 delta-r) (< 0 delta-c))     ; Make sure we got two trees oriented correctly
                 :let [rotated [delta-c (- delta-r)]]         ; Rotate by 90 degrees
                 :let [corner-3 (mapv + corner-2 rotated)]    ; Compute the third square corner
                 :when (tree? (get-in grid corner-3))         ; Is the tree actually there?
                 :let [corner-4 (mapv + corner-1 rotated)]    ; Compute the fourth square corner
                 :when (tree? (get-in grid corner-4))]        ; Is the tree actually there?
             [corner-1 corner-2 corner-3 corner-4]))))

(defn part2-v2
  "Number of possibly rotated squares with a tree at all four corners."
  [input]
  (let [tree-set (set (for [[r row] (map-indexed vector (str/split-lines input))
                            [c value] (map-indexed vector row)
                            :when (tree? value)]
                        [r c]))]                                           ; Collect tree coordinates into a set
    (count (for [corner-1 tree-set                                         ; Iterate over the first tree
                 corner-2 tree-set                                         ; Iterate over the second tree
                 :let [[delta-r delta-c] (mapv - corner-2 corner-1)]       ; Compute the first edge
                 :when (and (<= 0 delta-r) (< 0 delta-c))                  ; Make sure we got the first edge oriented correctly
                 :let [shift (partial mapv + [delta-c (- delta-r)])]       ; Define a helper to find other corners
                 :when (every? (comp tree-set shift) [corner-1 corner-2])] ; Do other corners contain trees?
             [corner-1 corner-2]))))
