(ns aoc.day04
  "Day 4: Perilous Pier. https://adventofcode.com/2026/day/4"
  (:require [clojure.string :as str]))

(defn solves-barcode?
  "Is this barcode periodic enough to be printed with this number of instructions?"
  [barcode period]
  (assert (pos? period))     ; The code below incorrectly returns true for period == 0
  (every?                    ; For each modulus from 0 to period-1,
   #(->> barcode             ; if we take the barcode as a sequence of characters
         (drop %)            ; and consider positions of the form %, % + period, ...
         (take-nth period)   ; (e.g. all even and all odd in case period is 2),
         (remove #{\?})      ; but skipping the ? character –
         set
         count
         (>= 1))             ; then all those characters must be the same.
   (range period)))

(defn best-solution
  "Finds the smallest number of instructions to print the barcode"
  [barcode]
  (assert (seq barcode))                              ; The code below returns nil for an empty string
  (->> (range 1 (inc (count barcode)))                ; Try with 1, 2, ..., up to length of barcode instructions
       (filter (partial solves-barcode? barcode))     ; Check that the solution exists
       first))                                        ; Return the first such number

(defn part1
  "Total number of instructions to print the list of barcodes"
  [input]
  (->> input
       str/split-lines                                ; Get the list of barcodes
       (map best-solution)                            ; For each barcode, get the best solution
       (apply +)))                                    ; Add the numbers for an answer

(defn part2
  "Number of instructions to print one giant barcode"
  [input]
  (->> input str/split-lines str/join best-solution)) ; Call our function with the combined string
