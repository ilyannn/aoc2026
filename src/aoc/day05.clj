(ns aoc.day05
  "Day 5: Rhythmic Factory. https://adventofcode.com/2026/day/5"
  (:require [clojure.set :as set]
            [clojure.string :as str]))

(def MAX-DISPLAY 9999)

(defn make-button-fn
  "Prepare a regular number operator to be passed as factory for button functions"
  [op]
  (fn [[_whole-match & button-args]]
    #(apply op % (mapv parse-long button-args))))

(defn string-arguments-and-result
  "Make from a function from strings to string a function from numbers to number"
  [op]
  (fn [& args]
    (->> args (map str) (apply op) parse-long)))

(defn compile-button
  "Convert the button string into a function that operates on a value"
  [button]
  (condp re-matches button
    #"oct"              #(parse-long (Long/toOctalString %))
    #"bksp"             #(quot % 10)
    #"(\d+)"        :>> (make-button-fn (string-arguments-and-result str))
    #"(\d+)->(\d+)" :>> (make-button-fn (string-arguments-and-result str/replace))
    #"\*(\d+)"      :>> (make-button-fn *)
    #"\/(\d+)"      :>> (make-button-fn quot)))

(defn solve
  "Find the sum of numbers that can be reached using a specified condition"
  [input driver]
  (let [button-fns (->> input
                        (re-seq #"\[([^\]]+)\]")
                        (map second)
                        (map compile-button))
        step       (fn [[previous current]]
                     [(set/union previous current)
                      (set/difference
                       (set (filter #(<= % MAX-DISPLAY)
                                    (for [button-fn button-fns c current] (button-fn c))))
                       previous)])]
    (->> (driver (iterate step [#{} #{0}]))
         (apply set/union)
         (apply +))))

(defn part1
  "Find the sum of numbers that can be reached in 3 steps"
  [input]
  (solve input #(nth % 3)))                                ; Stops after 3 steps

(defn part2
  "Find the sum of numbers that can be reached in as many steps as possible"
  [input]
  (solve input #(first (filter (comp empty? second) %)))) ; Stops when the 'current' set is empty
