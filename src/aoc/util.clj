(ns aoc.util
  "Parsing helpers for puzzle inputs."
  (:refer-clojure :exclude [ints])
  (:require [clojure.string :as str]))

(defn lines
  "Input split into lines."
  [s]
  (str/split-lines s))

(defn ints
  "Every integer in s, negatives included, in order."
  [s]
  (mapv parse-long (re-seq #"-?\d+" s)))

(defn blocks
  "Input split on blank lines."
  [s]
  (str/split s #"\n\n+"))

(defn grid
  "Input as a vector of character vectors, indexed [row col]."
  [s]
  (mapv vec (lines s)))
