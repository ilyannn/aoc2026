(ns aoc.day08
  "Day 8: Word Pass. https://adventofcode.com/2026/day/8"
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]))

(defn parse-input
  [input]
  (let [input-values (->> input
                          str/split-lines
                          (mapv #(last (str/split % #" "))))
        seed (first input-values)
        [start+1 length] (mapv parse-long (subvec input-values 1 3))] ; input is 1-based
    [seed (dec start+1) length]))

(defn part1-v1
  "Build out the string and return the necessary substring"
  [input]
  (let [[seed start length] (parse-input input)
        finish (+ start length)
        extend (fn [[N string]]
                 [(inc N)
                  (into string (rseq (subvec string (dec N) (dec (* N 2)))))])
        long-string (second (first (filter #(-> % second count (>= finish))
                                           (iterate extend [1 (vec seed)]))))]
    (-> (subvec long-string start finish)
        str/join)))

(def triangle "1 + 2 + ... + n" #(-> % inc (* %) (quot 2)))

(defn solve-triangle
  "Find the first n such that 1 + 2 + ... + n >= t"
  [t] ; Rewrite as (2n + 1)^2 >= 8 * t + 1
  {:pre [(>= t 0)]
   :post [(< (triangle (dec %)) t)
          (>= (triangle %) t)]}

  (let [d (inc (* 8 t))]
    (loop [n (long (/ (Math/sqrt d) 2))]
      (cond (>= (triangle (dec n)) t)    (recur (dec n))
            (>= (triangle n) t)          n
            :else                        (recur (inc n))))))

(defn find-step
  "Find from which step N the location (counted after the seed) came and what was the original position"
  [loc]
  {:pre [(>= loc 0)]
   :post [(>= (first %) 1)
          (< (second %) (first %))]}

  (let [N (solve-triangle (inc loc))
        base (triangle N)
        pos (- base (inc loc))]
    [N pos]))

(deftest find-step-maps-a-position-to-its-step-and-source
  ;; position after the seed: 0123456789
  ;; step that wrote it:      1223334444
  (is (= [1 0] (find-step 0)))
  (is (= [2 0] (find-step 2)))
  (is (= [4 1] (find-step 8))))

(defn solve-with-trace
  "Pretend to build out the string and trace the characters back to build the answer"
  [shift input]
  (let [[seed original-start length] (parse-input input)
        seed-length (count seed)
        start (+ shift original-start)
        finish (+ start length)
        trace (fn [start-loc]
                (loop [loc start-loc]
                  (if (-> loc (< seed-length)) loc
                      (let [[N pos] (find-step (- loc seed-length))]
                        (recur (+ (dec N) pos))))))]

    (->> (range start finish)
         (map trace)
         (map (partial nth seed))
         str/join)))

(def part1-v2 (partial solve-with-trace 0))            ; Check that we match the direct method
(def part2 (partial solve-with-trace 100000000000000)) ; Solve the problem with large numbers
