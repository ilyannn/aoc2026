(ns aoc.day08-test
  (:require [aoc.day08 :refer [solve-triangle triangle]]
            [clojure.test :refer [deftest is testing]]))

(deftest triangle-sums-1-to-n
  (is (= [0 1 3 6 10 15] (map triangle (range 6)))))

(deftest solve-triangle-finds-the-first-big-enough-n
  (is (= 1 (solve-triangle 1)))
  (is (= 4 (solve-triangle 10)) "exactly 1+2+3+4")
  (is (= 5 (solve-triangle 11)) "one past 1+2+3+4")
  (testing "large values, where the square root is a double"
    (doseq [t [99999999999999 100000000000000 100000000000001]]
      (let [n (solve-triangle t)]
        (is (< (triangle (dec n)) t (inc (triangle n))) (str "t = " t))))))
