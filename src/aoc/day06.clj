(ns aoc.day06
  "Day 6: Obscured Airfield. https://adventofcode.com/2026/day/6"
  (:require [clojure.set :as set]
            [clojure.string :as str]))

(defn build-map-from
  "Simplify building a map from keys and a function to get values"
  [keys f]
  (zipmap keys (map f keys)))

(defn permutations
  "Standard combinatorics permutations function, courtesy of Claude Code "
  [xs]
  (if (empty? xs)
    [[]]
    (for [x xs, rest (permutations (remove #{x} xs))]
      (into [x] rest))))

(defn add-vertex-edges
  "Add the edges from a specified vertex into the graph"
  [graph [vertex & edges]]
  (merge-with into graph {vertex (set edges)}))

(defn add-reverse-edges
  "Add the reverse edges for all existing edges"
  [graph]
  (merge-with into graph
              (apply merge-with into
                     (for [[vertex edges] graph target edges] {target #{vertex}}))))

(defn find-corners
  "Find the four corners of the graph"
  [graph]
  (->> graph                                                 ; To find corners we:
       (filter #(= (count (second %)) 2))                    ;   - consider all vertices with exactly 2 edges
       (map first) set)                                      ;   - return the vertices as a set
  )

(defn walk-graph
  "Walk the graph from the initial set, return the sequence of vertices at each step"
  [graph initial-set]
  (let
   [step (fn [[current previous]]                                      ; To perform a step we:
           (let [walk-neighbors (for [c current] (graph c))            ;   - walk an edge from all current vertices
                 neighbor-set (apply set/union walk-neighbors)         ;   - combine them into one set
                 new-neighbors (set/difference neighbor-set previous)] ;   - and remove the previously visited ones
             [new-neighbors (set/union previous current)]              ;   - then pass the result as next set
             ))]
                                                                       ; Now as promised we:
    (->> (iterate step [initial-set #{}])                              ;   - iterate steps starting from the corners
         (map first)                                                   ;   - build the sequence of 'current' sets
         )))

(defn build-graph
  "Build the graph of vertices"
  [input]
  (->> input                                                           ; To build the graph we:
       str/split-lines                                                 ;   - parse the input as a list of lines
       (map #(->> % (re-seq #"\d+") (mapv parse-long)))                ;   - extract from each line the vertex and its edges as numbers
       (reduce add-vertex-edges {})                                    ;   - combine them into one map
       add-reverse-edges                                               ;   - then add the opposites for all existing edges
       ))

(defn part1
  "Return the id of the center light"
  [input]
  (let [graph (build-graph input)                                      ; Build the graph of vertices
        corners (find-corners graph)]                                  ; Find the corners of the graph
    (->> (walk-graph graph corners)                                    ; Walk the graph from the corners
         (filter #(<= (count %) 1))                                    ; Find the step where the set contains one element
         first                                                         ;   (<= is defensive here – make sure this program terminates in case of errors)
         first                                                         ; Return this element
         )))

(defn planar-distance
  "Cartesian distance between two points on the plane"
  [point1 point2]
  (->> (mapv - point1 point2) (mapv abs) (apply +)))                   ; Sum of absolute values of the coordinate differences

(defn part2
  ([input] (part2 input {:anchors {1 [47 30], 2 [29 59], 3 [56 35]}
                         :target  2026}))
  ([input {:keys [anchors target]}]
   (let [graph (build-graph input)
         corners (find-corners graph)
         corners-id-list (vec corners)
         anchors-list (vec (keys anchors))

         walk-distance                                                  ; To compute the graph distance between a and b we
         (fn [a b] (->> (walk-graph graph #{a})                         ;   - walk the graph from a
                        (take-while #(not (contains? % b)))             ;   - until we get to b
                        count))                                         ;   - and return the number of steps we needed

         find-cell-size                                                 ; I thought the grid cell size can be larger than 1
         (fn [a b] (/ (planar-distance (anchors a) (anchors b))         ;   - we would have computed a candidate here by dividing
                      (walk-distance a b)))                             ;     the planar distance by graph distance
         cell-size-candidates (->> [[1 2] [2 3] [1 3]]                  ; Here for all pairs of 3 anchors
                                   (map (partial apply find-cell-size)) ;   - I apply the logic above
                                   set)                                 ;   - and collect all the answers as a set
         _cell-size (first cell-size-candidates)                        ;   - the values in a set should be the same, we can use any as cell size
         _check (assert (= cell-size-candidates #{1}))                  ; Turned out the grid cell size is just 1, but it was a nice consistency check
         square-size (->> graph count Math/sqrt long)                   ; We'll need to know the square size
         _assert-is-square (assert (= (count graph) (* square-size square-size)))
         _assert-is-odd (assert (= 1 (mod square-size 2)))
         half-square-size (quot square-size 2)

         points-of-interest (conj anchors-list target)
         walk-distances-from-corners ; For each corner, stores the walking distance to various points of interest as a map
         (build-map-from corners-id-list
                         #(build-map-from points-of-interest (partial walk-distance %)))

         compute-edge-coordinate ; Finds the x or y coordinate of an edge, given an anchor
         (fn [edge axis direction anchor]
           (let [two-distances (mapv #((walk-distances-from-corners %) anchor) edge)
                 perpendicular (- (quot (apply + two-distances) 2) half-square-size)]
             (+ ((anchors anchor) axis) (* direction perpendicular))))

         compute-target-coordinate ; Finds the x or y coordinate of the target, given an edge with a known coordinate
         (fn [left-or-top-edge edge-coord]
           (let [two-distances (mapv #((walk-distances-from-corners %) target) left-or-top-edge)
                 perpendicular (- (quot (apply + two-distances) 2) half-square-size)]
             (+ edge-coord perpendicular)))

         compute-and-verify-coordinate ; Finds the x or y coordinate of an edge, verifying it's the same for all anchors
         (fn [edge axis direction]
           (let [candidates (set (map (partial compute-edge-coordinate edge axis direction) anchors-list))]
             (if (= 1 (count candidates)) (first candidates) nil)))

         try-solution ; Given a specific order of the anchors, produce the solution to the problem
         (fn [[top-left top-right bottom-right bottom-left]]
           (let [left-x (compute-and-verify-coordinate [top-left bottom-left] 0 -1)
                 right-x (compute-and-verify-coordinate [top-right bottom-right] 0 +1)
                 top-y (compute-and-verify-coordinate [top-left top-right] 1 -1)
                 bottom-y (compute-and-verify-coordinate [bottom-left bottom-right] 1 +1)]
             (if (and (every? some? [left-x right-x top-y bottom-y]) (= (+ left-x (dec square-size)) right-x) (= (+ top-y (dec square-size)) bottom-y))
               [(compute-target-coordinate [top-left bottom-left] left-x)
                (compute-target-coordinate [top-left top-right] top-y)]
               nil)))

         all-solutions
         (set (remove nil? (map try-solution (permutations corners-id-list))))
         _assert-single-solution (assert (= 1 (count all-solutions)))]
     (->> all-solutions first (str/join ",")))))
