(ns aoc.day06
  "Day 6: Obscured Airfield. https://adventofcode.com/2026/day/6"
  (:require [clojure.set :as set]
            [clojure.string :as str]))

(defn build-map-from
  "Simplify building a map from keys and a function to get values"
  [keys f]
  (zipmap keys (map f keys)))

(defn permutations
  "Standard combinatorics permutations function, courtesy of Claude Code"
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
  (->> graph                                                            ; To find corners we:
       (filter #(= (count (second %)) 2))                               ;   - consider all vertices with exactly 2 edges
       (map first) set))                                                ;   - return the vertices as a set

(defn walk-graph
  "Walk the graph from the initial set, return the sequence of vertices at each step"
  [graph initial-set]
  (let [step (fn [[current previous]]                                   ; To perform a step we:
               (let [walk-neighbors (for [c current] (graph c))         ;   - walk an edge from all current vertices
                     neighbor-set (apply set/union walk-neighbors)      ;   - combine them into one set
                     new-neighbors (set/difference neighbor-set previous)] ;   - and remove the previously visited ones
                 [new-neighbors (set/union previous current)]))]        ;   - then pass the result as next set
                                                                        ; Now as promised we:
    (->> (iterate step [initial-set #{}])                               ;   - iterate steps starting from the corners
         (map first))))                                                 ;   - build the sequence of 'current' sets

(defn build-graph
  "Build the graph of vertices"
  [input]
  (->> input                                                            ; To build the graph we:
       str/split-lines                                                  ;   - parse the input as a list of lines
       (map #(->> % (re-seq #"\d+") (mapv parse-long)))                 ;   - extract from each line the vertex and its edges as numbers
       (reduce add-vertex-edges {})                                     ;   - combine them into one map
       add-reverse-edges))                                              ;   - then add the opposites for all existing edges

(defn part1
  "Return the id of the center light"
  [input]
  (let [graph (build-graph input)                                       ; Build the graph of vertices
        corners (find-corners graph)]                                   ; Find the corners of the graph
    (->> (walk-graph graph corners)                                     ; Walk the graph from the corners
         (filter #(<= (count %) 1))                                     ; Find the step where the set contains one element
         first                                                          ;   (<= is defensive here – make sure this program terminates in case of errors)
         first)))                                                       ; Return this element

(defn planar-distance
  "Cartesian distance between two points on the plane"
  [point1 point2]
  (->> (mapv - point1 point2) (mapv abs) (apply +)))                    ; Sum of absolute values of the coordinate differences

(defn part2-v1
  "Coordinates \"x,y\" of the target light once the anchor lights sit at their coordinates"
  ([input] (part2-v1 input {:anchors {1 [47 30], 2 [29 59], 3 [56 35]}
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
                                                                        ; (The comments from here on are mostly by Claude Code, since I got tired of writing them.)
         points-of-interest (conj anchors-list target)                  ; The lights to place: the anchors and the target
         walk-distances-from-corners                                    ; For each corner, the walking distance to each of them,
         (build-map-from corners-id-list                                ;   as a map {corner {light distance}}
                         #(build-map-from points-of-interest (partial walk-distance %)))

         compute-edge-coordinate                                        ; Finds the x or y coordinate of an edge from one anchor.
         (fn [edge axis direction anchor]                               ;   The edge's two corners are square-size - 1 apart, so the walks
           (let [two-distances (mapv #((walk-distances-from-corners %) anchor) edge)
                 perpendicular (- (quot (apply + two-distances) 2)      ;   from them to a light add up to square-size - 1 plus twice
                                  half-square-size)]                    ;   the light's distance from the edge
             (+ ((anchors anchor) axis) (* direction perpendicular))))  ;   Step that far from the anchor: -1 to the left/top, +1 to the right/bottom

         compute-target-coordinate                                      ; Finds the x or y coordinate of the target the same way:
         (fn [left-or-top-edge edge-coord]                              ;   its distance from the left (or top) edge,
           (let [two-distances (mapv #((walk-distances-from-corners %) target) left-or-top-edge)
                 perpendicular (- (quot (apply + two-distances) 2)      ;   from the walks to it from that edge's two corners,
                                  half-square-size)]
             (+ edge-coord perpendicular)))                             ;   added to that edge's coordinate

         compute-and-verify-coordinate                                  ; Finds an edge's coordinate from every anchor:
         (fn [edge axis direction]                                      ;   they must all agree, otherwise this order of corners is wrong
           (let [candidates (set (map (partial compute-edge-coordinate edge axis direction)
                                      anchors-list))]
             (if (= 1 (count candidates)) (first candidates) nil)))     ;   and we return nil

         try-solution                                                   ; Given the corners in one order, taken as top-left, top-right,
         (fn [[top-left top-right bottom-right bottom-left]]            ;   bottom-right, bottom-left: place the target, or return nil
           (let [left-x   (compute-and-verify-coordinate [top-left bottom-left] 0 -1)
                 right-x  (compute-and-verify-coordinate [top-right bottom-right] 0 +1)
                 top-y    (compute-and-verify-coordinate [top-left top-right] 1 -1)
                 bottom-y (compute-and-verify-coordinate [bottom-left bottom-right] 1 +1)]
             (if (and (every? some? [left-x right-x top-y bottom-y])    ; The order fits if the anchors agree on every edge
                      (= (+ left-x (dec square-size)) right-x)          ;   and opposite edges are square-size - 1 apart.
                      (= (+ top-y (dec square-size)) bottom-y))         ;   Then the target's x is measured from the left edge
               [(compute-target-coordinate [top-left bottom-left] left-x)
                (compute-target-coordinate [top-left top-right] top-y)] ;   and its y from the top edge
               nil)))

         all-solutions                                                  ; Try all 24 orders of the corners and keep the answers
         (set (remove nil? (map try-solution                            ;   of those that fit
                                (permutations corners-id-list))))
         _assert-single-solution (assert (= 1 (count all-solutions)))]  ; They must all agree on one answer
     (->> all-solutions first (str/join ",")))))                        ; Format it as x,y

;; part2-v2 came from Claude Code's review of part2-v1: give every light grid coordinates
;; from two corners, then try the 8 ways to lay the grid on the plane.

(defn distances-from
  "Walking distance from start to every light"
  [graph start]
  (into {} (for [[steps layer] (map-indexed vector (take-while seq (walk-graph graph #{start})))
                 light layer]
             [light steps])))

(def orientations
  "The 8 ways to lay the grid on the plane: rotations and flips"
  (for [swap? [false true], sx [1 -1], sy [1 -1]]
    (fn [[r c]] (let [[a b] (if swap? [c r] [r c])] [(* sx a) (* sy b)]))))

(defn part2-v2
  "Coordinates \"x,y\" of the target light once the anchor lights sit at their coordinates"
  ([input] (part2-v2 input {:anchors {1 [47 30], 2 [29 59], 3 [56 35]}
                            :target  2026}))
  ([input {:keys [anchors target]}]
   (let [graph       (build-graph input)
         side        (dec (Math/round (Math/sqrt (count graph))))       ; Steps along one edge of the grid
         [corner & others] (vec (find-corners graph))                   ; Call any corner row 0, column 0,
         from-corner (distances-from graph corner)
         next-corner (first (filter #(= side (from-corner %)) others))  ;   and a corner one edge away row 0, column side
         from-next   (distances-from graph next-corner)
         grid        (fn [light]                                        ; A light at row r, column c is r + c steps
                       (let [c (quot (+ (- (from-corner light)          ;   from the first corner and r + side - c
                                           (from-next light))           ;   from the second, which gives c and then r
                                        side)
                                     2)]
                         [(- (from-corner light) c) c]))
         place       (first (for [orient orientations                   ; Try each rotation and flip of the grid:
                                  :let [[a & _] (keys anchors)          ;   shift it so one anchor lands on its spot
                                        offset (mapv - (anchors a) (orient (grid a)))
                                        place #(mapv + offset (orient (grid %)))]
                                  :when (every? #(= (anchors %) (place %)) ;   and keep it if every anchor does
                                                (keys anchors))]
                              place))]
     (str/join "," (place target)))))                                   ; Place the target the same way
