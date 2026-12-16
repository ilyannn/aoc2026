(ns aoc.day08
  "Day 8: Word Pass. https://adventofcode.com/2026/day/8"
  (:require [clojure.string :as str]               ; text functions, used below as str/join etc.
            [clojure.test :refer [deftest is]]))   ; the two names needed to write a test

;;;; HOW TO READ THIS FILE IF YOU HAVE NEVER SEEN A LISP
;;;; (The solution is mine. This guide, the comments and a few small rewrites for
;;;; readability are by Claude Fable 5.2, working in Claude Code.)
;;
;; Clojure is a Lisp, and a Lisp has almost no syntax. Six facts cover this whole file:
;;
;; 1. A call is a list in parentheses with the function FIRST:  (f a b)  means  f(a, b).
;;    Operators are ordinary functions, so they go first too:   (+ 1 2)  means  1 + 2,
;;    and  (>= (* 2 n) t)  means  2 * n >= t.  Read nested calls from the inside out.
;;
;; 2. Square brackets make a vector (an array): [1 2 3]. The language also uses them
;;    wherever it needs a list of names, such as a function's parameters.
;;
;; 3. (defn name "docs" [params] body) defines a function. There is no `return`: the
;;    value of a function is the value of its last expression. Everything is an
;;    expression with a value, `if` and loops included.
;;
;; 4. (let [a 1, b (+ a 1)] body) names values, in pairs: name, value, name, value.
;;    `body` can then use the names. Nothing here is ever modified after it is made:
;;    "adding to a vector" gives back a new vector and leaves the old one as it was.
;;
;; 5. Names may contain almost any character. `start+1`, `parse-long` and `part1-v2`
;;    are each one name; nothing is added or subtracted.
;;
;; 6. A semicolon starts a comment. A word with a colon in front, like :pre, is a
;;    keyword: a constant that stands for itself and is used as a label.
;;
;; Two shorthands come up all the time. Each is unfolded where it first appears:
;;
;;    #(... % ...)    a small function without a name; % is its argument
;;    (-> x f g)      "threading": start with x, pass it to f, pass the result to g

;;;; THE PUZZLE, IN SHORT
;;
;; A password generator starts from a short seed string and keeps appending to it.
;; Step N (for N = 1, 2, 3, ...) takes the N characters starting at index N-1,
;; reverses them and appends them. So step 1 adds 1 character, step 2 adds 2, etc.
;; The answer is `length` characters of the ever-growing string, starting at `start`.
;;
;; Part 1 wants characters near the beginning. Part 2 wants characters 100 trillion
;; positions further on, in a string far too long to build.

;; The input is three lines, and the value we need is the last word of each: the seed,
;; where to start reading (counted from 1), and how many characters to read.
;;
;; New here:
;;   (mapv f xs)         apply f to every item of xs, collect the results in a vector
;;   #(last (...% ...))  a function of one line, called %: split it at spaces, keep the last piece
;;   #" "                a regular expression (here: a single space)
;;   [start+1 length]    on the left side of a `let`, a vector of names unpacks a vector of values
(defn parse-input
  [input]
  (let [input-values (->> input                               ; ->> is threading too: take the text,
                          str/split-lines                     ;   split it into lines,
                          (mapv #(last (str/split % #" "))))  ;   keep the last word of each
        seed (first input-values)
        [start+1 length] (mapv parse-long                     ; text -> number, for
                               (subvec input-values 1 3))]    ;   items 1 and 2 (3 is excluded)
    [seed (dec start+1) length]))                             ; we count from 0; `dec` subtracts 1

;;;; PART 1, THE DIRECT WAY: build the string, then cut out the answer
;;
;; New here:
;;   (fn [x] ...)     a function without a name; `extend` below is one, kept in a local name
;;   [[N string]]     one parameter, a pair, unpacked straight away into two names
;;   (iterate f x)    the endless sequence x, (f x), (f (f x)), ... It is lazy: an item is
;;                    only computed when somebody asks for it, so "endless" is harmless
;;   (into a b)       a, with all the items of b added at the end
;;   (subvec v i j)   the slice of vector v from index i up to, not including, j
;;   (rseq v)         v backwards
;;
;; The shorthand on the `filter` line unfolds like this (-> puts each result in as the FIRST
;; argument of the next call):
;;
;;   #(-> % second count (>= finish))
;;   (fn [state] (>= (count (second state)) finish))     "is this state's string long enough?"
(defn part1-v1
  "Build out the string and return the necessary substring"
  [input]
  (let [[seed start length] (parse-input input)
        finish (+ start length)
        extend (fn [[N string]]                                     ; one step: from [N, string so far]
                 [(inc N)                                           ;   to [N + 1,
                  (into string                                      ;       string so far
                        (rseq (subvec string                        ;       + reversed slice
                                      (dec N)                       ;         from N-1
                                      (dec (* N 2)))))])            ;         up to 2N-1 (excluded)]
        long-string (->> (iterate extend [1 (vec seed)])            ; every state, starting at step 1
                         (filter #(-> % second count (>= finish)))  ; only those long enough
                         first                                      ; the earliest such [N string]
                         second)]                                   ; its string
    (-> (subvec long-string start finish)                           ; cut out the answer and
        str/join)))                                                 ;   glue the characters together

;;;; PART 2: DON'T BUILD THE STRING, ASK WHERE EACH CHARACTER CAME FROM
;;
;; Every character past the seed is a copy of an earlier one. So for a position in the
;; answer we can ask "where was this copied from?", ask the same about that position,
;; and go on until we land inside the seed, which we do have. A hop takes us from
;; position p to roughly the square root of p, so even from 100 trillion it is
;; fewer than ten hops.
;;
;; First some arithmetic. Steps 1 to n together append 1 + 2 + ... + n characters:
;; the n-th "triangle number", n(n+1)/2. Below it is written with both shorthands
;; at once. Unfolded:
;;
;;   #(-> % inc (* %) (quot 2))
;;   (fn [n] (-> n inc (* n) (quot 2)))      #(...) is a function and % its argument
;;   (fn [n] (quot (* (inc n) n) 2))         -> feeds each result into the next call
;;
;; `quot` is whole-number division. `/` on two whole numbers can give an exact
;; fraction such as 7/2, which is rarely what an index calculation wants.
(def triangle "1 + 2 + ... + n" #(-> % inc (* %) (quot 2)))

;; The opposite question: which step wrote the t-th character past the seed? It is
;; the first n whose triangle number reaches t.
;;
;; The school formula for n(n+1)/2 >= t gives n >= (sqrt(8t + 1) - 1) / 2. But
;; Math/sqrt works in floating point, and for numbers this large it can be slightly
;; off. So its result is only a first guess, and the loop then walks the guess down
;; or up until it is exactly right.
;;
;; New here:
;;   {:pre [..] :post [..]}  a contract: conditions checked on the way in and on the way out.
;;                           In :post, % is the value about to be returned. If a condition
;;                           is false the program stops with an error
;;   (loop [n start] ...)    a loop. (recur x) jumps back to its top with n = x. Even here
;;                           nothing is modified: every round gets a fresh n
;;   (cond test value ...)   an if / else-if chain: the value next to the first true test.
;;                           :else is just a keyword, and any keyword counts as true
;;   Math/sqrt               the square root from Java, the platform underneath Clojure
(defn solve-triangle
  "Find the first n such that 1 + 2 + ... + n >= t"
  [t] ; Rewrite as (2n + 1)^2 >= 8 * t + 1
  {:pre [(>= t 0)]
   :post [(< (triangle (dec %)) t)                                  ; n - 1 is not enough
          (>= (triangle %) t)]}                                     ; n is enough

  (let [d (inc (* 8 t))]
    (loop [n (long (/ (Math/sqrt d) 2))]                            ; the guess, cut to a whole number
      (cond (>= (triangle (dec n)) t)    (recur (dec n))            ; n - 1 is enough: n is too big
            (>= (triangle n) t)          n                          ; n is enough, n - 1 isn't: done
            :else                        (recur (inc n))))))        ; n is not enough: too small

;; Now one hop. Take a position `loc`, counted from 0 just past the seed:
;;
;;   loc:              0 | 1 2 | 3 4 5 | 6 7 8 9 | ...
;;   written by step:  1 | 2 2 | 3 3 3 | 4 4 4 4 | ...
;;
;; find-step returns the pair [N pos]: the step, and how far loc is from the END of
;; that step's chunk (0 is its last character). Counting from the end pays off because
;; the chunk is a reversed slice: its last character is a copy of the slice's first,
;; which sits at index N-1 of the whole string. So the character at loc is a copy of
;; the one at index (N-1) + pos, counted this time from the very start of the string.
(defn find-step
  "Find from which step N the location (counted after the seed) came and what was the original position"
  [loc]
  {:pre [(>= loc 0)]
   :post [(>= (first %) 1)                 ; steps are numbered from 1
          (< (second %) (first %))]}       ; step N wrote only N characters

  (let [N (solve-triangle (inc loc))       ; loc counts from 0, solve-triangle from 1
        base (triangle N)                  ; characters appended by the end of step N
        pos (- base (inc loc))]            ; how many of them come after loc
    [N pos]))

;; (deftest name ...) defines a test and each (is ...) is one check. `just run 8` runs
;; them after the puzzle answers. `=` compares whole vectors, item by item.
(deftest find-step-maps-a-position-to-its-step-and-source
  ;; position after the seed: 0123456789
  ;; step that wrote it:      1223334444
  (is (= [1 0] (find-step 0)))
  (is (= [2 0] (find-step 2)))
  (is (= [4 1] (find-step 8))))

;; Putting it together. `shift` moves the window we read: 0 for part 1, 100 trillion
;; for part 2. `trace` hops from one position back to the seed.
;;
;; New here:
;;   (if test a b)    the value of a when test is true, otherwise of b
;;   (range a b)      the numbers a, a+1, ..., b-1
;;   (map f xs)       f applied to each item of xs
;;   (nth s i)        item number i of s, counted from 0
;;   (partial f a)    f with its first argument already filled in, so
;;                    ((partial nth seed) i) is (nth seed i)
(defn solve-with-trace
  "Pretend to build out the string and trace the characters back to build the answer"
  [shift input]
  (let [[seed original-start length] (parse-input input)
        seed-length (count seed)
        start (+ shift original-start)
        finish (+ start length)
        trace (fn [start-loc]
                (loop [loc start-loc]
                  (if (< loc seed-length)
                    loc                                                ; inside the seed: done
                    (let [[N pos] (find-step (- loc seed-length))]     ; else: which step wrote it?
                      (recur (+ (dec N) pos))))))]                     ;   hop to where it was copied from

    (->> (range start finish)        ; each position of the answer
         (map trace)                 ; -> the seed position it was copied from
         (map (partial nth seed))    ; -> the character there
         str/join)))                 ; -> one string

;; `def` names a value, and a function is a value like any other. (partial solve-with-trace 0)
;; is solve-with-trace with `shift` fixed at 0: a function of the input alone, which is the
;; shape the runner expects. The runner calls everything named part1 or part1-something and
;; insists the answers agree, so the clever method is checked against the direct one for free.
(def part1-v2 (partial solve-with-trace 0))            ; Check that we match the direct method
(def part2 (partial solve-with-trace 100000000000000)) ; Solve the problem with large numbers
