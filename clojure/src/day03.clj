^:kindly/hide-code
(ns day03
  {:title "Foggy Forest"
   :url "https://adventofcode.com/2026/day/3"
   :extras ""
   :highlights "aoc/do-count"
   :remark "Rare AoC grid without pathfinding."}
  (:require [aoc-utils.core :as aoc]))




;; # Day 3: Foggy Forest
;;
;; We're in a large forest and we need to help Elves identifying trees which
;; are part of some squares.
;;
;; The forest looks like this:

(def example "#...#..
.......
..#...#
.......
#...#..
.......
..#...#")

;; (There are many different examples in this task. This is the
;; one of those containing two squares.)





;; ## Input parsing
;;
;; We need to extract all positions of the trees (`#`).
;; Fortunately, we came well prepared and have our trusty
;; [`aoc/create-grid` function](https://narimiran.github.io/aoc-utils/aoc-utils.core.html#var-create-grid)
;; ready.
;; It takes a grid (2D vector) as its first argument, and in the second argument we
;; specify the characters we're interested in.
;; It returns various useful things (see its documentation linked above), but
;; we're only interested in the coordinates of the `:trees`:

(defn parse-data [input]
  (-> (aoc/parse-lines input)
      (aoc/create-grid {\# :trees})
      :trees))

(def example-data (parse-data example))
(def data (parse-data (aoc/read-input 3)))
example-data





;; ## Part 1
;;
;; What is a square? (Well, it is not just any rectangle, for a start ;))\
;; How to find it among many points? We need two points, which are either
;; forming a side of a square or they are on its diagonal, and then check if
;; there are points which would give a whole square.
;; I chose the latter approach with diagonals.
;;
;; So, we  have a non-trivial check and we need to count elements that satisfy it.
;; For that purpose, I have created the
;; [`aoc/do-count` macro](https://narimiran.github.io/aoc-utils/aoc-utils.core.html#var-do-count):
;; it works similar to the built-in [`doseq` macro](https://clojuredocs.org/clojure.core/doseq),
;; but it returns the number of time a check was truthy.

(defn part-1 [trees]
  (let [trees' (vec trees)]                   ; [1]
    (aoc/do-count
     [[^long ax ^long ay] trees'
      [^long bx ^long by] trees'
      :while  (not (and (= ax bx) (= ay by))) ; [2]
      :let    [dx (- bx ax)
               dy (- by ay)]
      :when   (and (= dx dy)                  ; [3]
                   (trees [ax by])            ; [4]
                   (trees [bx ay]))])))

;; It turns out that iterating through the elements of a vector is much much faster
;; than iterating through a set. [1]
;;
;; We'll iterate through all pairs of points looking for diagonals. Since `A-B`
;; is the same line as `B-A`, we will move to the next iteration when we cross
;; the current starting point [2].
;;
;; A line can be be a square's diagonal only if x- and y-distances are the same [3].
;; Lastly, we check if two remaining points are present in the trees [4].

(part-1 example-data)
(part-1 data)




;; ## Part 2
;;
;; In Part 2 the Elves tell us that the squares can be rotated.
;;
;; Here I experimented with both approaches, sides and diagonals.
;; The latter one needed some algebra on the paper until I managed to get the
;; coordinates of points on the other diagonal, and it is a bit more involved
;; (checking if the Manhattan distance is even), so let's do it with the sides.


(defn part-2 [trees]
  (let [trees' (vec trees)]
    (aoc/do-count
     [[^long ax ^long ay] trees'
      [^long bx ^long by] trees'            ; [1]
      :let    [dx (- bx ax)
               dy (- by ay)]
      :when   (and (pos? dx)
                   (not (neg? dy)))         ; [2]
      :let    [c [(+ bx dy) (- by dx)]      ; [3]
               d [(+ ax dy) (- ay dx)]]
      :when   (and (trees c) (trees d))]))) ; [4]

;; The approach is similar to Part 1, but here we won't be moving to the next
;; iteration early (there's no `:while` clause). [1]\
;; To make sure we're not considering every line twice, we'll limit ourselves
;; to the situations where the second point is on the right of the first and
;; on the same line (non-rotated squares from Part 1) or below it (rotated
;; squares). [2]
;;
;; To get the formula to calculate the coordinates of the two remaining points,
;; I recommend drawing an example on paper, it is easier to see what's going on. [3]
;;
;; ```
;;  → x
;; ↓
;; y   dy  dx
;;    ....D..
;; dx .     .
;;    A     . dy
;;    .     .
;; dy .     C
;;    .     . dx
;;    ..B....
;;    dx  dy
;; ```
;;
;; Once again, at the end we check if there are any trees at those coordinates. [4]

(part-2 example-data)
(part-2 data)



#_
(defn part-2-diagonals [trees]
  (aoc/do-count
   [[ax ay :as a] trees
    [bx by :as b] trees
    :let [dx (- bx ax)
          dy (- by ay)
          dd (- dx dy)]
    :when (and (pos? dx)
               (not (neg? dy))
               (zero? (rem dd 2)))
    :let [d (quot dd 2)
          x [(- bx d) (- ay d)]
          y [(+ ax d) (+ by d)]]
    :when (and (trees x)
               (trees y))]))

#_
(part-2-diagonals data)






;; ## Both parts in one go
;;
;; As said in the note [2] above, the solution for Part 2 also contains all
;; non-rotated squares which give the solution for Part 1.
;; It means that with just a minimal change, we can get solutions for both parts
;; in one pass.


(defn all-squares [trees]
  (let [trees' (vec trees)]
    (for   ; [1]
     [[^long ax ^long ay] trees'
      [^long bx ^long by] trees'
      :let    [dx (- bx ax)
               dy (- by ay)]
      :when   (and (pos? dx)
                   (not (neg? dy)))
      :let    [c [(+ bx dy) (- by dx)]
               d [(+ ax dy) (- ay dx)]]
      :when   (and (trees c) (trees d))]
     dy))) ; [2]

;; The only change from the `part-2` function is that we use `for` instead of
;; `do-count` [1] and build a sequence of `dy` values for each square [2].\
;; This is needed so we can differentiate the non-rotated squares (where `dy`
;; is zero) from the rotated ones.

(defn solve [trees square-fn]
  (let [squares (square-fn trees)]
    [(aoc/count-if zero? squares)
     (count squares)]))

;; The [`aoc/count-if` function](https://narimiran.github.io/aoc-utils/aoc-utils.core.html#var-count-if)
;; is a helper function which counts only those elements which satisfy the
;; predicate. Similar to what `(count (filter ,,,))` would do.

(solve example-data all-squares)
(solve data all-squares)




;; ### Faster version
;;
;; In the above example we're having `square-fn` as an argument of the `solve`
;; function so we can switch from `all-squares` to some other, hopefully faster,
;; function which gives us a list of all squares from our grid.
;;
;; The first thing to change is to have a set of integers instead of a set
;; of points (each being an `[x y]` vector).
;; This will help when checking if points `c` and `d` are in the trees,
;; no need to hash a vector.

(defn pack [x y]
  (+ x (* 256 y)))

;; We'll also separate the coordinates of the trees in `xs` and `ys`.
;; Those will be `long-array`, as that offers faster lookups than a vector.\
;; The rest of the function follows the same logic as before.

(defn all-squares-faster [trees]
  (let [xs    (long-array (map first trees))
        ys    (long-array (map second trees))
        trees (set (map pack xs ys))
        len   (alength xs)]
    (loop [i 0
           j 0
           acc (transient [])]
      (cond
        (= i len) (persistent! acc)
        (= j len) (recur (inc i) 0 acc)
        :else
        (let [ax (aget xs i) , ay (aget ys i)
              bx (aget xs j) , by (aget ys j)
              dx (- bx ax)   , dy (- by ay)]
          (if-not (and (pos? dx)
                       (not (neg? dy)))
            (recur i (inc j) acc)
            (let [c (pack (+ bx dy) (- by dx))
                  d (pack (+ ax dy) (- ay dx))]
              (if (and (trees c) (trees d))
                (recur i (inc j) (conj! acc dy))
                (recur i (inc j) acc)))))))))


(solve example-data all-squares-faster)
(solve data all-squares-faster)


;; We've got the same result as before. Was it worth it?\
;; Let's see what [`criterium`](https://github.com/hugoduncan/criterium) says.
;;
;; ```clj
;; (c/quick-bench (solve data all-squares))
;; ```
;; ```
;; Evaluation count : 12 in 6 samples of 2 calls.
;;              Execution time mean : 73.278955 ms
;;     Execution time std-deviation : 20.201110 ms
;;    Execution time lower quantile : 60.573780 ms ( 2.5%)
;;    Execution time upper quantile : 100.011883 ms (97.5%)
;;                    Overhead used : 1.840772 ns)
;; ```
;;
;; ```clj
;; (c/quick-bench (solve data all-squares-faster))
;; ```
;; ```
;; Evaluation count : 24 in 6 samples of 4 calls.
;;              Execution time mean : 26.788481 ms
;;     Execution time std-deviation : 196.343605 µs
;;    Execution time lower quantile : 26.558319 ms ( 2.5%)
;;    Execution time upper quantile : 27.047448 ms (97.5%)
;;                    Overhead used : 1.840772 ns)
;; ```
;;
;; The code is uglier, but we got almost 3x performance boost
;; out of it.



;; ### Even faster
;;
;; Can we get even more performance if we also convert `trees`
;; into a `boolean-array`? Let's see.

(defn all-squares-even-faster [trees]
  (let [xs     (long-array (map first trees))
        ys     (long-array (map second trees))
        size   (inc (long (reduce max xs)))
        len    (alength xs)
        trees' (boolean-array (* size size))
        tree?  (fn [^long x ^long y]
                 (and (aoc/inside? size x y)
                      (aget trees' (+ x (* size y)))))]
    (dotimes [i len]
      (aset trees' (+ (aget xs i) (* size (aget ys i))) true))
    (loop [i 0
           j 0
           acc (transient [])]
      (cond
        (= i len) (persistent! acc)
        (= j len) (recur (inc i) 0 acc)
        :else
        (let [ax (aget xs i) , ay (aget ys i)
              bx (aget xs j) , by (aget ys j)
              dx (- bx ax)   , dy (- by ay)]
          (if-not (and (pos? dx)
                       (not (neg? dy)))
            (recur i (inc j) acc)
            (let [cx (+ bx dy) , cy (- by dx)
                  ex (+ ax dy) , ey (- ay dx)]
              (if (and (tree? cx cy) (tree? ex ey))
                (recur i (inc j) (conj! acc dy))
                (recur i (inc j) acc)))))))))


(solve example-data all-squares-even-faster)
(solve data all-squares-even-faster)

;; ```clj
;; (c/quick-bench (solve data all-squares-even-faster))
;; ```
;; ```
;; Evaluation count : 48 in 6 samples of 8 calls.
;;              Execution time mean : 14.217106 ms
;;     Execution time std-deviation : 26.052089 µs
;;    Execution time lower quantile : 14.188040 ms ( 2.5%)
;;    Execution time upper quantile : 14.248226 ms (97.5%)
;;                    Overhead used : 1.811045 ns)
;; ```
;;
;; Another 2x boost on top of the previous one.





;; ## Conclusion
;;
;; This one might be nice to make some visualizations and/or animations.
;; Currently I don't have the time, but maybe at some later point.
;;
;; Today's highlights:
;; - `aoc/do-count`: count elements which satisfy a predicate



^:kindly/hide-code
(defn -main [input]
  (let [data (parse-data input)]
    (solve data all-squares-even-faster)))
