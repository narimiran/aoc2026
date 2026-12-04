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
     [[ax ay] trees'
      [bx by] trees'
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
     [[ax ay] trees'
      [bx by] trees'                        ; [1]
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
     [[ax ay] trees'
      [bx by] trees'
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

(defn solve [trees]
  (let [squares (all-squares trees)]
    [(aoc/count-if zero? squares)
     (count squares)]))

;; The [`aoc/count-if` function](https://narimiran.github.io/aoc-utils/aoc-utils.core.html#var-count-if)
;; is a helper function which counts only those elements which satisfy the
;; predicate. Similar to what `(count (filter ,,,))` would do.

(solve example-data)
(solve data)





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
    (solve data)))
