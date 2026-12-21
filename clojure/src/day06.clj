^:kindly/hide-code
(ns day06
  {:title "Obscured Airfield"
   :url "https://adventofcode.com/2026/day/6"
   :highlights "reduced"
   :remark "Peeling an onion."}
  (:require [aoc-utils.core :as aoc]
            [clojure.set :as set]))




;; # Day 6: Obscured Airfield
;;
;; We're at an airfield and need to help elves install a new light system.
;; It is a _square_ grid of lights connected orthogonally.\
;; We have instructions on how to connect the lights which looks like this:

(def example "7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3")





;; ## Input parsing
;;
;; From each line we need to extract all natural integers, i.e. we'll ignore
;; the `-` sign.\
;; To do that for all input lines, we can pass `:nats` to the
;; [`aoc/parse-lines` function](https://narimiran.github.io/aoc-utils/aoc-utils.core.html#var-parse-lines):


(aoc/parse-lines example :nats)

;; This is usable. The first element in each vector is a light, and the remaining
;; elements are the lights it connects to.\
;; Let's create those connections:

(defn create-connections [lights]
  (reduce (fn [acc [n & others]]              ; [1]
            (reduce (fn [acc o]
                      (-> acc
                          (update n conj o)
                          (update o conj n))) ; [2]
                    acc
                    others))
          {}
          lights))

;; For each light vector, we immediately destructure it into the light `n` and
;; all `others`. [1]\
;; The connections are mutual, so we add every other light `o` to the neighbours
;; of `n`, and we add `n` to the neigbhours of each `o`.


(defn parse-data [input]
  (-> input
      (aoc/parse-lines :nats)
      create-connections))


(def example-connections (parse-data example))
(def connections (parse-data (aoc/read-input 6)))
example-connections





;; ## Part 1
;;
;; In Part 1 we need to find the center of our grid.
;;
;; There are different possible approaches here. The first one that came to my
;; mind is to "peel an onion" (but, hopefully, without tears).
;; We'll remove the elements of the grid from the outside, until there is just
;; one element left.
;;
;; The elements on the outside have either 2 (corners) or 3 (along the outer edge)
;; neighbours, i.e. only the inner lights have 4 neighbours.

(defn eliminate-outer [connections]
  (let [inner (reduce-kv (fn [acc k vs]
                           (cond-> acc
                             (< (count vs) 4) (dissoc k)))
                         connections
                         connections)]
    (update-vals inner #(filterv inner %)))) ; [1]

;; After we've filtered the connections to keep only those with 4 neighbours,
;; we also need to remove now-peeled-off lights from the list of neighbours for
;; each remaining light. [1]


;; To solve Part 1 we repeat that process until there's only one element left:

(defn part-1 [connections]
    (loop [conns connections]
      (if (= 1 (count conns))
        (ffirst conns)         ; [1]
        (recur (eliminate-outer conns)))))

;; At the end, the `conns` map will contain only one key-value pair: a light
;; and its neighbours (an empty list). To extract the light from it, we can use
;; the [`ffirst` function](https://clojuredocs.org/clojure.core/ffirst). [1]

(part-1 example-connections)
(part-1 connections)





;; ## Part 2
;;
;; The Clojure code  must be written bottom-up, but let's try to explain the
;; general idea top-down before diving into the code.
;;
;; We are given the coordinates for three points and we need to find a coordinate
;; of a fourth one (ID 2026).\
;; Since the points are placed on a square grid, connected orthogonally
;; (no diagonals), we can use any path-finding algorithm to get the number of
;; steps it takes from point `A` to point `X`. This is their Manhattan distance,
;; i.e. `dx + dy`.\
;; If we only know the coordinates of the point `A` and we calculate the Manhattan
;; distance from `A` to `X`, we then know that `X` is somewhere on the "circle"
;; of radius `dx + dy` centered at `ax,ay`. The word 'circle' is in quotes
;; because it is shaped more like a diamond. For example, for the radius of 4:
;;
;; ```
;;                  ×       (ax, ay-4)
;; (ax-1, ay-3)    × ×
;;                ×   ×     (ax+2, ay-2)
;; (ax-3, ay-1)  ×     ×
;;              ×   A   ×   (ax+4, ay)
;; (ax-3, ay+1)  ×     ×
;;                ×   ×     (ax+2, ay+2)
;; (ax-1, ay+3)    × ×
;;                  ×       (ax, ay+4)
;; ```

;; So, where exactly, out of those 16 possible locations, is our unknown point `X`?
;; We need to do the same with more points of known coordinates. The point `X`
;; will be at the intersection of those "circles".\
;; Let's say we know the coordinates of a point `B`, and we get that `X` is
;; somewhere on a circle of radius 2 around it. Now our situation looks like this:
;;
;; ```
;;              .   ×
;;             . . × ×
;;            . B ÷   ×
;;             . ÷     ×
;;              ÷   A   ×
;;               ×     ×
;;                ×   ×
;;                 × ×
;;                  ×
;; ```
;;
;; The point `X` needs to be on both of those "circles", i.e. it can only be
;; somewhere on the points marked with `÷` where those two circles overlap.\
;; We continue with this approach until there's only one possible coordinate
;; left for the point `X`.
;;
;; In our task we're given 3 lights with known coordinates, but from them we
;; cannot determine the exact location of the light with ID 2026.\
;; But there are other lights for which these three known points is enough to
;; calculate their exact position.
;; We'll try to find one such light, and as soon we know its position (4th known light),
;; we'll retry calculating the position of the "light 2026".\
;; If we're not successful, let's find another light for which we can determine
;; its position, and when we find it (5th known light),
;; let's retry finding "light 2026" with those 5 known lights, etc.
;;
;; ----
;;
;; _A little less conversation, a little more action please!_
;;
;; Ok, that's the general idea. Now we can build everything bottom-up.


(defn calc-dist [connections start end]
  (aoc/bidi-bfs {:start start
                 :end end
                 :nb-func connections}))

;; [Yesterday](day05.html) we've met a very powerful `aoc/bfs`, and today its
;; time for its less-powerful-but-faster (and cooler?) cousin
;; [`aoc/bidi-bfs`](https://narimiran.github.io/aoc-utils/aoc-utils.core.html#var-bidi-bfs).\
;; This is a function which I wrote just before the start of AoC 2026 and it
;; provides a bidirectional BFS algorithm when we know both the starting and
;; the ending point, and we want to know the number of steps it takes to reach
;; from one to the other: exactly what we need here.
;;
;; We can verify on our example grid that it produces the correct Manhattan
;; distance between two points:

(calc-dist example-connections 1 7)


;; The next step is to make a set of all coordinates at `radius` away from
;; a known point:

(defn manhattan-circle [[ax ay] radius]
  (set (for [dx (range (- radius) (inc radius))
             :let [bx (+ ax dx)
                   dy (- radius (abs dx))]
             by [(- ay dy) (+ ay dy)]]
         [bx by])))

(sort (manhattan-circle [10 20] 2))


;; If we want to know possible coordinates of some `unknown` light, we first calculate
;; the distance from a known point, and then make a set of possible coordinates:

(defn possible-coordinates [connections [known pos] unknown]
  (let [radius (calc-dist connections known unknown)]
    (manhattan-circle pos radius)))


;; We calculate sets of possible coordinates of `unknown` from every `known-coord`,
;; and take their intersection:

(defn find-coord [connections known-lights unknown]
  (let [candidates (->> known-lights
                        (map #(possible-coordinates connections % unknown))
                        (reduce set/intersection))]
    (when (= 1 (count candidates)) ; [1]
      (first candidates))))

;; If there is only one `candidate` [1], we've found the coordinates of `unknown`.


(def example-lights
  {1 [11 20]
   2 [10 22]
   3 [12 20]})

(find-coord example-connections example-lights 7)

;; Great, it works for the example input!\
;; But for the real input we cannot get the result for ID `2026` immediately,
;; so we'll try to get the coordinates of lights with ID `4`, `5`, etc.
;; (we'll use [`iterate`](https://clojuredocs.org/clojure.core/iterate))
;; and when we find the exact coordinate of some light, we'll retry our luck
;; with `2026`:

(defn part-2 [connections known-lights target]
  (reduce (fn [lights id]
            (if-let [pos (find-coord connections lights id)]
              (let [coords' (assoc lights id pos)]
                (if-let [solution (find-coord connections coords' target)]
                  (reduced solution) ; [1]
                  coords'))
              lights))
          known-lights
          (iterate inc 4)))

;; When we find the `solution`, we can immediately exit with
;; [`reduced`](https://clojuredocs.org/clojure.core/reduced). [1]


(def known-lights
  {1 [47 30]
   2 [29 59]
   3 [56 35]})

(part-2 connections known-lights 2026)




;; ## Conclusion
;;
;; I really enjoyed solving this one!
;;
;; These two ideas are the first ones that came to my mind when I saw what we
;; need to do in each part.\
;; I was quite surprised when I saw that the majority of other solutions
;; I've seen for Part 2 were based on rotations and flips of the coordinate
;; system. To me, that felt like an overkill (especially since I initially thought
;; the three points will be enough to produce a unique solution, without any
;; need for more points) and I'm glad I stuck to my idea and managed to make it work.
;;
;; Today's highlights:
;; - `reduced`: immediately exit from a (possibly infinite) `reduce`



^:kindly/hide-code
(defn -main [input]
  (let [data (parse-data input)]
    [(part-1 data)
     (part-2 data known-lights 2026)]))
