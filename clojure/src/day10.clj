^:kindly/hide-code
(ns day10
  {:title "Icy Expanse"
   :url "https://adventofcode.com/2026/day/10"
   :highlights "aoc/traverse"
   :remark "A star is born."}
  (:require [aoc-utils.core :as aoc]))




;; # Day 10: Icy Expanse
;;
;; We're at a frozen lake and we need to take the robots (`@`) to their
;; shelters (`S`). The map of this area looks like this:


(def example
  "###################
#@#...#@....#@....#
#.#.#.#.###.#.#####
#...#.#.#.#.#.#...#
#.#####.#.#.#.#.#.#
#....S#...#S#...#S#
###################

#########################
#@..#.#@....#@..#.#@....#
#.###.#.#####.#.#.#####.#
#.....#.#...#.#.#.#.#...#
#####.#.#.###.###.#.#.###
#....S#....S#....S#....S#
#########################

#########################
#@..#...#@....#.#@......#
#.#.#.#.#.#####.#.#.#####
#.#...#.#.#.....#.#.....#
#.#######.#.###.#.#####.#
#...#...#.#...#.#.#...#.#
#.#.#.###.###.#.#.###.#.#
#.#....S#.....#S#...#..S#
#########################")

;; Notice that each robot is in its own enclosed area, it can't escape and
;; we won't have to check if it is inbounds.





;; ## Input parsing
;;
;; There are multiple grids in each input, separated by blank lines. There's
;; [`aoc/parse-paragraphs`](https://narimiran.github.io/aoc-utils/aoc-utils.core.html#var-parse-paragraphs)
;; for that.
;;
;; To convert these character into some useful grids, we have another helper
;; function. There is a "regular" version which keeps `[x y]` coordinates, and
;; there is a "hashed" version which converts each position into an `x + m*y`
;; integer. We'll use the latter version
;; ([`aoc/create-hashed-grid`](https://narimiran.github.io/aoc-utils/aoc-utils.core.html#var-create-hashed-grid))
;; to give us a bit of performance later and extract the coordinates of
;; walls, robots and shelters from each grid.

(def ^:const mult 100)

(defn parse-grid [lines]
  (aoc/create-hashed-grid lines
                          {\# :walls \@ :robots \S :shelters}
                          mult))

(defn parse-data [input]
  (->> (aoc/parse-paragraphs input)
       (mapv parse-grid)))

(def example-data (parse-data example))
(def data (parse-data (aoc/read-input 10)))





;; ## Part 1
;;
;; Part 1 is easy: for each bot-shelter pair in each grid, we need to calculate
;; the number of steps the robot needs to reach the shelter.
;;
;; We'll use our cool friend we met in [day 6 solution](day06.html):
;; [`aoc/bidi-bfs`](https://narimiran.github.io/aoc-utils/aoc-utils.core.html#var-bidi-bfs).
;;
;; Since we encoded our coordinates as `x+100*y`, we cannot use the default
;; function for four neighbours of a `[x y]` point, we need to specify `:nb-func`
;; ourselves.


(defn neighbours [^long p]
  [(inc p) (dec p) (+ p mult) (- p mult)])

(defn steps [walls bot shelter]
  (aoc/bidi-bfs {:start bot
                 :end shelter
                 :nb-func neighbours
                 :walls walls}))


;; Now we need to do that for all robot-shelter pairs in a grid.\
;; Since the pairs have increasing x-coordinates, we can just sort them to get
;; them in order (they came in as IntSets: that's why we need that extra `seq`),
;; and then use the [`zipmap` function](https://clojuredocs.org/clojure.core/zipmap)
;; to get each pair.

(defn grid-steps [{:keys [robots shelters walls]}]
  (let [bots     (sort (seq robots))
        shelters (sort (seq shelters))]
    (aoc/sum-map (fn [[bot shelter]]
                   (steps walls bot shelter))
                 (zipmap bots shelters))))

;; To get the result for Part 1, we need to multiply the results of the function
;; above for each grid.

(defn part-1 [grids]
  (aoc/prod-map grid-steps grids))


(part-1 example-data)
(part-1 data)





;; ## Part 2
;;
;; In Part 2 we need to send the same move instructions to all robots on the
;; same grid.\
;; It is still a path-finding problem, but now we need to consider the positions
;; of _all_ robots for every move. And the potential "neighbours" of a current
;; state are states where _all_ robots move in the same directions (some of
;; them might hit the wall and stay where they were).
;;
;; The possible candidates space is huge and we need something a bit more smarter
;; than BFS for it to not explode in our faces.
;; Enter the [A* algorithm](https://en.wikipedia.org/wiki/A*_search_algorithm).
;;
;; For it to work well, we need a good heuristic so that (what we claim to be)
;; the best candidates are picked first, so we can find the solution
;; as soon as possible.\
;; In this case, we can calculate how far each robot is to its shelter. We'll
;; prioritize the states where the largest distance is minimal.
;;
;; We'll once again walk through each maze of a grid, and we'll return how
;; far each walkable point is from a shelter.\
;; Now we need to use the regular
;; [`aoc/bfs` function](https://narimiran.github.io/aoc-utils/aoc-utils.core.html#var-bfs)
;; without `:end` key: we want it to explore _all_ points, and to return
;; `:costs`:

(defn dist-to-end [walls shelter]
  (aoc/bfs {:start shelter
            :walls walls
            :nb-func neighbours
            :return :costs}))

;; There are multiple shelters per grid, so we do this for all of them, and
;; then concatenate all the results in a single map:

(defn find-distances [walls shelters]
  (into {} (map #(dist-to-end walls %)) shelters))


;; ----
;;
;; The next one to implement is the movement of the bots.\
;; For each `offset` we try to move all the bots. If some of them hit a wall
;; in that attempt, those robots stay where they were. Other robots freely move
;; into the new position.

(defn move-bots [walls bots ^long offset]
  (mapv (fn [^long bot]
          (let [bot' (+ bot offset)]
            (if (walls bot') bot bot')))
        bots))


;; To get all possible new states, we move the bots in all four offsets:

(def offsets [-1 1 (- mult) mult])

(defn new-states [walls bots]
  (mapv #(move-bots walls bots %) offsets))


;; Our heuristic will be the distance from the shelter of the robot which is
;; furthest away:

(defn max-dist [distances bots]
  (let [n (count bots)]
    (loop [i 0
           res 0]
      (if (= i n)
        res
        (recur (inc i)
               (max res (long (distances (nth bots i)))))))))

;; Now we have everything we need to run the A* algorithm on our grid:

(defn solve-grid [{:keys [walls robots shelters]}]
  (let [distances (find-distances walls shelters)
        robots    (vec (sort (seq robots)))
        shelters  (vec (sort (seq shelters)))]         ; [1]
    ;; (aoc/sum-map distances robots)                  ; [2]
    (aoc/a-star {:start     robots
                 :end       shelters                   ; [3]
                 :nb-func   #(new-states walls %)
                 :heuristic #(max-dist distances %)
                 :return    :steps})))

;; Once again we need to sort the robots and shelters [1] to have them in
;; the correct order.\
;; If we haven't solved Part 1 already differently, we could do it here:
;; we have the distances from the shelters for all the positions, including
;; the ones the robots are starting from. [2]\
;; The end is reached when all robots are in their shelters. [3]

;; We need to do this for all grids. Since there are lots of candidates to
;; explore (even with A*), we'll solve the grids in parallel with the
;; [`pmap` function](https://clojuredocs.org/clojure.core/pmap):

(defn part-2 [grids]
  (reduce * (pmap solve-grid grids)))

(part-2 example-data)
(part-2 data)





;; ## Conclusion
;;
;; A* is rarely needed for AoC tasks, but on those rare occasions when it is
;; needed - it is absolutely crucial.
;;
;; Today's highlights:
;; - `aoc/traverse`: your trusty path-finding buddy. `aoc/bfs` and `aoc/a-star`
;;   are implemented as `traverse`, just with a different underlying collection
;;   (queue vs priority-map).



^:kindly/hide-code
(defn -main [input]
  (let [data (parse-data input)]
    [(part-1 data)
     (part-2 data)]))
