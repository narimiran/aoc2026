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
;; farthest away:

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

(defn part-2 [grids f]
  (reduce * (pmap f grids)))

(part-2 example-data solve-grid)
(part-2 data solve-grid)






;; ## Need for Speed
;;
;; After completing all 12 days, this task is the only one sticking out by its
;; slowness (~500 ms on my machine) and this is something I cannot accept
;; without a fight.
;;
;; Having `max-dist` as the heuristic is a nice and reasonable one. The most
;; solutions I've seen use it. It underestimates (which is necessary for it
;; to work correctly) the number of steps still needed to come to the shelters,
;; but it gives us a relatively good idea which states should be prioritized
;; over others.
;;
;; Compare the number of states explored for the three grids in our example
;; if we had no heuristic at all (regular BFS), if the heuristic was Manhattan
;; distance of the farthest bot, or `max-dist` which uses the number of
;; steps needed to come to the shelter of the farthest bot:
;;
;; ```
;; BFS         2525   9417   26133
;; Manhattan   1300   1075   18919
;; max-dist     177    281    3591
;; ```
;;
;; This is a very nice reduction in the number of states we explore, but
;; the real input has larger maps and we have to explore many more states.
;; For the last grid in my input, the number of explored states is
;; over 150.000, and that's with `max-dist`!
;;
;; Can we find an even better heuristic?
;;
;; After thinking a while about `max-dist` and what would be some way to
;; improve it to give a better estimate of the states which are closer to the
;; solution, it dawned on me: what if we could tell how many steps it would
;; take for ***two*** farthest robots to come to their shelters?
;;
;; If it sounds easy, then we're not thinking about the same thing. Don't just
;; take two largest distances and do something with those values.
;; Take the two farthest bots and calculate how many steps it would take to
;; move them ***together*** to their shelters.
;;
;; This took quite a lot of time and effort to get it right and fast. My initial
;; implementation solved the task way slower than the original solution,
;; because creating the heuristic took more time than solving the grids.
;; But the potential was definitely there (solving the grids became faster),
;; so I explored it a bit more and tried to extract performance wherever I could.
;;
;; This is the (final) idea, roughly:\
;; For every grid, we will pre-calculate the steps needed to take _every pair_
;; of robots to their shelters from _every single possible combination_ of their
;; positions. (You're getting the idea why this was slow.)\
;; Then, when solving the grid, when we reach some state, we'll find two
;; farthest robots and then lookup in the pre-calculated values how many
;; moves it would take to bring them to their shelter to give us our heuristic.
;;
;; To make this fast(er), as many as possible things should be defined as
;; (unboxed) integers, there will be `long-array`s and Java's data structures.





;; ### Code
;;
;; For every subgrid we'll extract several pieces of information, one of which
;; is knowing which cells are reachable from which direction:

(defn flood [walls start]
  (aoc/dfs {:start start
            :walls walls
            :nb-func neighbours
            :return :seen}))

(defn subgrid-info [walls shelter]
  (let [cells (vec (sort (flood walls shelter)))
        idx   (zipmap cells (range))]
    {:len     (count cells)
     :idx     idx
     :shelter (idx shelter)
     :moves   (mapv (fn [direction]
                      (long-array (map #(idx (- % direction) -1) ; [1]
                                       cells)))
                    offsets)}))

;; Notice the minus at [1]: we want to know _from_ which `direction` we can
;; reach a cell.

;; Next, for every pair of subgrids/bots, we need to extract the information about
;; every combination of positions that can lead to the solution.
;; We'll start at our `goal` (when both robots are in their shelters) and
;; work backwards for all four possible instructions at every state.\
;; Here it is crucial to be fast and efficient. I've seen just one wrong step
;; (e.g. a boxed integer) leading to 50% (or even more) worse total execution time.

(defn pair-table [walls sh-a sh-b]
  (let [{moves-a :moves, indices-a :idx
         shelter-a :shelter, len-a :len} (subgrid-info walls sh-a)
        {moves-b :moves, indices-b :idx
         shelter-b :shelter, len-b :len} (subgrid-info walls sh-b)
        len-a (long len-a)
        len-b (long len-b)
        ^longs distances (long-array (* len-a len-b) -1)
        queue (java.util.ArrayDeque.)
        visit! (fn [^long i' ^long j' ^long dist]
                 (when (and (>= i' 0) (>= j' 0))
                   (let [bots' (+ i' (* len-a j'))]
                     (when (neg? (aget distances bots')) ; [1]
                       (aset distances bots' dist)
                       (.add queue bots')))))
        goal (+ shelter-a (* len-a shelter-b))]
    (aset distances goal 0)                              ; [2]
    (.add queue goal)
    (loop []
      (when-some [bots (.poll queue)]
        (let [bots (long bots)
              i  (rem bots len-a)
              j  (quot bots len-a)
              d' (inc (aget distances bots))]
          (dotimes [dir 4]
            (let [opp (bit-xor dir 1) ; the opposite direction
                  moved-a  (aget ^longs (nth moves-a dir) i)            ; [3]
                  moved-b  (aget ^longs (nth moves-b dir) j)
                  stayed-a (if (neg? (aget ^longs (nth moves-a opp) i)) ; [4]
                             i -1)
                  stayed-b (if (neg? (aget ^longs (nth moves-b opp) j))
                             j -1)]
              (visit! moved-a  moved-b  d')
              (visit! moved-a  stayed-b d')
              (visit! stayed-a moved-b  d')
              (visit! stayed-a stayed-b d'))))
        (recur)))
    (fn [bot-a bot-b]
      (aget distances (+ (long (indices-a bot-a))
                         (* len-a (long (indices-b bot-b))))))))        ; [5]


;; When exploring a state, if we haven't seen it before [1] we record its
;; `dist`ance to the solution and add it go the queue.\
;; The starting point is both robots at their shelter. [2]
;;
;; There are two possibilities how a robot has reached the current position.
;; It could have moved to it from a previous position [3], or it was already
;; here and the move in that direction was blocked [4].
;; Both can be valid at the same time.\
;; For example, consider three horizontal positions `abc`. If the direction
;; of movement is to the right and the robot is at position `b`, it could
;; either come from `a` or it was already at `b` and the position `c` is a wall.
;;
;; Once we're done populating the `distances` array, we return a function
;; which gives us the distance to the shelters for any two positions of our
;; two robots (in those two subgrids). [5]
;;
;; To make a general heuristic, working for any two subgrids, we need to do
;; the above for all combinations of subgrids:

(defn make-heuristic
  [walls robots shelters]
  (let [dists  (find-distances walls shelters)
        n      (count robots)
        combos (into {} (for [i (range n)
                              j (range (inc i) n)]
                          [[i j] (pair-table walls (shelters i) (shelters j))]))]
    (fn [bots]
      (let [ds    (mapv dists bots)
            [i j] (->> (range n)
                       (sort-by ds >)
                       (take 2)
                       sort)] ; have to keep i < j
        ((combos [i j]) (bots i) (bots j))))))

;; Similar to the above. We pre-populate the `combos` and then return a function
;; which can give us the heuristic for any state of the robots: picking two
;; farthest away and seeing in the `combos` table what is the score for these
;; two robots at their current locations.
;;
;; With that out of the way, we can finaly solve the grid. The function
;; is basically the same as before, just the heuristic has changed:

(defn solve-grid-2 [{:keys [walls robots shelters]}]
  (let [robots    (vec (sort (seq robots)))
        shelters  (vec (sort (seq shelters)))
        h (make-heuristic walls robots shelters)]
    (aoc/a-star {:start     robots
                 :end       shelters
                 :nb-func   #(new-states walls %)
                 :heuristic h
                 :return    :steps})))


(part-2 example-data solve-grid-2)
(part-2 data solve-grid-2)

;; Still the same result.\
;; Let's compare the states explored. First, the example data:
;;
;; ```
;; BFS         2525   9417   26133
;; Manhattan   1300   1075   18919
;; max-dist     177    281    3591
;; bot-pairs     57    112     475
;; ```

;; Nice improvements, but for the real input is even nicer:

;; ```
;; BFS        (not possible to solve in a reasonable time)
;; Manhattan   151975  2164505  1379273  338231  1196122
;; max-dist     16074    77042    69049   38983   156992
;; bot-pairs     1741    17955     2843    3469     1568
;; ```
;;
;; I'm very glad to see that all this trouble wasn't for nothing. These
;; are very impressive numbers, IMO.
;;
;; Let's compare the execution times with
;; [`criterium`](https://github.com/hugoduncan/criterium):


;; ```clj
;; (c/quick-bench (part-2 data solve-grid))
;; ```
;; ```
;; Evaluation count : 6 in 6 samples of 1 calls.
;;              Execution time mean : 525.123614 ms
;;     Execution time std-deviation : 24.832905 ms
;;    Execution time lower quantile : 496.345682 ms ( 2.5%)
;;    Execution time upper quantile : 554.305843 ms (97.5%)
;;                    Overhead used : 1.657576 ns)
;; ```
;;
;; ```clj
;; (c/quick-bench (part-2 data solve-grid-2))
;; ```
;; ```
;; Evaluation count : 12 in 6 samples of 2 calls.
;;              Execution time mean : 104.691271 ms
;;     Execution time std-deviation : 14.019941 ms
;;    Execution time lower quantile : 90.575768 ms ( 2.5%)
;;    Execution time upper quantile : 125.110077 ms (97.5%)
;;                    Overhead used : 1.657576 ns)
;; ```
;;
;; Five times faster!!





;; ## Conclusion
;;
;; A* is rarely needed for AoC tasks, but on those rare occasions when it is
;; needed - it is absolutely crucial.\
;; Coming up with a good heuristic reaps noticeable benefits.
;;
;; Today's highlights:
;; - `aoc/traverse`: your trusty path-finding buddy. `aoc/bfs` and `aoc/a-star`
;;   are implemented as `traverse`, just with a different underlying collection
;;   (queue vs priority-map).



^:kindly/hide-code
(defn -main [input]
  (let [data (parse-data input)]
    [(part-1 data)
     (part-2 data solve-grid-2)]))
