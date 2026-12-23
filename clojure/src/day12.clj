^:kindly/hide-code
(ns day12
  {:title "Unfathomable Workshop"
   :url "https://adventofcode.com/2026/day/12"
   :highlights "pmap"
   :remark "The hardest one this year?"}
  (:require [aoc-utils.core :as aoc]))




;; # Day 12: Unfathomable Workshop
;;
;; Our train is at its last stop: Santa's workshop. It has several rooms,
;; which have several rooms, which have several rooms, which...\
;; Better look for yourself:

(def example
  "Room \"T\":

92tt9
2929t
TTt2T
ttt29
99t9t

##.##
##..#
..#..
#...#
##.##


Room \"t\":

t9tt9
9t2tt
t9t9t
tt22t
9tt29

##.##
##..#
..#..
#..##
##.##


Room \"9\":

92229
ttt9t
t2ttt
t9t29
9tt9t

##.##
###.#
..#..
#.###
##.##


Room \"2\":

92299
222t2
222t2
9t222
29229

##.##
#..##
..#..
##..#
##.##")





;; ## Input parsing
;;
;; The plan is to split the input on blank line(s), and then each room
;; is three paragraphs long. We'll use the
;; [`partition` function](https://clojuredocs.org/clojure.core/partition)
;; to group all information about a room together, and then parse each room.
;;
;; From the room's `mund`ane mode we'll extract the positions of walls (`#`)
;; and the `size` of the room, nothing else is needed.
;; We keep the room's `rec`ursive mode as it is.\
;; By inspecting the input, we see that each room has four `doors`, right
;; in the middle of each side. We'll keep those doors as potential `exits` too:

(defn parse-room [[room rec mund]]
  (let [id (String/.charAt (peek room) 6)
        {:keys [size walls]} (aoc/create-grid mund {\# :walls})
        mid (quot size 2)
        doors [[mid 0] [0 mid] [mid (dec size)] [(dec size) mid]]]
    {:id id
     :rec rec
     :size size
     :walls walls
     :doors doors
     :exits (set doors)}))

(defn parse-data [input]
  (->> input
       aoc/parse-paragraphs
       (partition 3)
       (mapv parse-room)))

(def example-data (parse-data example))
(def data (parse-data (aoc/read-input 12)))
(def room-T (first example-data))

room-T



;; ## Solution
;;
;; We need to recursively expand room `T` nine times and then calculate how
;; many steps it takes to go from the left door to the right door.
;;
;; We'll do it from inside out, calculating the number of steps after the
;; last expansion, and then work backwards.
;;
;; For each room, we will calculate how many steps it takes from every door
;; to all other reachable doors.
;; When parsing the rooms, we've put the doors in the specific order,
;; starting from the top and going anti-clockwise:
;; top, left, bottom, right. We'll always keep this order, e.g. for
;; neighbours too:

(def nbs [[0 -1] [-1 0] [0 1] [1 0]])




;; ### Mundane mode

;; The `initial-room-costs` for each room can be calculated from its mundane mode.
;; For each starting door, we'll run BFS until it reaches all available points:
;; from its `:costs` we can find how many steps it takes to reach all other
;; reachable doors:

(defn initial-room-costs [{:keys [size walls doors]}]
  (reduce
   (fn [acc entry]
     (let [costs (aoc/bfs {:start (doors entry)
                           :size size
                           :walls walls
                           :return :costs})]
       (reduce (fn [acc exit]
                 (if-let [cost (costs (doors exit))]
                   (-> acc
                       (aoc/assoc-2 entry exit cost)
                       (aoc/assoc-2 exit entry cost))
                   acc))
               acc
               (range (inc entry) 4))))
   {}
   (range 3)))

;; If you've noticed the
;; [`aoc/assoc-2` function](https://narimiran.github.io/aoc-utils/aoc-utils.core.html#var-assoc-2)
;; used above, it is a slightly faster version of Clojure's
;; [`assoc-in`](https://clojuredocs.org/clojure.core/assoc-in).

;; Let's see the initial costs of the `T` room of our example:

(initial-room-costs room-T)

;; Read it like this: from the top door (`0`) we can reach the left door (`1`)
;; in 8 steps, the bottom door (`2`) in 6 steps, and the right door (`3`)
;; in 4 steps. Etc.

;; We do that for all the doors and keep the results in a map:

(defn initial-costs [rooms]
  (into {}
        (map (fn [room]
               [(:id room) (initial-room-costs room)]))
        rooms))

(initial-costs example-data)

;; For rooms `t` and `2` we can notice we can only move "diagonally" (`\` and `/`,
;; respectively), and room `9` is basically a wall: there are no paths through it.
;;
;; Ok, those are our initial costs, and now it's time to switch to the
;; recursive mode.





;; ### Recursive mode
;;
;; Once again, we'll calculate the costs for each `entry`-`exit` pair of
;; doors for each room, but here things get a bit more complicated.\
;; At each position there's a "room below". Fortunately, we've just
;; calculated the cost of moving at that level below, and we also know the
;; possible movement directions based on the doors we can reach from the
;; current position.
;;
;; Having paths with different costs calls for the
;; [Dijkstra's algorithm](https://en.wikipedia.org/wiki/Dijkstra's_algorithm).
;; We need to track not only the current position, but also which `side`
;; we're at.

(defn traverse-room [costs {:keys [rec doors exits]} entry exit-ids]
  (let [start (doors entry)
        ends (into {}
                   (map (fn [id] [(doors id) id]))
                   exit-ids)
        len (count ends)
        wrong-exits (reduce disj exits (keys ends))]       ; [1]
    (loop [stack (list [start entry 0])                    ; [2]
           seen  (transient #{})
           found {}]
      (if-let [[[x y :as curr] side steps] (peek stack)]
        (let [room (nth (nth rec y) x)                     ; [3]
              curr-costs ((costs room) side)]              ; [4]
          (if-let [exit-id (ends curr)]
            (let [found' (assoc found exit-id
                                (+ steps
                                   (curr-costs exit-id)))] ; [5]
              (if (= (count found') len)                   ; [6]
                found'
                (recur (pop stack) (conj! seen curr) found')))
            (let [stack' (reduce-kv
                          (fn [stack' side' cost']
                            (let [[dx dy] (nbs side')
                                  nxt [(+ x dx) (+ y dy)]]
                              (cond-> stack'
                                (not (or (seen nxt)
                                         (wrong-exits nxt)))  ; [7]
                                (conj [nxt
                                       (rem (+ side' 2) 4)    ; [8]
                                       (+ steps cost' 1)])))) ; [9]
                          (pop stack)
                          curr-costs)]
              (recur stack' (conj! seen curr) found))))
        found))))

;; We might reach exits we're not currently looking for [1] so we'll
;; ignore [8] those.
;; Since there's only one path between two doors, it doesn't matter if we
;; use stack instead of queue. [2]
;;
;; Once we get the "room below" [3], we extract the costs from the current
;; `side` to all other possible exits. [4]
;;
;; If we're at the room that has the exit we're looking for, we still need
;; to calculate the cost of going from the current side to the exit, and
;; add it to the steps so far. [5]\
;; If we've found all exits we're looking for, we can exit early [6],
;; otherwise we continue our search.
;;
;; When adding the neighbours to our stack, we must also switch the side we're
;; at. If we exit on the right, we enter on the left, etc. [8]\
;; There's one extra step needed when going from room to room. [9]


;; ----
;;
;; Now we need to do that for all `combinations` of doors for each room.
;; Since it takes the same amount of steps to reach `A` from `B` as it does
;; to reach `B` from `A`, there are only six unique combinations of our
;; four doors:

(defn combinations [n]
  (vec (for [a (range n)
             b (range n)
             :while (not= a b)]
         [a b])))

(def combos (combinations 4))

combos



;; Time to `traverse-room` for all the door `combos` and get new costs of
;; traversing a room at this level:

(defn new-room-costs [costs room]
  (let [room-costs (costs (:id room))]
    (reduce-kv (fn [costs' start pairs]
                 (reduce-kv (fn [costs' end steps]
                              (-> costs'
                                  (aoc/assoc-2 start end steps)
                                  (aoc/assoc-2 end start steps)))
                            costs'
                            (traverse-room costs room start
                                           (map second pairs))))
               {}
               (->> combos
                    (filter #(get-in room-costs %)) ; [1]
                    (group-by first)))))


;; If there wasn't a passageway between two doors at the level below, it won't
;; exist here either, so we explore only those which exist. [1]

;; For example, let's see what we get for our `room-T` just after we've done
;; the mundane step:

(let [init-costs (initial-costs example-data)]
  (new-room-costs init-costs room-T))

;; It takes 40 steps from the left door (`1`) to the right door (`3`). This
;; is exactly what is says in the task. We're almost done!
;;
;; Now we need to do that for all rooms. Since every room is independent, we
;; can use the [`pmap` function](https://clojuredocs.org/clojure.core/pmap)
;; to do it in parallel:

(defn new-costs [costs rooms]
  (zipmap (map :id rooms)
          (pmap #(new-room-costs costs %) rooms)))

(let [init-costs (initial-costs example-data)]
  (new-costs init-costs example-data))


;; Finally, to solve the task, we need to do this recursive expansion nine
;; times:

(defn solve [rooms]
  (loop [level 9
         costs (initial-costs rooms)]
    (if (zero? level)
      (get-in costs [\T 1 3]) ; [1]
      (recur (dec level)
             (new-costs costs rooms)))))

;; Once the expansion is done, we need to know for the room `T` how many
;; steps are between doors `1` and `3` [1].


(solve example-data)
(solve data)







;; ## Conclusion
;;
;; I need to revisit the previous tasks to be sure, but at this point this feels
;; like the hardest task this year to understand what's going on and what we
;; need to do to solve it.
;;
;;
;; Today's highlights:
;; - `pmap`: map a function in parallel



^:kindly/hide-code
(defn -main [input]
  (let [data (parse-data input)]
    (solve data)))
