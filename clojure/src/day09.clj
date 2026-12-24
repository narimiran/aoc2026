^:kindly/hide-code
(ns day09
  {:title "Peaceful Parlor"
   :url "https://adventofcode.com/2026/day/9"
   :highlights "constantly"
   :remark "Easier than I initially thought."}
  (:require [aoc-utils.core :as aoc]))





;; # Day 9: Peaceful Parlor
;;
;; We're at an ice cream parlor, but we can't get ice cream because their
;; soft serve machine is broken. But we can fix it!\
;; The mainboard is damaged and looks like this:

(def example
  "...#..
......
F...F.
L..7..
......
...#..")





;; ## Input parsing
;;
;; Another grid problem. We'll covert its 2D coordinates like this:

(def ^:const x+ 1)
(def ^:const x- -1)
(def ^:const y+ 150)
(def ^:const y- -150)

;; Each point is either an obstruction (`#`), a trace connecting to two
;; neighbouring traces, or a damaged trace (`.`) which potentially connects
;; in any direction.

(def dirs [x- x+ y- y+])
(def nbs (set dirs))

(def connections
  {\# #{}
   \| #{y- y+}
   \- #{x- x+}
   \F #{x+ y+}
   \7 #{x- y+}
   \L #{x+ y-}
   \J #{x- y-}
   \. nbs})


;; Every character in the input is a trace, we need to parse them all.
;; The [`aoc/create-hashed-grid`](https://narimiran.github.io/aoc-utils/aoc-utils.core.html#var-create-hashed-grid)
;; function needs a predicate to know which characters to parse. In this
;; case, we can use the [`constantly` function](https://clojuredocs.org/clojure.core/constantly),
;; to always return `true` for every character:

(defn parse-data [input]
  (-> input
      (aoc/parse-lines)
      (aoc/create-hashed-grid {(constantly true) :traces} y+)
      :traces
      (update-vals connections)))

(def example-data (parse-data example))
(def data (parse-data (aoc/read-input 9)))

example-data





;; ## Solutions
;;
;; Solutions for both parts are identical, except for a tiny extra detail needed
;; in Part 2.
;;
;; We need to figure out what is the original shape of the damaged traces.
;; We can do that by examining its neighbours and seeing if there's anything
;; that can(n't) be connected. For example (changing the letters of the traces
;; for a bit clearer unicode characters):
;;
;; ```
;; ·┌┐····     ┌─┐··
;; ·│A─┐··     │█C··
;; ·│B····     └─···
;; ·······     ·····
;; ```
;;
;; Consider point `A`. We can see it has connections from the top and from
;; the right, so the correct shape for it is `L`, connecting both those known
;; connections.\
;; Once we know point `A`, we can also solve point `B`. Nothing directly connects
;; to it, but two of its neighbours are _not_ connecting to it,
;; from the left and from the top. Meaning, it has to be an `F`, connecting to
;; the bottom and the right.
;;
;; Point `C` has only one known connection (up) and only one known non-connection
;; (left) and can't be solved in Part 1 (we need either two connections or two
;; non-connections) as it can be either a `|` (connecting up and down) or an `L`
;; (connecting up and right).\
;; In Part 2 we need to solve this one too, and turns out there is a rather simple
;; way to do it: if a point has one connection, we will follow the wire until we
;; come on the other side of it. The condition in Part 2 is that all wires
;; form a single connected circuit, i.e. there can't be any smaller closed
;; circuits. If the other end of the wire comes directly next to our starting
;; point, it means it _must not_ be connected there!\
;; In our example, if we follow the wire, we'll come directly below the point `C`,
;; meaning that `C` cannot be connected both up and down, as that would form
;; a closed circuit. That means that `C` can't connect neither left nor down,
;; and the solution for it is an `L`.

(defn follow-wire [grid ^long p ^long nb]
  (loop [old p
         curr (+ p nb)]
    (let [conns (grid curr)]
      (if (= 2 (count conns))
        (let [back (- old curr)
              fwd (cond
                    (and (not (= back x-)) (conns x-)) x-
                    (and (not (= back x+)) (conns x+)) x+
                    (and (not (= back y-)) (conns y-)) y-
                    (and (not (= back y+)) (conns y+)) y+)]
          (recur curr (+ curr (long fwd))))
        (- curr p)))))

;; For each not-yet-solved point we will count both the neighbours that
;; connect to it and the neighbours that are not connected to it.\
;; If the first set has two connections, we solved our point.
;; Otherwise, we remove the "can't connect" neighbours from the set of potential
;; connections of a current point. Additionally, in Part 2, if there is only
;; one connection, we follow the wire and remove the other end of it from
;; the potential connections. (If it ends somewhere away from the current point,
;; there's nothing to remove.)

(defn find-trace [grid ^long p part]
  (let [gp (grid p)
        [conns cant]
        (reduce (fn [[conns cant :as acc] ^long nb]
                  (let [q (+ p nb)
                        gq (grid q #{})]
                    (if (<= (count gq) 2)
                      (if (gq (- nb))
                        [(conj conns nb) cant]
                        [conns (conj cant nb)])
                      acc)))
                [#{} #{}]
                dirs)]
    (if (= 2 (count conns))
      conns
      (let [cant' (cond-> cant
                     (and (= part 2) (= (count conns) 1))
                     (conj (follow-wire grid p (first conns))))]
        (reduce disj gp cant')))))


;; Now we need to do that for all unknown (having more than two potential
;; connections) points in the grid:

(defn update-grid [grid part]
  (reduce-kv
   (fn [[g _ :as acc] loc c]
     (if (> (count c) 2)
       (let [c' (find-trace g loc part)]
         (if (= c c')
           acc
           [(assoc g loc c') true]))
       acc))
   [grid false]
   grid))

;; ...and repeat that process until there's nothing else to solve:

(defn repair [grid part]
  (loop [grid grid]
    (let [[grid' changed?] (update-grid grid part)]
      (if changed?
        (recur grid')
        grid))))

;; Once we're done, we need to calculate how many microseconds it would take
;; to print the whole grid, depending on the shapes of tiles and their position
;; on the grid:

(def times
  {#{} 0
   #{y- y+} 2
   #{x- x+} 3
   #{x+ y+} 5
   #{x- y+} 7
   #{x+ y-} 11
   #{x- y-} 13
   nbs 0})

(defn print-time [c x y]
  (* (times c) (+ (* 1000 x) y 1)))

(defn microseconds [grid]
  (reduce-kv (fn [acc pos c]
               (if (= 2 (count c))
                 (let [x (rem pos y+)
                       y (quot pos y+)]
                   (+ acc (print-time c x y)))
                 acc))
             0
             grid))

;; For Part 2, we just continue where Part 1 has stopped and solve the remaining
;; points with that additional task where we follow the wires:

(defn solve [grid]
  (let [g1 (repair grid 1)
        g2 (repair g1 2)]
    (mapv microseconds [g1 g2])))


(solve example-data)
(solve data)



#_#_#_#_#_
(require '[clojure.string :as str])

(def printable
  {#{} \█
   #{y- y+} \│
   #{x- x+} \─
   #{x+ y+} \┌
   #{x- y+} \┐
   #{x+ y-} \└
   #{x- y-} \┘
    nbs \·})

(defn- convert [grid]
  (update-keys grid (fn [pos]
                      [(rem pos y+) (quot pos y+)])))

(defn- line-length [grid]
  (inc (reduce max (keys (update-keys grid (fn [pos] (rem pos y+)))))))

(defn- debug [grid]
  (let [w (line-length grid)
        g (convert grid)]
    (println (str/join \newline
                       (for [y (range w)]
                         (apply str (for [x (range w)]
                                      (printable (g [x y])))))))))






;; ## Conclusion
;;
;; It turns out that Part 2 can be done quite easily, without any backtracking
;; or complicated algorithms.
;;
;; Today's highlights:
;; - `constantly`: function which always return the same value



^:kindly/hide-code
(defn -main [input]
  (let [data (parse-data input)]
    (solve data)))
