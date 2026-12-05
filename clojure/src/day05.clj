^:kindly/hide-code
(ns day05
  {:title "Rhythmic Factory"
   :url "https://adventofcode.com/2026/day/5"
   :highlights "juxt"
   :remark "BFS"}
  (:require [aoc-utils.core :as aoc]
            [clojure.string :as str]))




;; # Day 5: Rhythmic Factory
;;
;; We're in a manufacturing facility and while the magic smoke is being loaded
;; onto the train, we need to help the Elves with their "fancy microwave" and its
;; strange buttons which look like this:

(def example "[9] [*9] [/2] [1->9] [oct] [bksp]")



;; ## Input parsing
;;
;; There are six different types of buttons.\
;; The one that looks like `[A->B]` has `-` as its second character. Other
;; five buttons have a distinct first character.

(defn parse-button [^String button]
  (let [ch    #(.charAt button %)
        digit #(Character/digit ^Character (ch %) 10)]
    (if (= \- (ch 2))
      (fn replace [x] (parse-long (str/replace (str x) (ch 1) (ch 4))))
      (case (ch 1)
        \o (fn oct  [x] (parse-long (Integer/toOctalString x)))
        \b (fn bksp [x] (quot x 10))
        \* (fn mult [x] (* x (digit 2)))
        \/ (fn div  [x] (quot x (digit 2)))
           (fn push [x] (+ (* x 10) (digit 1)))))))

(let [b1 (parse-button "[1->9]")
      b2 (parse-button "[oct]")]
  [(b1 1231) (b2 123)])


;; Our input is just one line and we'll split it on whitespaces.

(defn parse-data [input]
  (->> (aoc/parse-input input :words)
       (mapv parse-button)))


(def example-data (parse-data example))
(def data (parse-data (aoc/read-input 5)))

example-data

;; Less known feature of Clojure is that we can give a name to an anonymous
;; function. Here in the results we can see their names and can verify we
;; have it correct: the first button is the one we named `push`, then `mult`,
;; `div`, etc.





;; ## Solve
;;
;; In both parts we need to press the buttons multiple times.
;; The only difference is the stopping condition.
;;
;; It took my 6 a.m. brain a while to realize this is a
;; [Breadth-first search](https://en.wikipedia.org/wiki/Breadth-first_search)
;; problem.
;;
;; Since graph traversal is a frequent problem in AoC tasks,
;; my [`aoc-utils` library](https://github.com/narimiran/aoc-utils) has
;; the [`traverse` function](https://narimiran.github.io/aoc-utils/aoc-utils.core.html#var-traverse)
;; to deal with it.\
;; We can either specify `:bfs` as the first argument of that function, or
;; use [`aoc/bfs` function](https://narimiran.github.io/aoc-utils/aoc-utils.core.html#var-bfs)
;; which does that for us. I find the latter option a bit more elegant.
;;
;; We `:start` with `0` on our display. The possible next states are defined by
;; our `buttons`, each one producing a new state.\
;; We're interested in all different states we've `:seen`, and need to take their
;; sum to produce the expected result:

(defn press-buttons [extra-conditions buttons]
  (let [default-options {:start 0
                         :nb-func (apply juxt buttons)
                         :return :seen}]
    (->> (aoc/bfs (merge default-options extra-conditions))
         (reduce +))))

;; The `:nb-func` entry specifies how to create new states from the current one.
;; Here we use the [`juxt` function](https://clojuredocs.org/clojure.core/juxt)
;; to produce a list of new states after pressing each button. For example:

(let [current 7
      buttons [inc dec #(* 5 %)]]
  ((apply juxt buttons) current))


;; Parts 1 and 2 differ in the way they limit the states we explore.\
;; In Part 1, we're allowed to make at most 3 button presses. We can model
;; that by specifying `:steps-limit` in the options map passed to the
;; `aoc/bfs` function.\
;; In Part 2, the state is valid only if it has at most 4 digits. There's
;; the `:nb-cond` option to limit the next states to only those which satisfy
;; the predicate.

(def part-1 (partial press-buttons {:steps-limit 4}))
(def part-2 (partial press-buttons {:nb-cond #(<= % 9999)}))

;; That's it. Time to solve both parts.\
;; Since `juxt` is our function of the day, let's use it one more time:

((juxt part-1 part-2) example-data)
((juxt part-1 part-2) data)





;; ## Conclusion
;;
;; Once you recognize this is a BFS problem, it becomes surprisingly easy.
;; Finally a task where I can showcase the power of the `aoc/traverse` function!
;;
;; Today's highlights:
;; - `juxt`: create a function which will produce a vector of results of applying
;;   each function to some parameter



^:kindly/hide-code
(defn -main [input]
  (let [data (parse-data input)]
    [(part-1 data)
     (part-2 data)]))
