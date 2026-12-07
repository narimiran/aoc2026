^:kindly/hide-code
(ns day07
  {:title "Lava Flows"
   :url "https://adventofcode.com/2026/day/7"
   :highlights ""
   :remark "Just Part 1 at this point."}
  (:require [aoc-utils.core :as aoc]))




;; # Day 7: Lava Flows
;;
;; We're at the base of a volcano and there is a barrel of quantum uncertainty
;; buried under the ash and rock. We need to find a shovel!\
;; We're given a list of instructions that looks like this:

(def example "A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B")




;; ## Input parsing
;;
;; There are three types of the instruction. The easiest way to differentiate
;; them is by their length.

(defn parse-line [[a _ c d e f :as line]]
  (let [pt (keyword a)]
    (case (count line)
      4 [pt [:loc (aoc/integers d)]]
      5 [pt [:rel (aoc/integers c) (keyword e)]]
      6 [pt [:mid (keyword d) (keyword f)]])))

;; For each line we'll split it into (whitespace-separated) `:words` and then
;; parse it. We convert the result into a map.

(defn parse-data [input]
  (->> (aoc/parse-lines input :words)
       (into {} (map parse-line))))

(def example-data (parse-data example))
(def data (parse-data (aoc/read-input 7)))
example-data

;; Looks correct and it is something we can use.





;; ## Part 1
;;
;; So we need to find a `:SHOVEL` (and not `:shovel` nor `:SHOWEL`, you sleepy
;; brain!). Oh, it is there, just between `:F` and `:C`. Where are those two?
;; We have the exact location for `:F`, but `:C` is relative to `:D`, which is...
;; Yep, you've guessed it: recursion time!
;;
;; The idea is to start from `:SHOVEL` and then recursively search
;; for a known location.\
;; No need to worry about the details, we trust
;; [the Recursion Fairy](https://jeffe.cs.illinois.edu/teaching/algorithms/book/01-recursion.pdf)
;; to do her job.

(defn search [data item]
  (let [[kind a b] (data item)]
    (case kind
      :loc a                              ; [1]
      :rel (aoc/pt+ a (search data b))    ; [2]
      :mid (let [[ax ay] (search data a)  ; [3]
                 [bx by] (search data b)]
             [(quot (+ ax bx) 2)
              (quot (+ ay by) 2)]))))

;; If a point has a defined `:loc`ation, then we know its position and
;; immediately return it. [1]\
;; If it is `:rel`ative to some other point, we need to `search` for the
;; location of that point before we calculate the position of the crrent one. [2]\
;; Lastly, if a point is a `:mid`point between two other points, we `search`
;; for their locations and then find the midpoint. [3]

(search example-data :SHOVEL)
(search data :SHOVEL)





;; ## Part 2
;;
;; Maybe at some other time when I finish all other tasks...





;; ## Conclusion
;;
;; Part 1 is nice and easy. Part 2 is not-so-nice and not-so-easy, so it is
;; left for some other time.



^:kindly/hide-code
(defn -main [input]
  (let [data (parse-data input)]
    [(search data :SHOVEL)
     #_(part-2 data)]))
