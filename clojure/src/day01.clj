^:kindly/hide-code
(ns day01
  {:title "Dusty Shed"
   :url "https://adventofcode.com/2026/day/1"
   :extras ""
   :highlights "frequencies"
   :remark "Nice and easy for a start."}
  (:require [aoc-utils.core :as aoc]))




;; # Day 1: Dusty Shed
;;
;; Advent of Code is back, baby!
;;
;; Oh no, on the North Pole the weather is bad and the planes are not flying.
;; If only there was somebody that could help...
;;
;; ----
;;
;; Some quick notes before we start:
;; - I'll be extensively using the helper functions from my
;;   [aoc-utils library](https://narimiran.github.io/aoc-utils/intro.html).
;; - My writing here assumes that you've solved at least Part 1 of the day you're
;;   reading so you're familiar what the Part 2 is about.
;;
;; ----
;;
;; We've got an easy one for the start.
;; We have a list of IDs that looks like this:

(def example "57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76")



;; ## Input parsing
;;
;; The input consists only of integers, there's no need to do anything fancy
;; with it, so we'll just use
;; [`aoc/integers` function](https://narimiran.github.io/aoc-utils/aoc-utils.core.html#var-integers).


(defn parse-data [input]
  (aoc/integers input))

(def example-data (parse-data example))
(def data (parse-data (aoc/read-input 1)))

example-data




;; ## Solution
;;
;; We need to find three most (Part 1) and least (Part 2) frequent IDs.
;; The logic is the same for both parts, so we'll write it only once.
;;
;; There is, aptly named, [`frequencies` function](https://clojuredocs.org/clojure.core/frequencies),
;; which gives us a map from an ID to its frequency.
;; Once we sort that map by its values, we're 80% done.

(defn sort-by-freq [data]
  (->> data
       frequencies
       (sort-by val)))

(sort-by-freq example-data)


;; This is exactly what we need.
;; For Part 1 we need to [`take-last`](https://clojuredocs.org/clojure.core/take-last)
;; three elements, and for Part 2 we [`take`](https://clojuredocs.org/clojure.core/take)
;; first three.

(defn id-mult [freqs take-fn]
  (->> freqs
       (take-fn 3)
       (aoc/prod-map first))) ; [1]

;; The [`aoc/prod-map` function](https://narimiran.github.io/aoc-utils/aoc-utils.core.html#var-prod-map)
;; is a helper function that does the same that `(reduce * (map f ,,,))` would do,
;; but since I have it in my arsenal, I might as well use it.
;; Every element is a vector of `[id freq]`, we need `first` to extract
;; just the ID. [1]


(defn solve [data]
  (let [sorted-freqs (sort-by-freq data)]
    [(id-mult sorted-freqs take-last)
     (id-mult sorted-freqs take)]))

(solve example-data)
(solve data)


;; Woohoo! First stars are here!





;; ## Conclusion
;;
;; This was a nice and easy task to get our feet wet.
;; A simple input to parse, and Part 2 without any gotchas.
;;
;; Today's highlights:
;; - `frequencies`: map of item counts



^:kindly/hide-code
(defn -main [input]
  (let [data (parse-data input)]
    (solve data)))
