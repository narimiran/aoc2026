^:kindly/hide-code
(ns day08
  {:title "Word Pass"
   :url "https://adventofcode.com/2026/day/8"
   :highlights ""
   :remark "Recursion time."}
  (:require [aoc-utils.core :as aoc]
            [clojure.math :as math]))




;; # Day 8: Word Pass
;;
;; We're at a mountain _pass_ and need to _pass_ the _pass_-word. Or, directly
;; in Eric's words (you can see he was having fun with this one):
;;
;; > you can pass the pass password word challenge by passing the pass password
;; > word to the pass facility warden
;;
;; We're given a seed and some parameters which look like this:

(def example "Seed: abcde
Password start: 60
Password length: 8")





;; ## Input parsing
;;
;; The useful bits of the input are the last `words` on each line, so let's
;; extract those:

(defn parse-data [input]
  (let [[seed start length] (aoc/parse-lines input (comp peek aoc/words))]
    [seed (parse-long start) (parse-long length)]))

(def example-data (parse-data example))
(def data (parse-data (aoc/read-input 8)))
example-data





;; ## Solution
;;
;; If you're an AoC veteran, you could immediately guess what would Part 2 be
;; just by reading what you need to do in Part 1.
;;
;; I initially solved Part 1 naively, as I wanted to solve that ASAP (and
;; sometimes a guess can be wrong), but here we'll show just the code that
;; solves both parts.
;;
;; We need to expand the original seed by 1 character, then 2 (total 3), then 3
;; (total 6), 4 (total 10), 5 (total 15), ... Yep, those totals are
;; [triangular numbers](https://en.wikipedia.org/wiki/Triangular_number).

;; Note: the task uses 1-based indices. We'll use 0-based.
;;
;; Let's say we have the seed `abcde` as in the example and we want to know
;; which character is at index `16`:
;;
;; ```
;;                      v
;;              1 1111 11111 222222
;; 01234 5 67 890 1234 56789 012345   original indices
;; abcde|a|cb|edc|caed|ebcae|cdebca
;;       0 1   2   3     4     5      expansion number
;;                     11111 111112
;;       0 12 345 6789 01234 567890   relative indices
;;                      ^
;; ```
;;
;; We know the length of the original seed (5) so we know relative indices
;; of the expansions. The original index `16` is at relative index `11`.\
;; If we draw the triangle numbers, we can see that `11` is in the 4th expansion:
;;
;; ```
;; rel. indices                OG idices
;;      0       0th expansion: 0 - 0
;;     1 2      1st expansion: 1 - 2
;;    3 4 5     2nd expansion: 2 - 4
;;   6 7 8 9    3rd expansion: 3 - 6
;;  10 ... 14   4th expansion: 4 - 8
;; 15  ...  20  5th expansion: 5 - 10
;; ```
;;
;; From the task we know that the 4th expansion starts at the original index 4
;; of the seed and finishes at original index 8 (both ends included).\
;; Or, more generally: the nth expansion starts at an original index `n` and
;; finishes at `2n`.
;;
;; ```
;; 0123456789...      original indices
;; abcdeacbedcca..
;;     ^^^^^
;;     11111
;;     43210          relative indices when reversed
;; ```
;;
;; Original indices 4 to 8 are: `eacbe`. Which of these will be stored at relative
;; index 11?\
;; We know that this substring needs to be reversed, and then put at relative
;; indices 10 to 14. So the original index `7` (second from the last) will become
;; a relative index `11` (second from the first).
;;
;; The solution for "which letter is at index 16?" is "the one at relative index 11",
;; which is "the one at original index 7".\
;; But the initial seed doesn't have 7 elements, I hear you saying. Then
;; just repeat the same question: "which letter is at index 7?".
;;
;; The second day in a row where we need to call ~~Ghostbusters~~
;; [the Recursion Fairy](https://jeffe.cs.illinois.edu/teaching/algorithms/book/01-recursion.pdf).\
;; She tell us not to worry. We just need to do the hard part, and she'll do
;; the easy one for us.
;;
;; ----
;;
;; How to do this generally?
;;
;; 0. If an index is inside the initial seed, we're done: return the letter at that index. Otherwise:
;; 1. Calculate the relative index.
;; 2. Find the expansion number.
;; 3. Find where in the expansion is our relative index.
;; 4. Calculate the original index.
;; 5. Go back to step 0.
;;
;; Most of these steps are straightforward. The only one not immediately
;; obvious is step 2: how find the expansion number.\
;; This can be done by finding the
;; [triangular root](https://en.wikipedia.org/wiki/Triangular_number#Triangular_roots_and_tests_for_triangular_numbers),
;; which is the positive solution of the quadratic equation:
;;
;; ```
;; t = n * (n + 1) / 2
;; n^2 + n - 2t = 0
;; n = (-1 + sqrt(1 + 8t)) / 2
;; ```

(defn triangular-root [t]
  (-> (math/sqrt (inc (* 8 t)))
      dec
      (quot 2)
      long))

(for [t (range 15)]
  (triangular-root t))


;; And in other direction, to calculate a triangular number from the expansion
;; number:

(defn triangular-number [n]
  (-> n
      (* (inc n))
      (quot 2)))

(for [n (range 10)]
  (triangular-number n))

;; Now we have everything needed to find a character at some index `i`, we
;; just follow the steps written above:

(defn char-at [s i]
  (let [len (count s)]
    (if (< i len) (nth s i)                  ; step 0
        (let [i' (- i len)                   ; step 1
              n (triangular-root i')         ; step 2
              d (- i' (triangular-number n)) ; step 3
              r (- (* 2 n) d)]               ; step 4
          (recur s r)))))                    ; step 5

(char-at "abcde" 16)


;; Time to solve both parts.

(defn password [[seed start length] addition]
  (let [start (+ (dec start) ; convert to 0-based indices
                 addition)]
    (reduce (fn [acc n]
              (str acc (char-at seed n)))
            ""
            (range start (+ start length)))))

(defn solve [data]
  (for [addition [0 100000000000000]]
    (password data addition)))

(solve example-data)
(solve data)





;; ## Conclusion
;;
;; This took two full pages of handwritten notes (in three different pen colors)
;; and several iterations of hand-solving to understand what's going on and
;; how to solve this.\
;; If you understood what's written here on your first read, you're way quicker
;; learner than me. Or I just explained it so brilliantly.


^:kindly/hide-code
(defn -main [input]
  (let [data (parse-data input)]
    (solve data)))
