^:kindly/hide-code
(ns day04
  {:title "Perilous Pier"
   :url "https://adventofcode.com/2026/day/4"
   :extras ""
   :highlights "every?"
   :remark "Finding cycles without `mod`."}
  (:require [aoc-utils.core :as aoc]
            [clojure.string :as str]))




;; # Day 4: Perilous Pier
;;
;; We're on the North Pole's port and there are some barcodes we need to scan.
;; They consist of the same six colors we met two days ago: `r o y g b v` (and I think
;; we'll meet them again in some later tasks too).\
;; The barcodes look like this:

(def example "rgbrgbrgbr
?rv
o??v???y
??bg?v??
??b?????
???")

;; Since the barcodes are damaged, those `?` represent a color we cannot determine.





;; ## Input parsing
;;
;; Nothing special to do here, just create a vector of lines.

(defn parse-data [input]
  (aoc/parse-lines input))

(def example-data (parse-data example))
(def data (parse-data (aoc/read-input 4)))
example-data



;; ## Part 1
;;
;; For each line we need to find the length of the minimal sequence of colors
;; which would produce the given barcode.
;;
;; At minimum, this sequence needs to be number-of-distinct-colors long,
;; so this will be our starting length, and we'll increase
;; the length by one until we get a correct sequence.
;;
;; The correct sequence is the one that has the same color every `n` indices,
;; where `n` is the length of the sequence.
;; For example, if we have a barcode `ab??b?aba??aa` with two distinct colors,
;; we start with the sequence of length 2 (`ab`). This fails on several indices.
;; The correct sequence has a length of 3 (`aba`, repeated till the end of the barcode):
;;
;; ```
;; ab ?? b? ab a? ?a a
;; ab|ab|ab|ab|ab|ab|ab
;;       ×         ×
;;
;; ab? ?b? aba ??a a
;; aba|aba|aba|aba|aba
;; ```
;;
;; For each index `i`, we need to check if for every multiple of the sequence
;; length `n` (`i+n, i+2n, i+3n, ...`) the barcode has the same color (or `?`)
;; at that position.\
;; If the resulting set of colors at those indices contains more than one color,
;; it means the length of the sequence is incorrect.
;;
;; In Python we could do `set(barcode[i::n])`. In Clojure, it is a bit more
;; involved: we first need to create the `[i::n]` range, then take characters
;; at those positions.\
;; To check if there's just one color (or `?`), we put the results `into`
;; a set already containing the `?`, and check if there are at most two
;; elements in it:

(defn unique-color?-slow [s i n]
  (->> (range i (count s) n)
       (into #{\?} (map #(nth s %)))
       count
       (>= 2))) ; n.b. (>= 2 count), i.e. (<= count 2)

(unique-color?-slow "ab??b?aba??aa" 0 2)
(unique-color?-slow "ab??b?aba??aa" 0 3)


;; This works correctly, but, as you can tell by its name, it is slow-ish.
;; This function will be called multiple times per each barcode, so we
;; want it to be as fast as possible.\
;; We'll write our own version of it, which exits early as soon as it finds
;; more than two colors in a set:


(defn unique-color?-medium [^String s ^long i ^long n]
  (let [len (.length s)]
    (loop [idx i
           acc #{\?}]           ; [1]
      (cond
        (> (count acc) 2) false ; [2]
        (>= idx len)      true  ; [3]
        :else (recur (+ idx n)
                     (conj acc (.charAt s idx)))))))

;; We start with a set already containing a `?`. [1]\
;; If there is more than one color in our set, the sequence length is incorrect
;; and we exit early with `false`. [2]\
;; If we've reached the end of the barcode (didn't exit early) [2], it means that
;; at all indices `i+x*n` have only one color and we return `true`.
;;
;; Otherwise, we add the color at index `idx` to our set and recur with the
;; next index.

(unique-color?-medium "ab??b?aba??aa" 0 2)
(unique-color?-medium "ab??b?aba??aa" 0 3)


;; It works the same as the slow version, but it is twice as fast.
;;
;; But we can do even better than that!
;; We can drop the `acc` set altogether: we only need to compare if a character
;; at some index is the same as the first character encountered.

(defn unique-color? [^String s ^long i ^long n]
  (let [len (.length s)]
    (loop [idx   i
           color nil]
      (if (>= idx len) true                          ; [1]
          (let [c (.charAt s idx)]
            (cond
              (= \? c)       (recur (+ idx n) color) ; [2]
              (nil? color)   (recur (+ idx n) c)     ; [3]
              (not= color c) false                   ; [4]
              :else          (recur (+ idx n) color)))))))

;; As before, if we came to the end of the barcode, it contains only one color. [1]
;;
;; If the character at index `idx` is a `?`, we just ignore it and move on. [2]\
;; If this is the first color we encounter, we set `color` to it. [3]\
;; If this is not the same color as we've initially seen, the barcode contains
;; more than one color and the sequence length is not correct. [4]

(unique-color? "ab??b?aba??aa" 0 2)
(unique-color? "ab??b?aba??aa" 0 3)


;; Still the same result, and this gives us an additional 2x performance boost
;; (4x in total).
;;
;; In my original solution, to get the number of unique non-? characters in a
;; string `s`, I did `(count (disj (set s) \?))`. This turned out to be another
;; bottleneck.
;; We can avoid it by doing this "manually": we'll map each non-? character to
;; a single bit and we'll count bits:

(defn distinct-colors [^String s]
  (let [len (.length s)]
    (loop [i 0
           mask 0]
      (if (= i len)
        (Long/bitCount mask)
        (let [c (int (.charAt s i))]
          (if (= c 63) ; \?
            (recur (inc i) mask)
            (recur (inc i) (bit-or mask (bit-shift-left 1 (- c 97))))))))))

;; Another 4x performance boost right there, making it 16x in total.
;;
;; It remains to find the smallest `n` which will give unique colors at all
;; indices `i+x*n` for `i` in the interval `[0..n)`.

(defn shortest-sequence-length [s]
  (let [len (distinct-colors s)]
    (if (zero? len) 1                                   ; [1]
        (loop [n len]
          (if (every? #(unique-color? s % n) (range n)) ; [2]
            n
            (recur (inc n)))))))

;; If there are no colors (the barcode contains only `?`s), then the shortest
;; sequence has the length of 1. [1]
;;
;; For a given length `n`, we need to check if
;; [`every?`](https://clojuredocs.org/clojure.core/every_q) index in `(range n)`
;; produces a unique color. [2] This will short-circuit on the first false result,
;; so we won't be wasting any unnecessary time here.\
;; If `every?` returns true, we found the length of a sequence.
;; If not, let's try with a longer sequence.

(shortest-sequence-length "ab??b?aba??aa")
(shortest-sequence-length (first example-data))
(shortest-sequence-length (second example-data))


;; Everything looks correct. Time to solve it.\
;; We need to run a function on each line of the input and then sum the results.
;; This is a frequent theme in AoC tasks, so I have the
;; [`aoc/sum-map` function](https://narimiran.github.io/aoc-utils/aoc-utils.core.html#var-sum-map)
;; ready for it:

(defn part-1 [data]
  (aoc/sum-map shortest-sequence-length data))


(part-1 example-data)
(part-1 data)





;; ## Part 2
;;
;; For Part 2, instead of having many short barcodes, we join the lines to create
;; one long barcode, and we calculate the shortest sequence length for it.


(defn part-2 [data]
  (shortest-sequence-length (str/join data)))


(part-2 example-data)
(part-2 data)




;; ## Conclusion
;;
;; In the end, it was much easier than it looked to my sleepy brain at 6 a.m.
;;
;; Today's highlights:
;; - `every?`: check if a predicate is true for all elements of a collection



^:kindly/hide-code
(defn -main [input]
  (let [data (parse-data input)]
    [(part-1 data)
     (part-2 data)]))
