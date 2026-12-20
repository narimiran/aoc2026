^:kindly/hide-code
(ns day11
  {:title "Sprawling Warehouse"
   :url "https://adventofcode.com/2026/day/11"
   :highlights "cond->"
   :remark "part 1 -> 2 trap"}
  (:require [aoc-utils.core :as aoc]))




;; # Day 11: Sprawling Warehouse
;;
;; We're in a storage facility and the Elves are having a computer problem
;; (so typical for them!). They gives us the warehouse logistics software
;; which looks like this:

(def example "acc = acc + 48 if acc < 460
acc = 1538 - acc
acc = 2109 - acc if acc > 1055
acc = acc + 513
acc = acc + -8 if acc > 1554
acc = 3937 - acc
acc = 4773 - acc if acc > 2385
acc = acc + 1 if acc > 2380
acc = 4765 - acc if acc < 2382
acc = acc + -1 if acc < 2384
acc = 4769 - acc if acc < 2385
acc = acc + -359")





;; ## Input parsing
;;
;; The operations are either a `+` (and its constant after it) or a `-`
;; (and its constant before it), and they might have an if-clause.\
;; We'll extract the operation type (`:add` or `:sub`), the constant
;; (either at position `a` or `c`) and the condition (positions `d` and `e`):

(defn parse-line [[_ _ a b c _ _ d e]]
  (let [add? (= b "+")]
    (cond-> [(if add? :add :sub)
             (parse-long (if add? c a))]
      d (conj (keyword d) (parse-long e)))))

(defn parse-data [input]
  (->> (aoc/parse-lines input :words)
       (mapv parse-line)))

(def example-data (parse-data example))
(def data (parse-data (aoc/read-input 11)))
example-data

;; Couldn't we just parse the functions/conditions directly? We could, and I
;; initially did when solving Part 1, but keeping them this way will help
;; with Part 2.





;; ## Part 1
;;
;; For each step we need to execute the function...

(defn step [acc [f n c p]]
  (let [cnd (case c
              :> >
              :< <
              nil)
        func (case f
               :add +
               :sub -)]
    (cond->> acc
      (or (nil? cnd) (cnd acc p)) ; [1]
      (func n))))

;; ...if there is no condition or if the condition is true. [1]
;; Otherwise, `acc` stays as it was.
;;
;; We need to initialize `acc` to `2026` and execute each instruction in
;; order. This fits so nicely with `reduce`:

(defn part-1 [instructions]
  (reduce step 2026 instructions))

(part-1 example-data)
(part-1 data)





;; ## Part 2
;;
;; Now do that in reverse. Should be easy. Nooot.
;;
;; We need to find _ranges_ of starting numbers which will produce `2026` as
;; a result. We'll represent each range by its lower (`a`) and higher (`b`)
;; end (both inclusive).
;;
;; If we had simple instructions without conditions, it would be quite
;; simple to calculate the previous values of our range:

(defn simple-calc [a b f n]
  (case f
    :add [(- a n) (- b n)]
    :sub [(- n b) (- n a)])) ; invert ends!

(let [[a b] [100 200]]
  [(simple-calc a b :add 50)
   (simple-calc a b :sub 500)])


;; But we need to deal with instructions containing conditions too. And that's
;; a bit more involved.
;;
;; The domain of each instruction is divided in two sub-domains: one where the
;; condition is true, and the other one where the condition is false.
;;
;; The latter situation is a bit easier to handle as the accumulator doesn't
;; change. For example, if we have a range from `A` to `B` and a function
;; which has a `>` condition:
;;
;; ```
;; ---------A---------Q-----B----P------>
;; ```
;;
;; If the condition was `if acc > P`, then the range remains unchanged:
;; from `A` to `B`.
;; If the condition was `if acc > Q`, then we need to change the upper limit.
;; The range becomes from `A` to `Q` (inclusive).
;;
;; For the situation when the condition is true, we first need to calculate
;; the original `A1` and `B1` for which, when we apply the function, we would
;; get `A` and `B`. After that, we need to limit those new ranges to
;; only those values that satisfy the condition. For example, for the same `>`
;; function:
;;
;; ```
;; -------------------Q---A1-----P------B1-->
;; ```
;;
;; If the condition was `if acc > P`, then we must change the lower limit.
;; The range becomes from `P+1` to `B1`.
;; If the condition was `if acc > Q`, then the range remains unchanged:
;; from `A1` to `B1`.
;;
;; One final thing to check (for all situations) is if our calculated range
;; is still a valid one: if the higher end didn't become lower than the lower
;; end.

(defn calc [[f ^long n cnd ^long p] ranges]
  (let [add? (= f :add)]
    (->> ranges
         (reduce
          (fn [[same changed] [^long a ^long b]]
            (let [a1 (if add? (- a n) (- n b))
                  b1 (if add? (- b n) (- n a))]
              (case cnd
                :> (let [b'  (min p b)
                         a1' (max (inc p) a1)]
                     [(cond-> same    (<= a   b') (conj! [a b']))
                      (cond-> changed (<= a1' b1) (conj! [a1' b1]))])
                :< (let [a'  (max p a)
                         b1' (min (dec p) b1)]
                     [(cond-> same    (<= a' b)   (conj! [a' b]))
                      (cond-> changed (<= a1 b1') (conj! [a1 b1']))])
                nil [same (conj! changed [a1 b1])])))
          [(transient []) (transient [])])
         (mapv persistent!))))

;; We've split the ranges in two: those where the condition was false and
;; they stayed (almost) the `same`, and those where the condition was true
;; and they have `changed`.
;; Now we need to merge them back into a single vector of sorted ranges:

(defn sorted-merge [xs ys]
  (loop [xs (seq xs)
         ys (seq ys)
         res (transient [])]
    (cond
      (nil? xs) (into (persistent! res) ys)
      (nil? ys) (into (persistent! res) xs)
      :else (let [[a1 _ :as x] (first xs)
                  [a2 _ :as y] (first ys)]
              (if (<= a1 a2)
                (recur (next xs) ys (conj! res x))
                (recur xs (next ys) (conj! res y)))))))

;; If we're not careful, the number of possible ranges would soon explode.
;; Many of them could and should be merged together.
;; Consider this situation with five ranges, `A-B`, `C-D`, `E-F`, `G-H` and
;; `I-J`:
;;
;; ```
;; ---A-----C---B------D----E-----FG----I---J---H--------->
;; ```
;;
;; The first two ranges overlap and can be merged into one range `A-D`.\
;; The next two ranges are touching (`G = F+1`), and those could be concatenated
;; becoming `E-H`. The remaining `I-J` is completely inside that new range
;; and it is completely absorbed.\
;; Starting from 5 small ranges, we are left with only two larger ranges:
;; `A-D` and `E-H`. This will keep the number of ranges at reasonable levels.

(defn merge-ranges [ranges]
  (let [[a0 b0] (first ranges)]
    (loop [[[a b] & rngs'] (rest ranges)
           acc-a a0
           acc-b b0
           acc (transient [])]
      (cond
        (nil? a) (persistent! (conj! acc [acc-a acc-b]))
        (<= a (inc acc-b)) (recur rngs' acc-a (max acc-b b) acc)
        :else  (recur rngs' a b (conj! acc [acc-a acc-b]))))))

(merge-ranges [[2 10] [7 15] [30 45] [46 80] [55 60]])


;; For each step we will calculate all new ranges, and then merge them.

(defn reverse-step [ranges [f _ :as instruction]]
  (let [[same changed] (calc instruction ranges)
        changed (if (= :add f) changed (rseq changed))] ; [1]
    (merge-ranges (sorted-merge same changed))))

;; One thing to notice: if the instruction is `:add` then the ranges
;; will stay sorted, but if it is `:sub`, then the ranges where we've performed
;; subtraction will get "mirrored" and we need to reverse them. [1]


;; To solve Part 2, we will start with the "range" `[2026 2026]` and then
;; execute each instruction, starting from the last one until the first one,
;; creating new ranges along the way.
;; Once again, `reduce` fits there nicely.
;;
;; When we're done with the instructions, we need to calculate the range size
;; for each range add sum the results:

(defn part-2 [instructions]
  (->> (rseq instructions)
       (reduce reverse-step [[2026 2026]])
       (aoc/sum-map (fn [[a b]] (- (inc b) a)))))


(part-2 example-data)
(part-2 data)





;; ## Faster solution
;;
;; After solving all 12 days, this was one of the three slowest days (together
;; with days 9 and 10), so I explored a bit more if there's a way to make it
;; faster.\
;; Time to do the usual "let's throw some `long-array`s and hope for the best"
;; approach.
;;
;; The first function to change is `calc`: instead of two vectors of (un)changed
;; ranges, we'll use two arrays.\
;; The helper `push!` function checks if a proposed range is a valid one,
;; and then inserts it in the accumulator array, returning the next free index
;; in the accumulator:

(defn push! ^long [^long idx ^longs arr ^long lo ^long hi]
  (if (<= lo hi)
    (do (aset arr idx lo)
        (aset arr (inc idx) hi)
        (+ idx 2))
    idx))

(defn calc-2 [[f n cnd p] ^longs ranges]
  (let [n    (long n)
        add? (= f :add)
        len  (alength ranges)
        same (long-array len)
        chng (long-array len)
        lo   Long/MIN_VALUE
        hi   Long/MAX_VALUE
        [s-lo s-hi , c-lo c-hi] (case cnd ; [1]
                                  :>  [lo p  , (inc p) hi]
                                  :<  [p  hi , lo (dec p)]
                                  nil [hi lo , lo hi])
        s-lo (long s-lo), s-hi (long s-hi)
        c-lo (long c-lo), c-hi (long c-hi)]
    (loop [i 0
           n-same 0
           n-chng 0]
      (if (= i len)
        [same n-same chng n-chng]         ; [2]
        (let [a  (aget ranges i)
              b  (aget ranges (inc i))
              a1 (if add? (- a n) (- n b))
              b1 (if add? (- b n) (- n a))]
          (recur (+ i 2)
                 (push! n-same same
                        (max a s-lo)
                        (min b s-hi))
                 (push! n-chng chng
                        (max a1 c-lo)
                        (min b1 c-hi))))))))

;; The major difference between the original `calc` and `calc-2` is that
;; we pre-calculate the allowed ranges depending on the `cnd`. [1]\
;; We return two arrays and the number of (useful) elements in each. [2]


;; Similar to the `push!` function, we'll extract a potential range-merge to
;; a helper function:

(defn merge! ^long [^long idx ^longs acc ^long a ^long b]
  (if (and (pos? idx)
           (<= a (inc (aget acc (dec idx))))) ; [1]
    (do (aset acc (dec idx)
              (max b (aget acc (dec idx))))
        idx)
    (push! idx acc a b)))

;; Before we eventually merge the current range and the last one in the accumulator,
;; we need to check if there's anything in there at all,
;; and if there is an overlap with the current range. [1]


(defn reverse-step-2 ^longs [^longs ranges [f _ :as instruction]]
  (let [add? (= f :add)
        [^longs same n-same
         ^longs chng n-chng] (calc-2 instruction ranges)
        n-same (long n-same)
        n-chng (long n-chng)
        acc    (long-array (+ n-same n-chng))]
    (loop [i 0
           j 0
           k 0]
      (if (and (= i n-same) (= j n-chng))
        (java.util.Arrays/copyOf acc k)      ; [1]
        (let [j' (if add? j (- n-chng j 2))] ; [2]
          (if (or (= j n-chng)
                  (and (< i n-same)
                       (<= (aget same i) (aget chng j'))))
            (recur (+ i 2) j
                   (merge! k acc (aget same i) (aget same (inc i))))
            (recur i (+ j 2)
                   (merge! k acc (aget chng j') (aget chng (inc j'))))))))))

;; This function returns a single array with all ranges sorted
;; (`[a1 b1 a2 b2 ...]`). We've created that array as large as if there would
;; be no merges, so once we're done with the merges, we need to trim it down. [1]
;;
;; As noted earlier, if the instruction was `:sub`, the ranges will be
;; "mirrored" and need to be reversed. Previously we've used `rseq`, but
;; here we can iterate from the end. [2]


;; Finally, calculating the range size for each range is also not as pretty
;; as before:

(defn part-2-2 [instructions]
  (let [^longs ranges (reduce reverse-step-2
                              (long-array [2026 2026])
                              (rseq instructions))
        len (alength ranges)]
    (loop [i 0
           total 0]
      (if (< i len)
        (recur (+ i 2)
               (+ total (- (inc (aget ranges (inc i)))
                           (aget ranges i))))
        total))))

(part-2-2 example-data)
(part-2-2 data)

;; We get the same result, but with much uglier and more verbose code.
;; Was it worth it?




;; ### Speed comparison
;;
;; ```clj
;; (c/quick-bench (part-2 data))
;; ```
;; ```
;; Evaluation count : 18 in 6 samples of 3 calls.
;;              Execution time mean : 63.862591 ms
;;     Execution time std-deviation : 21.671402 ms
;;    Execution time lower quantile : 48.103610 ms ( 2.5%)
;;    Execution time upper quantile : 89.464000 ms (97.5%)
;;                    Overhead used : 1.811045 ns
;; ```

;; ```clj
;; (c/quick-bench (part-2-2 data))
;; ```
;; ```
;; Evaluation count : 84 in 6 samples of 14 calls.
;;              Execution time mean : 7.838224 ms
;;     Execution time std-deviation : 870.612679 µs
;;    Execution time lower quantile : 7.142917 ms ( 2.5%)
;;    Execution time upper quantile : 8.898508 ms (97.5%)
;;                    Overhead used : 1.811045 ns)
;; ```
;;
;; Same idea, same algorithm, just a different data structure: there is
;; a huge 8x performance gain! Wow!





;; ## Conclusion
;;
;; This brought some assembunny ~~fears~~ memories. Fortunately, in Part 2
;; we were asked "only" to reverse the instructions, without the need to manually
;; inspect the input and find some slow loops, and similar.
;;
;; Today's highlights:
;; - `cond->`: thread first, but only if conditions are true



^:kindly/hide-code
(defn -main [input]
  (let [data (parse-data input)]
    [(part-1 data)
     (part-2-2 data)]))
