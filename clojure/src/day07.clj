^:kindly/hide-code
(ns day07
  {:title "Lava Flows"
   :url "https://adventofcode.com/2026/day/7"
   :highlights "merge-with"
   :remark "Part 2 needs to be (Gauss-Jordan) eliminated!"}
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
;; Ungh. Time to solve a system of linear equations by implementing
;; [Gauss-Jordan elimination](https://en.wikipedia.org/wiki/Gaussian_elimination).
;; We'll follow the [provided pseudocode](https://en.wikipedia.org/wiki/Gaussian_elimination#Pseudocode)
;; for it.
;;
;; But before we start, it turns out that for some of the locations we have
;; more than one line starting with it, i.e. our input parsing in Part 1 into
;; a map has lost some of the information. We need to redo it.\
;; Each input line will become a row in a matrix.
;;
;;
;; ### Input parsing, pt. 2
;;
;; The "A is at rx,ry" instruction is the easiest to convert. It is just:
;; `1A = rx,ry`.\
;; The "B is rx,ry from A" instruction reads as `B = A + rx,ry`, or when we
;; put `A` on the left side: `1B - 1A = rx,ry`.\
;; The "C is between D and E" means that `C = (D + E) / 2`. We multiply it
;; by `2` and put everything on the left side to get `2C - D - E = 0`.


(defn parse-line-2 [[a _ c d e f :as line]]
  (let [pt (keyword a)]
    (case (count line)
      4 (let [[rx ry] (aoc/integers d)]
          {pt 1 :rx rx :ry ry})
      5 (let [[rx ry] (aoc/integers c)
              e (keyword e)]
          {pt 1 e -1 :rx rx :ry ry})
      6 (let [d (keyword d)
              f (keyword f)]
          {pt 2 d -1 f -1}))))

(defn parse-data-2 [input]
  (->> (aoc/parse-lines input :words)
       (mapv parse-line-2)))

(def ex2 (parse-data-2 example))
(def data2 (parse-data-2 (aoc/read-input 7)))
ex2






;; ### Gaussian elimination
;;
;; To eliminate a `col`umn from a `row`, we pick a `pivot` row containing that
;; column, multiply it by a negative `coeff`icient (a ratio between the value
;; of the `col` in those two rows) and then we add the result to the `row`.
;;
;; To prevent future divisions by zero, we immediately remove any columns
;; that are now zero:

(defn remove-zero-cols [row]
  (into {} (remove (comp zero? val)) row))


(defn eliminate [pivot row col]
  (let [coeff (/ (get row col 0) (get pivot col 0))]
    (if (zero? coeff)
      row
      (let [scaled-pivot (update-vals pivot #(* (- coeff) %))]
        (->> (merge-with + row scaled-pivot) ; [1]
             remove-zero-cols)))))

;; To do an element-wise addition between two maps, there's a handy
;; [`merge-with` function](https://clojuredocs.org/clojure.core/merge-with)
;; we can use. [1]

(eliminate {:a 5 :b 4} {:a 3 :b 8 :c 11}  :b)

;; Looks correct: to eliminate column `:b` from the second row, we multiply
;; the first row by `-2` (becoming `{:a -10 :b -8}`), and then add the columns,
;; giving us that result.

;; To get a `row-echelon` form of our matrix, we will go column by column and
;; eliminate it from _all_ rows except the one we pick as a pivot.

(defn row-echelon [rows cols]
  (reduce
   (fn [{:keys [done remaining] :as acc} col]
     (let [{have true havent false}
           (group-by #(contains? % col) remaining)]       ; [1]
       (if-let [[pivot & have'] (seq have)]               ; [2]
         {:done (conj done [col pivot])
          :remaining (into (vec havent)                   ; [3]
                           (map #(eliminate pivot % col)) ; [4]
                           have')}
         acc)))
   {:done []
    :remaining rows}
   cols))

;; For a given column, we can use the
;; [`group-by` function](https://clojuredocs.org/clojure.core/group-by)
;; to divide the rows into those which `have` and which
;; `havent` a non-zero value for this column. [1]\
;; The first (any would do) `have` row will be our pivot [2], and we'll eliminate
;; `col`umn from the rest of the rows. [3]\
;; There's nothing to eliminate from the rows which `havent` that column. [4]

;; For example:

(def m1 [{:a 1 :rx 0 :ry 2}
         {:sh 1 :rx 1 :ry 0}
         {:d 1 :sh -1 :rx 1 :ry 0}
         {:a 2 :b -1 :c -1}
         {:d 2 :b -1 :e -1}
         {:c 2 :d -1 :e -1}
         {:x 1 :e -1 :rx -10 :ry 8}])

(def c1 [:a :b :c :d :e :sh :x])

(row-echelon m1 c1)

;; If the `:remaining` was non-empty, it would have mean we have an matrix
;; we couldn't convert into the row-echelon form.\
;; We now need to work with `:done` from the last element to first to
;; solve for all columns with
;; [back substitution](https://en.wikipedia.org/wiki/Triangular_matrix#Forward_and_back_substitution).




;; ### Back substitution
;;
;; On the right-hand side we have `:rx` and `:ry`, and we'll need to remove
;; those from the columns we need to solve, so let's define them in advance:

(def rhs [:rx :ry])
(def rhs? (set rhs))

;; For each row, we need to subtract the known values from the right-hand
;; side, and we'll be left with the value for the column we're looking for:

(defn back-substitution [rows]
  (reduce
   (fn [solved [col row]]
     (let [res (reduce-kv
                (fn [res c v]
                  (if-let [known (solved c)]            ; [1]
                    (mapv - res (map #(* v %) known))   ; [2]
                    res))
                (mapv #(get row % 0) rhs)               ; [3]
                row)]
       (assoc solved col (mapv #(/ % (row col)) res)))) ; [4]
   {}
   (reverse rows)))                                     ; [5]


;; We will go row-by-row, starting from the last. [5]
;;
;; The initial result for each row are the `rhs` values [3].\
;; If we've already `solved` the value for a column `c` [1], we subtract it
;; from the `res`ult. [2]
;;
;; Once we've done with all substitutions, we have the result for our
;; column. [4]


;; For example, for our matrix from before:

(->> (row-echelon m1 c1)
     :done
     back-substitution)




;; ### Solution
;;
;; Time to solve Part 2.
;;
;; To solve our matrix, we need to know all unknowns of the matrix, and
;; for that we'll have to extract all columns from our rows.

(defn all-columns [rows]
  (reduce (fn [acc r]
            (into acc (keys r)))
          #{}
          rows))

;; Now, the `unknowns` are all columns except `rhs`.\
;; We convert the matrix to the `row-echelon` form and do `back-substitution`.

(defn part-2 [rows item]
  (let [unknowns (reduce disj (all-columns rows) rhs)
        {:keys [done remaining]} (row-echelon rows unknowns)]
    (if (seq remaining)
      (throw (ex-info "Can't solve the matrix" {:remaining-rows remaining}))
      (item (back-substitution done)))))

;; With this in place, we can even solve Part 1:

(part-2 ex2 :SHOVEL)
(part-2 data2 :SHOVEL)


;; ...but, let's finally solve Part 2, please.

(part-2 data2 :X)




;; ### Faster solution
;;
;; Inspecting with
;; [`clj-async-profiler`](https://github.com/clojure-goes-fast/clj-async-profiler)
;; showed that 80% of the execution time is taken by `group-by`. If we get rid
;; of it, we should see noticeable improvements, so let's do that.


(defn row-echelon-2 [rows cols]
  (reduce
   (fn [{:keys [done remaining] :as acc} col]
     (let [n (count remaining)]
       (loop [i 0
              pivot nil
              out (transient [])]
         (if (< i n)
           (let [row (nth remaining i)]
             (cond
               (not (row col)) (recur (inc i) pivot (conj! out row))
               (nil? pivot)    (recur (inc i) row out) ; [1]
               :else           (recur (inc i) pivot
                                      (conj! out (eliminate pivot row col)))))
           (if-not pivot                               ; [2]
             acc
             {:done      (conj done [col pivot])
              :remaining (persistent! out)})))))
   {:done []
    :remaining rows}
   cols))

;; We'll iterate row by row, and the first time we find a `row` containing
;; current `col`, we'll make that row a `pivot`. [1]\
;; As before, if we scanned all rows and none contained current `col`, we
;; haven't solved anything and we move on to the next `col`. [2]


;; One other thing we can (and will) do is to put our wanted item as the
;; last column. This way we don't have to do the back substitution at all,
;; as the last column is immediately solved.

(defn calc-result [[item {:keys [rx ry] :as row}]]
  [(/ rx (row item))
   (/ ry (row item))])

(defn part-2-2 [rows item]
  (let [unknowns (vec (reduce disj (all-columns rows) (conj rhs item)))     ; [1]
        {:keys [done remaining]} (row-echelon-2 rows (conj unknowns item))] ; [2]
    (if (seq remaining)
      (throw (ex-info "Can't solve the matrix" {:remaining-rows remaining}))
      (calc-result (peek done)))))

;; We remove our `item` from the `unknowns` [1], just so we could add it back
;; as the last element [2].

(part-2-2 ex2 :SHOVEL)
(part-2-2 data2 :X)




;; ### Speed comparison
;;
;; We'll compare our original `part-2` solution with the new `part-2-2` one:
;;
;; ```clj
;; (c/quick-bench (part-2 data2 :X))
;; ```
;; ```
;; Evaluation count : 42 in 6 samples of 7 calls.
;;              Execution time mean : 21.716474 ms
;;     Execution time std-deviation : 7.389125 ms
;;    Execution time lower quantile : 15.458904 ms ( 2.5%)
;;    Execution time upper quantile : 31.429483 ms (97.5%)
;;                    Overhead used : 1.811045 ns)
;; ```
;;
;; ```clj
;; (c/quick-bench (part-2-2 data2 :X))
;; ```
;; ```
;; Evaluation count : 96 in 6 samples of 16 calls.
;;              Execution time mean : 6.556763 ms]
;;     Execution time std-deviation : 159.768157 µs
;;    Execution time lower quantile : 6.315061 ms ( 2.5%)
;;    Execution time upper quantile : 6.691340 ms (97.5%)
;;                    Overhead used : 1.811045 ns)
;; ```
;;
;; Wow! A 3x speedup by getting rid of `group-by`.





;; ## Conclusion
;;
;; Part 1 is nice and easy.\
;; Part 2 is not-so-nice and not-so-easy, and we had to implement our own
;; matrix solver.
;;
;;
;; Today's highlights:
;; - `merge-with`: combine elements of multiple maps based on the provided function


^:kindly/hide-code
(defn -main [input]
  (let [data (parse-data input)
        data2 (parse-data-2 input)]
    [(search data :SHOVEL)
     (part-2-2 data2 :X)]))
