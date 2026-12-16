;; Hello there!
;;
;; These are my notebooks with Clojure solutions for [AoC 2026](https://adventofcode.com/2026).
;;
;; These solutions rely on many helper functions from
;; [my AoC utils library](https://narimiran.github.io/aoc-utils/),
;; feel free to check it out and use it in your code:
;; see [how to install](https://github.com/narimiran/aoc-utils#installing).
;;
;; Here is how this looked in
;; [2024](https://narimiran.github.io/aoc2024/) and
;; [2025](https://narimiran.github.io/aoc2025/).
;; And if you want to see my solutions for all years in many different languages
;; (Clojure, Common Lisp, Elixir, Nim, OCaml, Python, Racket), check
;; [this repo's readme](https://github.com/narimiran/aoc2026) for links.
;;
;;
;;
;;
;; &nbsp;
;;
;;
;; ## AoC 2026
;;
;; Task                                                              | Notebook            | Highlights                     | Comment
;; ---                                                               | ---                 | ---                            | ---
;; Day 0                                                             | [aoc-utils](https://narimiran.github.io/aoc-utils/) | | Helper package I'll use for each task.
;; [Dusty Shed](https://adventofcode.com/2026/day/1)                 | [day01](day01.html) | frequencies                    | Nice and easy for a the start.
;; [Fulminating Farmland](https://adventofcode.com/2026/day/2)       | [day02](day02.html) | zipmap                         | Simpler with some math.
;; [Foggy Forest](https://adventofcode.com/2026/day/3)               | [day03](day03.html) | aoc/do-count                   | Rare AoC grid without pathfinding.
;; [Perilous Pier](https://adventofcode.com/2026/day/4)              | [day04](day04.html) | every?                         | Finding cycles without `mod`.
;; [Rhythmic Factory](https://adventofcode.com/2026/day/5)           | [day05](day05.html) | juxt                           | BFS
;; [Obscured Airfield](https://adventofcode.com/2026/day/6)          | [day06](day06.html) | reduced                        | Peeling an onion.
;; [Lava Flows](https://adventofcode.com/2026/day/7)                 | [day07](day07.html) | merge-with                     | Part 2 needs to be (Gauss-Jordan) eliminated!
;; [Word Pass](https://adventofcode.com/2026/day/8)                  | [day08](day08.html) |                                | Recursion time.
;; [Peaceful Parlor](https://adventofcode.com/2026/day/9)            | [day09](day09.html) | constantly                     | Easier than I initially thought.
;; [Icy Expanse](https://adventofcode.com/2026/day/10)               | [day10](day10.html) | aoc/traverse                   | A star is born.
;; [Sprawling Warehouse](https://adventofcode.com/2026/day/11)       | [day11](day11.html) | cond->                         | part 1 -> 2 trap
;; [Unfathomable Workshop](https://adventofcode.com/2026/day/12)     | [day12](day12.html) | pmap                           | The hardest one this year?
