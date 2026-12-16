(ns solutions-test
  (:require
   [aoc-utils.core :as aoc]
   day01
   day02
   day03
   day04
   day05
   day06
   day07
   day08
   day09
   day10
   day11
   day12
   [clojure.test :refer [deftest is]]))



(defmacro check-day [day test-results real-results]
  (let [day        (format "%02d" day)
        full-day   (str "day" day)
        main-func  (symbol full-day "-main")
        test-name  (symbol (str full-day "-test"))
        test-input (str day "_test")]
    `(deftest ~test-name
       (when ~test-results
         (is (= ~test-results (~main-func (aoc/read-input ~test-input)))))
       (is (= ~real-results (~main-func (aoc/read-input ~day)))))))


(check-day 1 [186276 193050] [165807936 302342992])
(check-day 2 [23 103] [3228 5443])
(check-day 3 [2 4] [368 2072])
(check-day 4 [16 29] [8073 1861])
(check-day 5 [4268 35332647] [14845 42224328])
(check-day 6 nil [603 [27 45]])
(check-day 7 [[10185 13797] nil] [[19882 18885] [10222 15567]])
(check-day 8 ["dceacbed" "edebcaac"] ["hfdwnrcnqcdwnqhf" "rchfddcqnrchfnwd"])
(check-day 9 [290521 662985] [8019015902 8736912679])
(check-day 10 [48384 11424] [39009484800 805711872])
(check-day 11 [3545 40] [14149136 128582293467940])
(check-day 12 19472200 897762800925882)
