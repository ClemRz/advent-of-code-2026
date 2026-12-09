(ns aoc.day-8.core-test
  (:require [aoc.day-8.core :refer :all]
            [clojure.string :as str]
            [clojure.test :refer :all]))



(deftest -main-test
  (is (= "dceacbed" (-main (str/split-lines "Seed: abcde\nPassword start: 60\nPassword length: 8"))) "Part #1")
  ;; too slow:
  #_(is (= "edebcaac" (-main 100000000000000 (str/split-lines "Seed: abcde\nPassword start: 60\nPassword length: 8"))) "Part #2"))
