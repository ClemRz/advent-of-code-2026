(ns aoc.day-1.core-test
  (:require [aoc.day-1.core :refer :all]
            [clojure.test :refer :all]))

(def test-input "")

(deftest -main-test
  (is (= ? (-main test-input )) "Part #1"))
