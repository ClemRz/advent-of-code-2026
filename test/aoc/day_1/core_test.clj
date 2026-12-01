(ns aoc.day-1.core-test
  (:require [aoc.day-1.core :refer :all]
            [clojure.string :as str]
            [clojure.test :refer :all]))

(def test-input (str/split-lines "57\n57\n55\n57\n76\n78\n57\n45\n43\n78\n43\n76\n43\n78\n57\n45\n57\n76\n43\n43\n76"))

(deftest -main-test
  (is (= 186276 (-main > test-input)) "Part #1")
  (is (= 193050 (-main < test-input)) "Part #1"))
