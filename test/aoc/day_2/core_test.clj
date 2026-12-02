(ns aoc.day-2.core-test
  (:require [aoc.day-2.core :refer :all]
            [clojure.test :refer :all]))

(deftest -main-test
  (is (= 16 (-main false "obbvb")) "Part #1.1")
  (is (= 11 (-main false "roygbv")) "Part #1.2")
  (is (= 30 (-main false "vbgyor")) "Part #1.3")
  (is (= 35 (-main false "vvvvvv")) "Part #1.4")
  (is (= 32 (-main true "rybryb")) "Part #2.1")
  (is (= 33 (-main true "vrvbvg")) "Part #2.2")
  (is (= 55 (-main true "groovyyoyo")) "Part #2.3")
  (is (= 103 (-main true "roygbvroygbvroygbv")) "Part #2.4"))
