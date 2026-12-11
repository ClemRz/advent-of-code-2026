(ns aoc.day-9.core-test
  (:require [aoc.day-9.core :refer :all]
            [clojure.string :as str]
            [clojure.test :refer :all]))



(def one (str/split-lines "...#..\n......\nF...F.\nL..7..\n......\n...#.."))
(def two (str/split-lines "...\n.#.\n..."))
(def three (str/split-lines "..........\n.|.F..|...\n..|....-..\n...L.F-..J\nL...#...-.\n.....-...|\n..7#L..|..\n|.........\n..||..-.-.\n.........."))

(deftest -main-test
  (is (= 290521 (-main false one)) "Part #1.1")
  (is (= 50104 (-main false two)) "Part #1.2")
  (is (= 1853455 (-main false three)) "Part #1.3")
  (is (= 662985 (-main true one)) "Part #2.1")
  (is (= 2663193 (-main true three)) "Part #2.2"))
