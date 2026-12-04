(ns aoc.day-3.core-test
  (:require [aoc.day-3.core :refer :all]
            [clojure.string :as str]
            [clojure.test :refer :all]))

(deftest -main-test
  (is (= 1 (-main (str/split-lines "#...#\n.....\n.....\n.....\n#...#"))) "Part #1.1")
  (is (= 1 (-main (str/split-lines ".#..#\n.....\n.....\n.#..#\n....."))) "Part #1.2")
  (is (= 1 (-main (str/split-lines ".....\n.....\n.##..\n.##..\n....."))) "Part #1.3")
  (is (= 1 (-main (str/split-lines "#.###\n.##.#\n##.##\n.#.#.\n.##.#"))) "Part #1.4")
  (is (= 2 (-main (str/split-lines "#..#\n.##.\n.##.\n#..#"))) "Part #1.5")
  (is (= 2 (-main (str/split-lines "#...#\n.....\n..#.#\n.....\n#.#.#"))) "Part #1.6")
  (is (= 2 (-main (str/split-lines "#...#..\n.......\n..#...#\n.......\n#...#..\n.......\n..#...#"))) "Part #1.7")
  (is (= 2 (-main (str/split-lines ".##..\n.##.#\n.....\n#.##.\n..##."))) "Part #1.8")
  (is (= 5 (-main (str/split-lines "#.#.#\n.....\n#.#.#\n.....\n#.#.#"))) "Part #1.9")
  (is (= 30 (-main (str/split-lines "#####\n#####\n#####\n#####\n#####"))) "Part #1.10"))