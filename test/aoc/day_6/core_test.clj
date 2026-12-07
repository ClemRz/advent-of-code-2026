(ns aoc.day-6.core-test
  (:require [aoc.day-6.core :refer :all]
            [clojure.string :as str]
            [clojure.test :refer :all]))

(def input (str/split-lines "7-8\n6-9,8\n1-4,6\n5-7,6,2\n9-2,4\n3-1\n8-3"))

(deftest -main-test
  (is (= "6" (-main nil input)) "Part #1")
  (is (= [12 22] (-main {:samples {"1" [11 20]
                                   "2" [10 22]
                                   "3" [12 20]}
                         :k       "7"} input)) "Part #2"))