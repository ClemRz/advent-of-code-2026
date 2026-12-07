(ns aoc.day-7.core-test
  (:require [aoc.day-7.core :refer :all]
            [clojure.string :as str]
            [clojure.test :refer :all]))

(def input (str/split-lines "A is at 10606,13707\nB is +17,-161 from A\nC is -91,+60 from D\nE is at 10379,13888\nG is +0,-0 from H\nSHOVEL is between F and C\nF is at 9960,13817\nD is between E and B"))

(deftest solve-test
  (is (= {:a {:pos [1 1]}}
         (solve {:a {:pos [1 1]}}
                {:k :a :type :location :pos [1 1]})))
  (is (= {:a {:pos [1 1]}
          :b {:pos [2 0]}}
         (solve {:a {:pos [1 1]}}
                {:k :b :type :translation :from :a :trans [+1 -1]})))
  (is (= {:a {:pos [1 1]}
          :b {:pos [3 3]}
          :c {:pos [2 2]}}
         (solve {:a {:pos [1 1]}
                 :b {:pos [3 3]}}
                {:k :c :type :halfway :between [:a :b]}))))

(deftest -main-test
  (is (= [10185 13797] (-main input)) "Part #1")
  )
