(ns aoc.day-5.core-test
  (:require [aoc.day-5.core :refer :all]
            [clojure.test :refer :all]))

(deftest compute-test
  (is (= 3 (compute 0 {:operation :append :a 3})))
  (is (= 33 (compute 3 {:operation :append :a 3})))
  (is (= 425 (compute 42 {:operation :append :a 5})))
  (is (= 0 (compute 0 {:operation :multiply :a 11})))
  (is (= 1353 (compute 123 {:operation :multiply :a 11})))
  (is (= 16 (compute 118 {:operation :divide :a 7})))
  (is (= 2 (compute 16 {:operation :divide :a 7})))
  (is (= 808 (compute 101 {:operation :replace :a 1 :b 8})))
  (is (= 1110 (compute 10 {:operation :replace :a 1 :b 111})))
  (is (= 8 (compute 0 {:operation :replace :a 0 :b 8})))
  (is (= 4 (compute 4 {:operation :replace :a 0 :b 8})))
  (is (= 173 (compute 123 {:operation :octal})))
  (is (= 255 (compute 173 {:operation :octal})))
  (is (= 2 (compute 26 {:operation :backspace})))
  (is (= 0 (compute 2 {:operation :backspace}))))

(deftest -main-test
  (is (= 4268 (-main 3 ["[9] [*9] [/2] [1->9] [oct] [bksp]"])) "Part #1")
  #_(is (= 35332647 (-main 8 ["[9] [*9] [/2] [1->9] [oct] [bksp]"])) "Part #2")
  )