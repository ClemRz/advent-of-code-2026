(ns aoc.day-3.core
  (:require [aoc.utils :refer [parse-matrix read-input]]))

(def tree \#)

(defn in-bound?
  [{:keys [max-x max-y]} [x y]]
  (and (< x max-x) (< y max-y)))

(defn x-trees
  [trees [x y]]
  (filter (fn [[a b]] (and (> a x) (= b y))) trees))

(defn horizontal-distance
  [[a] [b]]
  (abs (- b a)))

(defn tree?
  [{:keys [directory]} dst [x y]]
  (= tree (get directory [x (+ y dst)])))

(defn y-count
  [m pos-1 acc pos-2]
  (cond-> acc
          (every? (partial tree? m (horizontal-distance pos-1 pos-2)) [pos-1 pos-2]) inc))

(defn x-count
  [{:keys [trees] :as m} acc pos]
  (cond->> acc
           (in-bound? m pos) (+ (reduce (partial y-count m pos) 0 (x-trees trees pos)))))

(defn -main
  [input]
  (let [{:keys [index] :as m} (parse-matrix input)
        trees (get index tree)
        m (assoc m :trees trees)]
    (reduce (partial x-count m) 0 trees)))

(comment
  ;; Part #1: 336
  ;; 209 msecs
  (time (read-input -main))

  )