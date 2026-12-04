(ns aoc.day-4.core
  (:require [aoc.utils :refer [read-input]]))

(def all-wildcards (re-pattern "\\?+"))
(def no-wildcard (re-pattern "[^?]+"))
(def ? \?)

(defn normalize
  [s n]
  (let [m (mod (count s) n)]
    (apply str s (take (- n m) (drop m s)))))

(defn conflict?
  [& chrs]
  (let [[a b & more] (distinct chrs)]
    (cond
      (some? more) true
      (some? b) (not (or (= a b) (= a ?) (= b ?)))
      :else false)))

(defn drop?
  [wildcards? s n]
  (let [partitions (->> (normalize s n) (partition n))]
    (if wildcards?
      (->> partitions (apply map conflict?) (some true?))
      (->> partitions (apply =) not))))

(defn cost-2
  [wildcards? s]
  (->> (range 1 ##Inf)
       (drop-while (partial drop? wildcards? s))
       first))

(defn cost
  [s]
  (cond
    (re-matches all-wildcards s) 1
    (re-matches no-wildcard s) (cost-2 false s)
    :else (cost-2 true s)))

(defn -main
  [part-2? input]
  (if part-2?
    (cost (apply str input))
    (transduce (map cost) + input)))

(comment
  ;; Part #1: 7971
  ;; 65 msecs
  (time (read-input (partial -main false)))

  ;; Part #2: 1655
  ;; 1631 msecs
  (time (read-input (partial -main true)))
  )