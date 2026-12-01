(ns aoc.day-1.core
  (:require [aoc.utils :refer [read-input]]))

(defn -main
  [f input]
  (->> (frequencies input)
       (sort-by second f)
       (take 3)
       (transduce (map (comp parse-long first)) *)))

(comment
  ;; Part #1: 26547168
  ;; 4.09325 msecs
  (time (read-input (partial -main >)))

  ;; Part #2: 44242704
  ;; 6.235916 msecs
  (time (read-input (partial -main <))))