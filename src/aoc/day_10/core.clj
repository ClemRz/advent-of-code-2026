(ns aoc.day-10.core
  (:require [aoc.utils :refer [parse-matrix read-input]]
            [clojure.math :refer [pow sqrt]]
            [clojure.string :as str]))

(def robot \@)
(def shelter \S)
(def paths \.)

(def robot-re #"@")

(defn parse-mazes
  [coll]
  (loop [c coll
         acc '()]
    (let [[c1 [_ & c2]] (split-with seq c)
          acc' (cons c1 acc)]
      (if (seq c2)
        (recur c2 acc')
        acc'))))

(defn split-mazes
  [[_ start-row :as rows]]
  (let [width (inc (count (second (str/split start-row robot-re))))]
    (apply map vector (map (comp #(map (partial cons \#) %) #(partition width %) rest) rows))))

(defn reconstruct
  [target parents]
  (loop [curr target
         path ()]
    (if (nil? curr)
      (vec path)
      (recur (get parents curr) (conj path curr)))))

(defn distance
  [a b]
  (sqrt (reduce + (map (comp #(pow % 2) -) b a))))

(defn neighbors
  [graph node]
  (filter #(= 1.0 (distance node %)) graph))

(defn bfs
  [graph start target]
  (loop [frontier [start]
         visited {start nil}]
    (cond
      (empty? frontier) nil
      (contains? visited target) (reconstruct target visited)
      :else (let [[frontier' visited'] (reduce
                                         (fn [[f v] node]
                                           (let [nbrs (remove #(contains? v %) (neighbors graph node))]
                                             [(into f nbrs)
                                              (reduce #(assoc %1 %2 node) v nbrs)]))
                                         [[] visited] frontier)]
              (recur frontier' visited')))))

(defn solve
  [{:keys [index]}]
  (let [[[target] [start] graph] (map #(get index %) [shelter robot paths])]
    (bfs (cons target graph) start target)))

(defn -main
  [input]
  (->> (parse-mazes input)
       (map (comp #(map parse-matrix %) split-mazes))
       (transduce
         (map #(transduce (map (comp dec count solve)) + 0 %))
         * 1)))

(comment
  ;; Part #1: 37190016000
  ;; 511 msecs
  (time (read-input -main))
  )