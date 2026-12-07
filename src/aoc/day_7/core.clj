(ns aoc.day-7.core
  (:require [aoc.utils :refer [read-input]]))

(def is-at #"([A-Z]+) is at (\d+),(\d+)")
(def is-from #"([A-Z]+) is ([+-]\d+),([+-]\d+) from ([A-Z]+)")
(def is-between #"([A-Z]+) is between ([A-Z]+) and ([A-Z]+)")
(def matchers [is-at is-from is-between])

(defn avg
  [a b]
  (/ (+ a b) 2))

(defn parse-line
  [s]
  (let [[[is-at? A & pos]
         [is-from? B x y D]
         [is-between? C & nodes]] (map #(re-matches % s) matchers)]
    (cond
      is-at? {:k A :type :location :pos (map parse-long pos)}
      is-from? {:k B :type :translation :trans (map parse-long [x y]) :from D}
      is-between? {:k C :type :halfway :between nodes})))

(defn parse
  [input]
  (transduce
    (map parse-line)
    (completing
      (fn [acc {:keys [k] :as parsed}]
        (assoc acc k parsed)))
    {} input))

(defn position
  [m k]
  (some->> (get m k) :pos))

(defn positions
  [m ks]
  (let [res (map (partial position m) ks)]
    (when (every? some? res)
      res)))

(defn solve
  [m {:keys [type from between trans k pos]}]
  (let [res (condp = type
              :translation (some->> (position m from) (map + trans))
              :halfway (some->> (positions m between) (apply map avg))
              :location pos)]
    (when (some? res)
      (assoc-in m [k :pos] res))))

(defn conflict-resolver
  [{pos1 :pos :as v1} v2]
  (if (some? pos1) v1 v2))

(defn search
  [m start]
  (let [{:keys [type from between k] :as node} (get m start)]
    (or (solve m node)
        (condp = type
          :translation (search m from)
          :halfway (search (apply merge-with conflict-resolver (map (partial search m) between)) start)))))

(defn -main
  [input]
  (-> input parse (search "SHOVEL") (get "SHOVEL") :pos))

(comment
  ;; Part #1: 14260,19169
  ;; 40 msecs
  (time (read-input -main))

  )