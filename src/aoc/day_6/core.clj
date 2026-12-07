(ns aoc.day-6.core
  (:require [aoc.utils :refer [read-input]]
            [clojure.set :refer [union]]
            [clojure.string :as str]))

(def transformations [[[1 0] [0 1]]                         ; identity
                      [[0 -1] [1 0]]                        ; rotate 90°
                      [[-1 0] [0 -1]]                       ; rotate 180°
                      [[0 1] [-1 0]]                        ; rotate 270°
                      [[-1 0] [0 1]]                        ; flip x
                      [[1 0] [0 -1]]                        ; flip y
                      [[0 1] [1 0]]                         ; transpose (flip on main diagonal)
                      [[0 -1] [-1 0]]])                     ; anti-transpose

(defn multiply
  [A [x y]]
  [(+ (* (get-in A [0 0]) x) (* (get-in A [0 1]) y))
   (+ (* (get-in A [1 0]) x) (* (get-in A [1 1]) y))])

(defn subtract
  [[x1 y1] [x2 y2]]
  [(- x1 x2) (- y1 y2)])

(defn add
  [[x1 y1] [x2 y2]]
  [(+ x1 x2) (+ y1 y2)])

(defn lookup-all
  [ks matrix]
  (->> (map-indexed
         (fn [i row]
           (map-indexed
             (fn [j itm]
               (when (contains? ks itm)
                 {itm [i j]}))
             row)) matrix)
       flatten
       (remove nil?)
       (apply merge)))

(defn parse-line
  [graph s]
  (let [[node & neighbors] (str/split s #"-|,")]
    (reduce
      (fn [graph neighbor]
        (update graph neighbor conj node))
      (update graph node concat neighbors)
      neighbors)))

(defn parse-graph
  [coll]
  (reduce parse-line {} coll))

(defn enrich
  [graph]
  (-> (reduce
        (fn [acc [node neighbors]]
          (condp = (count neighbors)
            2 (update acc :corners conj node)
            3 (update acc :edges conj node)
            acc))
        {:graph graph} graph)
      (update :corners set)
      (update :edges set)))

(defn side-walk
  [nodes corners-and-edges corners]
  (let [corner (first corners)]
    (loop [node corner
           last-node nil
           visited [corner]]
      (let [[next-node] (->> (get nodes node)
                             (remove #{last-node})
                             (keep corners-and-edges))
            next-visited (conj visited next-node)]
        (if (contains? corners next-node)
          next-visited
          (recur next-node (last visited) next-visited))))))

(defn unvisited-neighbors
  [graph visited node]
  (->> (get graph node)
       (remove visited)
       first))

(defn unfold
  [{:keys [corners edges graph]}]
  (let [header (side-walk graph (union corners edges) corners)]
    (loop [matrix [header]
           row header
           visited (set header)]
      (let [[node :as next-row] (map (partial unvisited-neighbors graph visited) row)]
        (if (nil? node)
          matrix
          (recur (conj matrix next-row)
                 next-row
                 (union (set row) (set next-row))))))))

(defn middle
  [coll]
  (nth coll (/ (count coll) 2)))

(defn find-center
  [matrix]
  (middle (middle matrix)))

(defn transform
  "t = to - A · from"
  [transformation [_ [to from]]]
  (->> (multiply transformation from)
       (subtract to)))

(defn solve
  "Returns a map of transformation A and translation t that works on all given samples."
  [samples]
  (-> (->> transformations
           (map #(hash-map :t (map (partial transform %) samples)
                           :A %))
           (filter (comp (partial apply =) :t))
           first)
      (update :t first)))

(defn position
  "Returns the new position of k applying the transformation A and translation t on its coordinates.
  to = A · from + t"
  [k samples]
  (let [{:keys [A t]} (solve (dissoc samples k))]
    (-> (multiply A (get samples k))
        (add t))))

(defn -main
  [{:keys [samples k] :as setup} input]
  (let [matrix (-> input parse-graph enrich unfold)]
    (if (some? setup)
      (->> matrix
           (lookup-all (-> samples keys (conj k) set))
           (merge-with vector samples)
           (position k))
      (find-center matrix))))

(comment
  ;; Part #1: 1142
  ;; 26 msecs
  (time (read-input (partial -main nil)))

  ;; Part #2: 35,57
  ;; 29 msecs
  (time (read-input (partial -main {:samples {"1" [47 30]
                                              "2" [29 59]
                                              "3" [56 35]}
                                    :k       "2026"})))
  )