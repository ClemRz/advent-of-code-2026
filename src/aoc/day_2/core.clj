(ns aoc.day-2.core
  (:require [aoc.utils :refer [read-chars read-input]]))

(def weights (zipmap "roygbv" (range)))

(defn distance
  [a b]
  (let [value (- b a)]
    (+ value (if (pos? value) 0 6))))

(defn reducer
  [{:keys [total previous]} c]
  (let [weight (get weights c)]
    {:total    (+ total (distance previous weight))
     :previous weight}))

(defn reducer-2
  [{:keys [total previous]} [weight times]]
  {:total    (+ total (distance previous weight) (* 6 (dec times)))
   :previous weight})

(defn sort-by-distance
  [m]
  (keep #(when-let [times (get m %)] [% times]) [0 5 4 3 2 1]))

(defn rearrange
  [chrs]
  (-> (frequencies chrs)
      (update-keys #(get weights %))
      sort-by-distance))

(defn -main
  [rearrange? input]
  (if rearrange?
    (->> (rearrange input)
         (reduce reducer-2 {:total 0 :previous 0})
         :total)
    (->> input
         (reduce reducer {:total 0 :previous 0})
         :total)))

(comment
  ;; Part #1: 3559
  ;; 4.052959 msecs
  (time (read-input read-chars (partial -main false)))

  ;; Part #2: 5833
  ;; 6.707916 msecs
  (time (read-input read-chars (partial -main true)))
  )