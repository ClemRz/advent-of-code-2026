(ns aoc.day-9.core
  (:require [aoc.utils :refer [parse-matrix read-input]]))

(def wall \W)
(def obstruction \#)
(def damaged \.)
(def n-s \|)
(def e-w \-)
(def s-e \F)
(def s-w \7)
(def n-w \J)
(def n-e \L)

(def tiles [n-s e-w s-e s-w n-w n-e])

(def n-s_s-e_s-w #{n-s s-e s-w})
(def n-s_n-e_n-w #{n-s n-e n-w})
(def e-w_s-w_n-w #{e-w s-w n-w})
(def e-w_s-e_n-e #{e-w s-e n-e})
(def wall_obstruction_e-w_n-e_n-w #{wall obstruction e-w n-e n-w})
(def wall_obstruction_e-w_s-e_s-w #{wall obstruction e-w s-e s-w})
(def wall_obstruction_n-s_s-e_n-e #{wall obstruction n-s s-e n-e})
(def wall_obstruction_n-s_s-w_n-w #{wall obstruction n-s s-w n-w})

(def weights {n-s 2
              e-w 3
              s-e 5
              s-w 7
              n-e 11
              n-w 13})

(defn north
  [[x y]]
  [(dec x) y])

(defn east
  [[x y]]
  [x (inc y)])

(defn south
  [[x y]]
  [(inc x) y])

(defn west
  [[x y]]
  [x (dec y)])

(defn next-pos
  [from-pos x]
  ((condp = x
     :n north
     :s south
     :e east
     :w west) from-pos))

(defn get-x
  [directory from-pos x]
  (get directory (next-pos from-pos x) wall))

(defn socket?
  [direction to-pos]
  (boolean
    ((condp = direction
       :n n-s_s-e_s-w
       :s n-s_n-e_n-w
       :e e-w_s-w_n-w
       :w e-w_s-e_n-e) to-pos)))

(def not-socket? (complement socket?))

(defn blocked?
  [direction to-pos]
  (boolean
    ((condp = direction
       :n wall_obstruction_e-w_n-e_n-w
       :s wall_obstruction_e-w_s-e_s-w
       :e wall_obstruction_n-s_s-e_n-e
       :w wall_obstruction_n-s_s-w_n-w) to-pos)))

(def not-blocked? (complement blocked?))

(defn repair-with
  [m pos tile]
  (-> (assoc-in m [:directory pos] tile)
      (update-in [:index damaged] (partial remove #{pos}))
      (update-in [:index tile] conj pos)))

(defn is?
  [directory pos directions & fs]
  (every? true?
          (map (fn [direction f]
                 (f direction (get-x directory pos direction)))
               directions
               fs)))

(defn repair-once
  [{:keys [index directory] :as m}]
  (reduce
    (fn [{:keys [m repairs] :as acc} pos]
      (if-let [tile (cond
                      (is? directory pos [:n :w :s :e] socket? socket? not-socket? not-socket?) n-w
                      (is? directory pos [:n :w :s :e] not-blocked? not-blocked? blocked? blocked?) n-w
                      (is? directory pos [:n :e :s :w] socket? socket? not-socket? not-socket?) n-e
                      (is? directory pos [:n :e :s :w] not-blocked? not-blocked? blocked? blocked?) n-e
                      (is? directory pos [:s :e :n :w] socket? socket? not-socket? not-socket?) s-e
                      (is? directory pos [:s :e :n :w] not-blocked? not-blocked? blocked? blocked?) s-e
                      (is? directory pos [:s :w :n :e] socket? socket? not-socket? not-socket?) s-w
                      (is? directory pos [:s :w :n :e] not-blocked? not-blocked? blocked? blocked?) s-w
                      (is? directory pos [:n :s :e :w] socket? socket? not-socket? not-socket?) n-s
                      (is? directory pos [:n :s :e :w] not-blocked? not-blocked? blocked? blocked?) n-s
                      (is? directory pos [:e :w :n :s] socket? socket? not-socket? not-socket?) e-w
                      (is? directory pos [:e :w :n :s] not-blocked? not-blocked? blocked? blocked?) e-w)]
        {:m (repair-with m pos tile) :repairs (inc repairs)}
        acc))
    {:m m :repairs 0}
    (get index damaged)))

(defn repair
  [m]
  (let [{:keys [m repairs]} (repair-once m)]
    (cond
      (zero? repairs) m
      :else (recur m))))

(defn position-factor
  [[x y]]
  (inc (+ x (* y 1000))))

(defn weigh
  [{:keys [index]}]
  (transduce
    (map
      (fn [[tile positions]]
        (* (get weights tile 0)
           (transduce (map position-factor) + 0 positions))))
    + 0 index))

(defn closed?
  [{:keys [index]}]
  (empty? (get index damaged)))

(defn stuck?
  [{:keys [directory] :as m}]
  (-> directory :stuck-at boolean))

(defn next-dir
  [directory pos input-direction]
  (condp = (get directory pos)
    n-s input-direction
    e-w input-direction
    n-e (if (= input-direction :s) :e :n)
    n-w (if (= input-direction :s) :w :n)
    s-e (if (= input-direction :n) :e :s)
    s-w (if (= input-direction :n) :w :s)
    nil))

(defn visit
  [{:keys [directory]}]
  (let [start [0 0]]
    (when (#{e-w s-e n-e} (get directory start))
      (loop [pos start
             direction :e
             visits 1]
        (let [pos' (next-pos pos direction)]
          (when (socket? direction (get directory pos' wall))
            (if (= pos' start)
              visits
              (recur pos' (next-dir directory pos' direction) (inc visits)))))))))

(defn one-closed-loop?
  [m ref]
  (and (closed? m)
       (= (visit m) ref)))

(defn candidates
  [{:keys [directory]} pos]
  (let [[n s e w] (map (partial get-x directory pos) [:n :s :e :w])]
    (cond->> tiles
             (blocked? :n n) (remove #{n-s n-e n-w})
             (blocked? :s s) (remove #{n-s s-e s-w})
             (blocked? :e e) (remove #{e-w n-e s-e})
             (blocked? :w w) (remove #{e-w n-w s-w}))))

(defn branches [{:keys [index] :as m}]
  (when-let [pos (first (get index damaged))]
    (let [cs (candidates m pos)]
      (if (seq cs)
        (for [tile cs]
          (repair (repair-with m pos tile)))
        (list (assoc-in m [:directory :stuck-at] pos))))))

(defn solve
  [{:keys [index] :as m}]
  (let [ref (- (:size m) (count (get index obstruction)))]
    (loop [stack (list (list m))
           visited (transient #{})]
      (when-let [[brs & more] (seq stack)]
        (if-let [ms (seq brs)]
          (let [{:keys [directory] :as m'} (first ms)
                stack (conj more (rest ms))]
            (cond
              (visited directory) (recur stack visited)
              (one-closed-loop? m' ref) m'
              (closed? m') (recur stack (conj! visited directory))
              (stuck? m') (recur stack (conj! visited directory))
              :else (recur (conj stack (branches m')) (conj! visited directory))))
          (recur more visited))))))

(defn base-repair
  [input]
  (-> input parse-matrix repair))

(def m-base-repair (memoize base-repair))

(defn -main
  [close? input]
  (cond-> (m-base-repair input)
          close? solve
          :always weigh))

(comment
  ;; Part #1: 8001818878
  ;; 8411 msecs
  (time (read-input (partial -main false)))

  ;; Part #2:
  ;;  msecs
  (time (read-input (partial -main true)))

  )