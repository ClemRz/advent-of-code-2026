(ns aoc.day-8.core
  (:require [aoc.utils :refer [read-input]]
            [clojure.math :refer [ceil sqrt]]))

;        v
;01 abcdea
;        vv
;02 bcdeacb
;   ^^    vvv
;03 cdeacbedc
;   ^^^     vvvv
;04 deacbedccaeD
;   ^^^^       vvvvv
;05 eacbedccaeDEBCAE
;   ^^^^^          vvvvvv
;06 acbedccaeDEBCAECDebca <<< We need to know the length of this so we don't compute more steps than necessary
;   ^^^^^^              vvvvvvv
;07 cbedccaeDEBCAECDebcaaccdebc <<< DON'T NEED
;   ^^^^^^^                   vvvvvvvv
;08 bedccaeDEBCAECDebcaaccdebcdeaccdeb <<< DON'T NEED
;   ^^^^^^^^                         vvvvvvvvv
;09 edccaeDEBCAECDebcaaccdebcdeaccdebbedeaccde <<< DON'T NEED
;   ^^^^^^^^^                                vvvvvvvvvv
;10 dccaeDEBCAECDebcaaccdebcdeaccdebbedeaccdeacbedeaccd <<< DON'T NEED
;   ^^^^^^^^^^                                        vvvvvvvvvvv
;11 ccaeDEBCAECDebcaaccdebcdeaccdebbedeaccdeacbedeaccDCEACBEDeacc <<< DON'T NEED
;
;resulting-length >= steps - step + total-length - cap + length
;step (step + 1) / 2 - step >= steps - step + total-length - cap + length
;step^2 + step - 2step >= 2(steps + total-length - cap + length) - 2step
;step^2 + step - 2(steps + total-length - cap + length) >= 0

(defn parse
  [[seed start length]]
  {:seed   (vec (nthrest seed 6))
   :start  (parse-long (re-find #"\d+" start))
   :length (parse-long (re-find #"\d+" length))})

(defn solve-n
  "Returns n assuming that S is the sum of the first n positive integers"
  [S]
  (long (ceil (/ (- (sqrt (+ 1 (* 8 S))) 1) 2))))

(defn solve-S
  "Returns the sum of the first n positive integers"
  [n]
  (/ (* n (inc n)) 2))

(defn count-steps
  [seed cap]
  (let [seed-length (count seed)
        steps (solve-n (- cap seed-length))]
    {:steps        steps
     :total-length (+ (solve-S steps) seed-length)}))

(defn extend-once
  [seed n]
  (->> (subvec seed 0 n)
       rseq
       (into seed)))

(defn extend
  [seed steps]
  (reduce
    (fn [s step]
      (subvec (extend-once s step) 1))
    seed
    (range 1 (inc steps))))

(defn extract
  [length cap total-length steps step extended]
  (let [start (+ (- steps step) (- total-length cap) -1)]
    (apply str (reverse (subvec extended start (+ start length))))))

(defn -main
  ([input]
   (-main 0 input))
  ([offset input]
   (let [{:keys [seed start length]} (parse input)
         cap (+ (dec (+ start offset)) length)
         {:keys [steps total-length]} (count-steps seed cap)
         step (solve-n (- (+ steps total-length length) cap))]
     (->> (extend seed step)
          (extract length cap total-length steps step)))))

(comment
  ;; Part #1: "pdtcsgcmgdtcmwpd"
  ;; 8 msecs
  (time (read-input -main))

  ;; Part #2: "wpdtmcsgwpddgmwp"
  ;; 1609 msecs
  (time (read-input (partial -main 100000000000000))))