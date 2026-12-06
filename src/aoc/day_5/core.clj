(ns aoc.day-5.core
  (:require [aoc.utils :refer [read-input]]
            [clojure.math.combinatorics :as combo]
            [clojure.string :as str]))

(defn parse-button
  [button-str]
  (cond
    ;; [oct]
    (= button-str "oct") {:operation :octal}
    ;; [bksp]
    (= button-str "bksp") {:operation :backspace}
    ;; [*A]
    (= (first button-str) \*) {:operation :multiply :a (parse-long (subs button-str 1))}
    ;; [/A]
    (= (first button-str) \/) {:operation :divide :a (parse-long (subs button-str 1))}
    ;; [A->B]
    (str/includes? button-str "->") (let [[a b] (map parse-long (str/split button-str #"->"))]
                                      {:operation :replace :a a :b b})
    ;; [A]
    :else {:operation :append :a (parse-long button-str)}))

(defn parse-buttons
  [input]
  (->> (first input)
       (re-seq #"\[([^\]]+)\]")
       (map (comp parse-button second))))

(defn compute
  [screen {:keys [operation a b]}]
  (let [result (condp = operation
                 :append (if (zero? screen) a (+ (* screen 10) a))
                 :multiply (* a screen)
                 :divide (quot screen a)                    ; (when (zero? a) :no-bueno)
                 :replace (parse-long (str/replace (str screen) (re-pattern (str a)) (str b)))
                 :octal (parse-long (format "%o" screen))
                 :backspace (quot screen 10))]
    (if (> result 9999)
      screen
      result)))

(defn -main
  [presses input]
  (transduce
    (comp (mapcat (partial combo/selections (parse-buttons input)))
          (map (partial reduce compute 0))
          (distinct)
          #_(take 9999))
    + (range 1 (inc presses))))

(comment
  ;; Part #1: 27059
  ;; 22 msecs
  (time (read-input (partial -main 3)))

  )