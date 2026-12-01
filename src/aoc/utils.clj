(ns aoc.utils
  (:require [clojure.java.io :as io])
  (:import (java.io IOException)))

(defn read-lines
  [path handler]
  (let [file (io/file path)]
    (when-not (.exists file)
      (throw (ex-info (str "File not found: " path) {:type :file-error :path path})))
    (try
      (with-open [rdr (io/reader file)]
        (let [rows (line-seq rdr)]
          (when (empty? rows)
            (throw (ex-info (str "File has no data: " path) {:type :empty-file :path path})))
          (handler rows)))
      (catch IOException e (throw (ex-info (str "Cannot read file: " path) {:type :file-error :path path} e))))))

(defn read-input
  [handler]
  (-> *ns* (str ".txt") io/resource (read-lines handler)))

(defn print-matrix
  [directory width height]
  (println
    (reduce
      (fn [acc x]
        (-> (reduce
              (fn [acc y]
                (str acc (get directory [x y])))
              acc (range 0 width))
            (str "\n")))
      "" (range 0 height))))

(def neighbors
  (memoize
    (fn [[x y :as pos] width height]
      (reduce
        (fn [acc [x y :as p]]
          (cond-> acc
                  (and (not-any? neg? p)
                       (< x width)
                       (< y height)
                       (not= pos p)) (conj p)))
        (list)
        (for [x (range (dec x) (+ x 2))
              y (range (dec y) (+ y 2))]
          [x y])))))

(defn parse-row
  [r chr-row]
  (map-indexed (fn [i c] {:chr c :pos [r i]}) chr-row))

(defn index
  [matrix]
  (reduce
    (fn [acc {:keys [chr pos]}]
      (update acc chr conj pos))
    {} matrix))

(defn directory
  [matrix]
  (reduce
    (fn [acc {:keys [pos chr]}]
      (assoc acc pos chr))
    {} matrix))

(defn parse-matrix
  [lines]
  (-> (->> lines
           (map-indexed parse-row)
           (mapcat identity)
           ((juxt identity index directory))
           (zipmap [:matrix :index :directory]))
      (assoc :width (-> lines first count)
             :height (count lines))))
