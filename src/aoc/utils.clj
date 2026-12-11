(ns aoc.utils
  (:require [clojure.java.io :as io])
  (:import (java.io BufferedReader IOException)))

(defn char-seq
  "Returns the chars of text from rdr as a lazy sequence.
  rdr must implement java.io.BufferedReader."
  [^BufferedReader rdr]
  (when-let [chr (.read rdr)]
    (when-not (neg? chr)
      (cons (char chr) (lazy-seq (char-seq rdr))))))

(defn read-x
  [x-seq path handler]
  (let [file (io/file path)]
    (when-not (.exists file)
      (throw (ex-info (str "File not found: " path) {:type :file-error :path path})))
    (try
      (with-open [rdr (io/reader file)]
        (let [lzy-sq (x-seq rdr)]
          (when (empty? lzy-sq)
            (throw (ex-info (str "File has no data: " path) {:type :empty-file :path path})))
          (handler lzy-sq)))
      (catch IOException e (throw (ex-info (str "Cannot read file: " path) {:type :file-error :path path} e))))))

(def read-lines (partial read-x line-seq))
(def read-chars (partial read-x char-seq))

(defn read-input
  ([handler]
   (read-input read-lines handler))
  ([rdr handler]
   (-> *ns* (str ".txt") io/resource (rdr handler))))

(defn print-matrix
  [{:keys [directory width height]}]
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
  (as-> (->> lines
             (map-indexed parse-row)
             (mapcat identity)
             ((juxt identity index directory))
             (zipmap [:matrix :index :directory])) m
        (assoc m :width (-> lines first count)
                 :height (count lines))
        (assoc m :max-x (-> m :width dec)
                 :max-y (-> m :height dec)
                 :size (* (:width m) (:height m)))))
