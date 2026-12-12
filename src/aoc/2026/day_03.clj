(ns aoc.2026.day-03
  (:require [clojure.java.io :as io]
            [clojure.set :as set]
            [clojure.string :as str]))

(def input (slurp (io/resource "input-03.txt")))

(defn index-2d
  [colls]
  (into {}
    (apply concat
      (map-indexed
        (fn [y coll]
          (map-indexed
            (fn [x a] [[x y] a])
            coll))
        colls))))

(def trees
  (into #{}
    (map first
      (filter
        (fn [[_p a]] (= a \#))
        (index-2d (str/split-lines input))))))

(defn rotate-cw
  [v]
  (let [[x y] v]
    [(- y) x]))

(defn rotate-ccw
  [v]
  (let [[x y] v]
    [y (- x)]))

(comment
  (take 5 (iterate rotate-ccw [1 2]))
  (take 5 (iterate rotate-cw [1 2])))

(defn v+
  [v1 & vs]
  (reduce #(mapv + %1 %2) v1 vs))

(defn v-
  [v1 & vs]
  (reduce #(mapv - %1 %2) v1 vs))

(defn square-coords-cw
  [t1 t2]
  (let [d (mapv - t2 t1)
        ds (take 3 (iterate rotate-cw d))]
    (set (reductions v+ t1 ds))))

(defn square-coords-ccw
  [t1 t2]
  (let [d (mapv - t2 t1)
        ds (take 3 (iterate rotate-ccw d))]
    (set (reductions v+ t1 ds))))

(defn squares-coords
  [t1 t2]
  [(square-coords-ccw t1 t2)
   (square-coords-cw t1 t2)])

(defn squares
  [trees t1 t2]
  (let [[x1 y1] t1
        [x2 y2] t2]
    (when (and (not= t1 t2)
            (or (= x1 x2) (= y1 y2)))
      (not-empty
        (filter
          (fn [ps] (empty? (set/difference (set ps) trees)))
          (squares-coords t1 t2))))))

(defn part-1
  []
  (count
    (reduce into #{}
      (for [t1 trees
            t2 trees
            :when (not= t1 t2)]
        (squares trees t1 t2)))))

(defn squares-any-rotation
  [trees t1 t2]
  (when (not= t1 t2)
    (not-empty
      (filter
        (fn [ps] (empty? (set/difference (set ps) trees)))
        (squares-coords t1 t2)))))

(defn part-2
  []
  (/ (reduce +
       (map count
         (for [t1 trees
               t2 trees
               :when (not= t1 t2)]
           (squares-any-rotation trees t1 t2)))) 8))
