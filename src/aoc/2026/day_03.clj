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

(defn trees
  [input]
  (into #{}
    (map first
      (filter
        (fn [[_p a]] (= a \#))
        (index-2d (str/split-lines input))))))

(def my-trees (trees input))

(defn rotate-cw
  [v]
  (let [[x y] v]
    [(- y) x]))

(defn rotate-ccw
  [v]
  (let [[x y] v]
    [y (- x)]))

(comment
  (take 5 (iterate rotate-ccw [5 7]))
  (take 5 (iterate rotate-cw [5 7])))

(defn v+
  [v1 v2]
  (mapv + v1 v2))

(defn v-
  [v1 v2]
  (mapv - v1 v2))

(defn square-coords-cw
  [t1 t2]
  (let [d (v- t2 t1)
        ds (take 3 (iterate rotate-cw d))]
    (set (reductions v+ t1 ds))))

(defn fast-square-coords-cw
  [t1 t2]
  (let [d (v- t2 t1)]
    #{t1 t2 (v+ t2 (rotate-cw d)) (v+ t1 (rotate-cw d))}))

(defn fast-square-coords-ccw
  [t1 t2]
  (let [d (v- t2 t1)]
    #{t1 t2 (v+ t2 (rotate-ccw d)) (v+ t1 (rotate-ccw d))}))

(defn visualize
  [ps]
  (let [ps (set ps)
        x-max (reduce max 0 (map first ps))
        x-min (reduce min 0 (map first ps))
        y-max (reduce max 0 (map second ps))
        y-min (reduce min 0 (map second ps))]
    (str/join \newline
      (for [y (range y-max (dec y-min) -1)]
        (apply str
          (for [x (range x-min (inc x-max) 1)]
            (if (contains? ps [x y]) \# \.)))))))

(comment
  (visualize (fast-square-coords-cw [3 3] [5 4]))
  (visualize (fast-square-coords-ccw [3 3] [4 1]))


  )

(defn square-coords-ccw
  [t1 t2]
  (let [d (mapv - t2 t1)
        ds (take 3 (iterate rotate-ccw d))]
    (set (reductions v+ t1 ds))))

(defn squares-coords
  [t1 t2]
  [(square-coords-ccw t1 t2)
   (square-coords-cw t1 t2)])

(defn fast-squares-coords
  [t1 t2]
  [(fast-square-coords-ccw t1 t2)
   (fast-square-coords-cw t1 t2)])

(comment
  (fast-squares-coords [3 3] [5 4])
  (fast-squares-coords [3 3] [4 1])
  (#{[2 5] [3 3] [5 4] [6 2]} #{[3 3] [5 4] [4 1] [4 6]}))

(defn squares
  [trees t1 t2]
  (let [[x1 y1] t1
        [x2 y2] t2]
    (when (and (not= t1 t2)
            (or (= x1 x2) (= y1 y2)))
      (not-empty
        (filter
          (fn [ps] (empty? (set/difference (set ps) trees)))
          (fast-squares-coords t1 t2))))))

(defn part-1
  [trees]
  (count
    (reduce into #{}
      (for [t1 trees
            t2 trees
            :when (not= t1 t2)]
        (squares trees t1 t2)))))

(comment
  (part-1 my-trees))

(defn squares-any-rotation
  [trees t1 t2]
  (when (not= t1 t2)
    (not-empty
      (filter
        (fn [ps] (every? (fn [p] (contains? trees p)) ps))
        (fast-squares-coords t1 t2)))))

(defn part-2
  [trees]
  (/ (reduce +
       (map count
         (for [t1 trees
               t2 trees
               :when (not= t1 t2)]
           (squares-any-rotation trees t1 t2)))) 8))

(def examples
  [(str
     "#.###\n"
     ".##.#\n"
     "##.##\n"
     ".#.#.\n"
     ".##.#")
   (str "..#....\n....#..\n.#....#\n...#...\n#....#.\n..#....\n....#..")])

(comment
  (part-2 my-trees)
  (part-2 (trees (first examples)))
  (part-2 (trees (second examples)))
  (let [trees (trees (second examples))]
    (for [t1 trees
          t2 trees
          :when (not= t1 t2)]
      (squares-any-rotation trees t1 t2))))
