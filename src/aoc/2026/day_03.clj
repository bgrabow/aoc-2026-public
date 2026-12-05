(ns aoc.2026.day-03
  (:require [clojure.java.io :as io]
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

(defn squares
  [trees t1 t2]
  (let [[x1 y1] t1
        [x2 y2] t2]
    (when (not= t1 t2)
      (not-empty
        (cond
          (= x1 x2) (let [d (- y1 y2)]
                      (filter (fn [ps] (every? #(contains? trees %) ps))
                        [#{[x1 y1] [x2 y2] [(- x1 d) y1] [(- x1 d) y2]}
                         #{[x1 y1] [x2 y2] [(- x1 d) y1] [(- x1 d) y2]}]))
          (= y1 y2) (let [d (- x1 x2)]
                      (filter (fn [ps] (every? #(contains? trees %) ps))
                        [#{[x1 y1] [x2 y2] [x1 (+ y1 d)] [x2 (+ y1 d)]}
                         #{[x1 y1] [x2 y2] [x1 (- y1 d)] [x2 (- y1 d)]}])))))))

(defn part-1
  []
  (count
    (reduce into #{}
      (for [t1 trees
            t2 trees]
        (squares trees t1 t2)))))
