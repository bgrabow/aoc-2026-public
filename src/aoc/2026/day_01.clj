(ns aoc.2026.day-01
  (:require
    [clojure.java.io :as io]
    [clojure.string :as str]))

(defn part-1
  []
  (let [input (slurp (io/resource "input-01.txt"))
        top-3 (->> (str/split-lines input)
                   (map parse-long)
                   (frequencies)
                   (sort-by (comp - second))
                   (take 3))]
    (apply * (map first top-3))))

(defn part-2
  []
  (let [input (slurp (io/resource "input-01.txt"))
        top-3 (->> (str/split-lines input)
                   (map parse-long)
                   (frequencies)
                   (sort-by second)
                   (take 3))]
    (apply * (map first top-3))))
