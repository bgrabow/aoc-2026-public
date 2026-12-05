(ns aoc.2026.day-02
  (:require [clojure.java.io :as io]
            [clojure.set :as set]
            [clojure.string :as str]))

(def pattern (mapv char "roygbv"))

(def pattern-width (count pattern))

(def positions (into {} (map vector pattern (range))))

(defn part-1
  []
  (let [input (slurp (io/resource "input-02.txt"))]
    (:cost
      (reduce (fn [acc next]
                (let [distance (inc (rem (+ (dec pattern-width) (- (get positions next) (:pos acc))) pattern-width))
                      pos (rem (+ (:pos acc) distance) pattern-width)]
                  (-> acc (assoc :pos pos) (update :cost + distance))))
        {:pos 0 :cost 0}
        (str/trim input)))))

(defn part-2
  []
  (let [fs (frequencies (str/trim (slurp (io/resource "input-02.txt"))))
        optimal-path (into []
                       (apply concat
                         (for [c "rvbgo"]
                           (repeat (get fs c) c))))]
    (:cost
      (reduce (fn [acc next]
                (let [distance (inc (rem (+ (dec pattern-width) (- (get positions next) (:pos acc))) pattern-width))
                      pos (rem (+ (:pos acc) distance) pattern-width)]
                  (-> acc (assoc :pos pos) (update :cost + distance))))
        {:pos 0 :cost 0}
        optimal-path))))
