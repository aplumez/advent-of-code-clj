(ns advent-of-code-clj.2026.day02
  (:require
   [advent-of-code-clj.core :refer [puzzle]]
   [clojure.string :as string]))

(def input (-> (puzzle 2026 2)
               (string/split #"")
               (drop-last)))

(def ^:private order ["r" "o" "y" "g" "b" "v"])

(defn- compute-steps
  [order current next]
  (let [current-idx (.indexOf order current)
        next-idx (.indexOf order next)
        nb-steps (if (> next-idx current-idx)
                   (- next-idx current-idx)
                   (- 6 (- current-idx next-idx)))]
    nb-steps))

(defn- compute-total
  [input seq-order]
  (reduce (fn [[steps current] next]
            (let [nb-steps (compute-steps seq-order current next)]
              [(+ steps nb-steps) next]))
          [0 "r"]
          input))

(def solution1
  (-> input
      (compute-total order)
      first))

(defn- ordered-input
  [m order]
  (->> order
       (filter #(contains? m %))
       (map (fn [k]
              (repeat (get m k) k)))))

(def solution2
  (-> input
      frequencies
      (ordered-input (reverse ["o" "y" "g" "b" "v" "r"]))
      flatten
      (compute-total order)
      first))
