(ns advent-of-code-clj.2026.day01
  (:require
   [advent-of-code-clj.core :refer [puzzle]]
   [clojure.string :as string]))

(def input (->> (puzzle 2026 1)
                (string/split-lines)
                (mapv parse-long)))

(def ^:private sorted-frequencies
  (->> input
       frequencies
       (sort-by val)))

(def solution1
  (->> sorted-frequencies
       (take-last 3)
       (map key)
       (reduce *)))

(def solution2
  (->> sorted-frequencies
       (take 3)
       (map key)
       (reduce *)))
