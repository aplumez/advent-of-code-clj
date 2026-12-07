(ns advent-of-code-clj.2026.day01
  (:require
   [advent-of-code-clj.core :refer [puzzle]]
   [clojure.string :as string]))

(def input (->> (puzzle 2026 1)
                (string/split-lines)))

(def solution1
  (->> input
       frequencies
       (sort-by val)
       reverse
       (take 3)
       (map (comp parse-long key))
       (reduce *)))

(def solution2
  (->> input
       frequencies
       (sort-by val)
       (take 3)
       (map (comp parse-long key))
       (reduce *)))
