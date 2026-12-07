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

(defn- multiply-first-three-keys
  [coll]
  (->> coll
       (take 3)
       keys
       (reduce *)))

(def solution1
  (->> sorted-frequencies
       reverse
       multiply-first-three-keys))

(def solution2
  (->> sorted-frequencies
       multiply-first-three-keys))
