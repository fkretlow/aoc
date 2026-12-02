(ns aoc.26.01
  (:require
   [aoc.lib.io :refer [get-puzzle-input]]
   [aoc.lib.parsing :refer [parse-longs]]))

(def ^:private test? false)

(def ^:private test-input "57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76")


(defn part-1 [nums]
  (->> nums
       (reduce (fn [acc cur] (update acc cur #(inc (or % 0)))) {})
       (sort-by second)
       (reverse)
       (map first)
       (take 3)
       (apply *)))

(defn part-2 [nums]
  (->> nums
       (reduce (fn [acc cur] (update acc cur #(inc (or % 0)))) {})
       (sort-by second)
       (map first)
       (take 3)
       (apply *)))

(let [input (if test? test-input (get-puzzle-input 26 1))
      nums (parse-longs input)]
  (println "Part 1: " (time (part-1 nums)))
  (println "Part 2: " (time (part-2 nums))))
