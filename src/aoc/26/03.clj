(ns aoc.26.03
  (:require
   [aoc.lib.io :refer [get-puzzle-input]]
   [aoc.lib.matrix :as m]
   [clojure.string :as str]))

(def ^:private test-cases
  {"#...#
.....
.....
.....
#...#" 1,
   ".#..#
.....
.....
.#..#
....." 1,
   ".....
.....
.##..
.##..
....." 1,
   "#.###
.##.#
##.##
.#.#.
.##.#" 1,
   "#..#
.##.
.##.
#..#" 2,
   "#...#
.....
..#.#
.....
#.#.#" 2,
   "#...#..
.......
..#...#
.......
#...#..
.......
..#...#" 2,
   ".##..
.##.#
.....
#.##.
..##." 2,
   "#.#.#
.....
#.#.#
.....
#.#.#" 5,
   "#####
#####
#####
#####
#####" 30})

(defn- count-squares-of-trees [M]
  (let [[height width] (m/mshape M)
        tree-positions (into #{} (m/find-indices #(= \# %) M))
        is-tree? tree-positions]
    (->> tree-positions
         (mapcat (fn [[row col]]
                   (for [size (range 1 (max (- height row) (- width col)))
                         :when (and (is-tree? [(+ row size) col])
                                    (is-tree? [row (+ col size)])
                                    (is-tree? [(+ row size) (+ col size)]))]
                     1)))
         (apply +))))

(->> test-cases
     (map (fn [[input expected]]
            {:input input,
             :result (->> input str/split-lines m/char-matrix count-squares-of-trees),
             :expected expected}))
     (filter #(not= (:expected %) (:result %)))
     (assert #(empty? %)))

(def part-1 count-squares-of-trees)

(let [input (get-puzzle-input 26 3)
      M (->> input str/split-lines m/char-matrix)]
  (println "Part 1: " (time (part-1 M))))
