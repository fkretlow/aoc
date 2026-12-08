(ns aoc.26.06
  (:require
   [aoc.lib.io :refer [get-puzzle-input]]
   [aoc.lib.parsing :refer [parse-longs]]
   [clojure.set :as set]
   [clojure.string :as str]
   [clojure.test :refer [deftest is run-tests]]))

(defn- parse-graph [input]
  (->> input
       str/split-lines
       (map (comp parse-longs #(str/replace % "-" "_"))) ; parse-longs recognizes - as minus
       (mapcat (fn [[v & adj]] (map #(-> [v %]) adj)))   ; adjacency lists to individual edges
       (reduce
        (fn [G [v u]]
          (-> G
              (update v #(conj (or % #{}) u))
              (update u #(conj (or % #{}) v))))
        {})))

(defn part-1 [input]
  (let [G (parse-graph input)
        size (Math/sqrt (count G))]
    ; We're moving diagonally inwards from one corner.
    ; Find a corner and its two neighbours. Then find the other common neighbour
    ; of those neighbours to move one step inwards. Rinse and repeat as many times
    ; as needed to arrive at the center of the square.
    (loop [v (->> G (filter (fn [[_ adj]] (= 2 (count adj)))) ffirst)
           seen? #{},
           n (int (/ size 2))]

      (if (zero? n)
        v
        (let [; Find two vertices adjacent to v that we haven't seen yet.
              [u1 u2]
              (->> G
                   (filter (fn [[_ adj]] (adj v)))
                   (filter (fn [[u _]] (not (seen? u))))
                   (map first))

              ; Move on to their other common neighbour.
              v'
              (-> (set/intersection (G u1) (G u2)) (disj v) first)

              ; Keep track of the nodes we've seen already.
              seen?'
              (conj seen? v u1 u2)]

          (recur v' seen?' (dec n)))))))

(let [input (get-puzzle-input 26 6)]
  (println "Part 1: " (time (part-1 input))))

; Tests
; -----

(def ^:private test-input "7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3")

(deftest parse-graph-test
  (is (= {1 #{3 4 6},
          2 #{5 9},
          3 #{1 8},
          4 #{1 9},
          5 #{2 6 7},
          6 #{1 5 8 9},
          7 #{5 8},
          8 #{3 6 7},
          9 #{2 4 6}}
         (parse-graph test-input))))

(deftest part-1-test
  (is (= 6 (part-1 test-input))))

(run-tests)
