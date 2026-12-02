(ns aoc.26.02
  (:require
   [aoc.lib.io :refer [get-puzzle-input]]
   [clojure.string :as str]))

(def ^:private test? false)

(def ^:private waypoints "roygbv")

(def ^:private test-input "vvvvvv")

(defn- pairwise-steps
  "For all pairs of elements a and b in the given sequential collection,
  calculate the steps from a to b, assuming we always walk from left to right
  and the collection wraps if needed. Return the steps as a map from pairs
  of elements (vectors) to integers."
  [coll]
  (->> (for [a coll, b coll]
         (let [i_a (str/index-of coll a),
               i_b (str/index-of coll b),
               d (if (< i_a i_b) (- i_b i_a) (+ (- (count coll) i_a) i_b))]
           [[a b] d]))
       (into {})))

(defn part-1 [waypoints program]
  (let [->distance (pairwise-steps waypoints)]
    (->> (cons \r program)    ; start at waypoint r
         (partition 2 1)      ; steps of the for (a b)
         (map vec)            ; generate step keys (a b) -> [a b]
         (map ->distance)     ; get the precomputed distance
         (apply +))))         ; add all distances together

(let [program (if test? test-input (get-puzzle-input 26 2))]
  (println "Part 1: " (time (part-1 waypoints (str/trim program)))))
