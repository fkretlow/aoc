(ns aoc.26.02
  (:require
   [aoc.lib.io :refer [get-puzzle-input]]
   [clojure.string :as str]))

(def ^:private test? false)

(def ^:private waypoints "roygbv")

(def ^:private test-input "roygbvroygbvroygbv")

(defn- pairwise-steps
  "For all pairs of elements a and b in the given sequential collection,
  calculate the steps from a to b, assuming we always walk from left to right
  and the collection wraps if needed. Returns the steps as a map from pairs
  of elements to integers. E.g.

  `(1 2 3) -> { [1 2] 1, [1 3] 2, [1 1] 3, [2 3] 1, [2 1] 2, [2 2] 3, ... }`"
  [coll]
  (let [n (count coll)]
    (->> (for [i (range n), j (range n)]
           [[(nth coll i) (nth coll j)]
            (if (< i j) (- j i) (+ (- n i) j))])
         (into {}))))

(defn- total-distance [waypoints program]
  (let [->distance (pairwise-steps waypoints)]
    (->> program
         (partition 2 1)      ; steps of the for (a b)
         (map vec)            ; generate step keys (a b) -> [a b]
         (map ->distance)     ; get the precomputed distance
         (apply +)            ; add all distances together
         )))

(defn part-1 [waypoints program] (total-distance waypoints (cons \r program)))

(defn- farthest-distances
  "Given a sequence of elements where you want to walk from element a to b
  from left to right and where the sequence wraps if you reach the end before
  arriving at the target, calculate which elements would be farthest away.
  Returns a map from start elements to sequences of target elements sorted by
  their distance in descending order. E.g.

  `(1 2 3 4) -> { 1 (1 4 3 2), 2 (2 1 4 3), 3 (3 2 1 4), 4 (4 3 2 1) }`"
  [elements]
  (let [n (count elements)
        elements' (->> (reverse elements) repeat flatten)]
    (->> (range n)
         (map (fn [i] [(nth elements' i) (take n (drop i elements'))]))
         (into {}))))

(defn- get-preferred
  "Given preferences as a map from keys to sequences of preferred matches,
  a predicate available? that determines whether a candidate is actually available,
  and the key to determine the match for, return the best match."
  [preferences available? key]
  (->> key preferences (filter available?) first))

(defn part-2 [waypoints original-program]
  (let [; precompute optimal choices for every waypoint
        preferences
        (farthest-distances waypoints)

        ; optimize the given program
        new-program
        (loop [new-program [\r],
               ; count the number of instances of each waypoint in the original program
               available-waypoints (reduce (fn [acc cur] (update acc cur #(inc (or % 0)))) {} original-program)]
          (if (some pos? (vals available-waypoints))
            ; waypoints left, choose the next best from where we're currently standing
            (let [best-match
                  (get-preferred preferences
                                 #(pos? (get available-waypoints % 0))
                                 (peek new-program))]
              (recur (conj new-program best-match)
                     (update available-waypoints best-match dec)))
            ; no waypoints left, we're done
            new-program))]
    (total-distance waypoints new-program)))

(let [program (-> (if test? test-input (get-puzzle-input 26 2)) str/trim)]
  (println "Part 1: " (time (part-1 waypoints program)))
  (println "Part 2: " (time (part-2 waypoints program))))
