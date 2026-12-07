(ns aoc.26.07
  (:require
   [aoc.lib.io :refer [get-puzzle-input]]
   [aoc.lib.matrix :refer [v*scalar v+]]
   [clojure.string :as str]
   [clojure.test :refer [deftest is run-tests testing]]))

(def ^:private absolute-position-regex #"^(?<key>[A-Z]+) is at (?<x>[+-]?\d+),(?<y>[+-]?\d+)$")
(def ^:private relative-position-regex #"^(?<key>[A-Z]+) is (?<dx>[+-]?\d+),(?<dy>[+-]?\d+) from (?<loc>[A-Z]+)$")
(def ^:private position-between-regex #"^(?<key>[A-Z]+) is between (?<loc1>[A-Z]+) and (?<loc2>[A-Z]+)$")

(defn- parse-instruction [instruction]
  (condp re-matches instruction
    absolute-position-regex
    :>> (fn [[_ key x y]] [key {:type :absolute, :position [(parse-long x) (parse-long y)]}])

    relative-position-regex
    :>> (fn [[_ key dx dy loc]] [key {:type :relative, :location loc, :relative-position [(parse-long dx) (parse-long dy)]}])

    position-between-regex
    :>> (fn [[_ key loc1 loc2]] [key {:type :between, :locations [loc1 loc2]}])

    (throw (ex-info (format "cannot parse '%s'" instruction) {:input instruction}))))

(defn- parse-instructions [input]
  (->> input str/split-lines (map parse-instruction) (into {})))

(defmulti evaluate-position (fn [instructions key] (-> (get instructions key) :type)))

(defmethod evaluate-position :absolute [instructions key] (-> (get instructions key) :position))

(defmethod evaluate-position :relative [instructions key]
  (let [{:keys [location relative-position]} (get instructions key)]
    (v+ (evaluate-position instructions location) relative-position)))

(defmethod evaluate-position :between [instructions key]
  (let [[p1 p2] (->> (get instructions key) :locations (map (partial evaluate-position instructions)))
        p (v*scalar (v+ p1 p2) 0.5)]
    (if (every? #(zero? (mod % 1)) p)
      (map int p)
      (throw (ex-info "calculated coordinates must be integers", {:result p})))))

(defn part-1 [input]
  (let [instructions (parse-instructions input)]
    (evaluate-position instructions "SHOVEL")))

(let [input (get-puzzle-input 26 7)]
  (println "Part 1: " (time (part-1 input))))

; Tests
; -----

(deftest test-parse-instruction
  (testing "absolute position"
    (is (= ["X" {:type :absolute, :position [123 -456]}] (parse-instruction "X is at +123,-456"))))
  (testing "relative position"
    (is (= ["Y" {:type :relative, :relative-position [-2 8], :location "X"}] (parse-instruction "Y is -2,+8 from X"))))
  (testing "position between"
    (is (= ["Z" {:type :between, :locations ["X" "Y"]}] (parse-instruction "Z is between X and Y")))))

(deftest test-evaluate-position
  (let [instructions {"A" {:type :absolute, :position [0 2]},
                      "B" {:type :relative, :location "A", :relative-position [2 -2]},
                      "C" {:type :between, :locations ["A" "B"]}}]
    (testing "absolute position"
      (is (= [0 2] (evaluate-position instructions "A"))))
    (testing "relative position"
      (is (= [2 0] (evaluate-position instructions "B"))))
    (testing "position between"
      (is (= [1 1] (evaluate-position instructions "C"))))))

(deftest test-part-1
  (let [input "A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B"]
    (is (= [10185 13797] (part-1 input)))))

(run-tests)
