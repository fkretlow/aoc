(ns aoc.26.11
  (:require
   [aoc.lib.io :refer [get-puzzle-input]]
   [clojure.string :as str]
   [clojure.test :refer [deftest is run-tests]]))

(defn- parse-transformation [operation-str]
  {:op (keyword (re-find #"\+|-" operation-str)), :arg (parse-long (re-find #"-?\d+" operation-str))})

(defn- parse-condition [condition-str]
  {:op (keyword (re-find #"<|>" condition-str)), :arg (parse-long (re-find #"-?\d+" condition-str))})

(defn- parse-instruction [instruction-str]
  (let [[transformation-str condition-str] (str/split instruction-str #" if ")]
    (cond-> {:transformation (parse-transformation transformation-str)}
      condition-str (assoc :condition (parse-condition condition-str)))))

(defn- apply-instruction [acc {:keys [transformation condition]}]
  (if (or (not condition)
          (let [{:keys [op arg]} condition]
            ((case op :< <, :> >) acc arg)))
    (let [{:keys [op arg]} transformation]
      ((case op :+ +, :- -) arg acc))
    acc))

(defn part-1 [input]
  (let [instructions (->> input str/trim str/split-lines (map parse-instruction))]
    (reduce apply-instruction 2026 instructions)))

(let [input (get-puzzle-input 26 11)]
  (println "Part 1: " (time (part-1 input))))

; Tests
; -----

(deftest parse-instruction-test
  (is (= {:transformation {:op :+, :arg -2}, :condition {:op :<, :arg 1}}
         (parse-instruction "acc = acc + -2 if acc < 1")))
  (is (= {:transformation {:op :-, :arg 3}}
         (parse-instruction "acc = 3 - acc"))))

(deftest part-1-test
  (is (= 3545 (part-1 "acc = acc + 48 if acc < 460
acc = 1538 - acc
acc = 2109 - acc if acc > 1055
acc = acc + 513
acc = acc + -8 if acc > 1554
acc = 3937 - acc
acc = 4773 - acc if acc > 2385
acc = acc + 1 if acc > 2380
acc = 4765 - acc if acc < 2382
acc = acc + -1 if acc < 2384
acc = 4769 - acc if acc < 2385
acc = acc + -359"))))

(run-tests)
