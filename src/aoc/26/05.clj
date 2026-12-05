(ns aoc.26.05
  (:require
   [aoc.lib.io :refer [get-puzzle-input]]
   [clojure.string :as str]
   [clojure.test :refer [deftest is run-tests testing]]))

(def ^:private button-regex #"^\[(?<arg1>\d+)?(?<op>\*|/|->|oct|bksp)?(?<arg2>\d+)?\]$")

(defn- parse-button [label]
  (let [[_ arg1 op arg2] (re-matches button-regex label)]
    (case op
      nil (fn [s] (if (= "0" s) arg1 (str s arg1)))
      "*" (let [n (parse-long arg2)] (fn [s] (->> s parse-long (* n) str)))
      "/" (let [n (parse-long arg2)] (fn [s] (-> s parse-long (/ n) int str)))
      "->" (fn [s] (str/replace s arg1 arg2))
      "oct" (fn [s] (->> s parse-long (format "%o")))
      "bksp" (fn [s] (let [s' (subs s 0 (dec (count s)))] (if (empty? s') "0" s')))
      (throw (ex-info (str "unsupported button " label) {:label label})))))

(defn- dfs [edge-fns v height]
  (when-not (zero? height)
    (->> ((apply juxt edge-fns) v)
         (mapcat (fn [u] (cons u (dfs edge-fns u (dec height))))))))

(defn part-1 [input]
  (let [button-fns (map parse-button (str/split input #" "))]
    (->> (dfs button-fns "0" 3)
         (into #{"0"})
         (map parse-long)
         (apply +))))

(let [input (str/trim (get-puzzle-input 26 5))]
  (println "Part 1: " (time (part-1 input))))

; Tests
; -----

(deftest test-parse-button
  (testing "append"
    (let [append-one (parse-button "[1]")]
      (is (= "1" (append-one "0")))
      (is (= "11" (append-one "1")))))
  (testing "multiply"
    (let [times-two (parse-button "[*2]")]
      (is (= "0" (times-two "0")))
      (is (= "4" (times-two "2")))))
  (testing "divide"
    (let [by-two (parse-button "[/2]")]
      (is (= "0" (by-two "0")))
      (is (= "1" (by-two "2")))
      (is (= "1" (by-two "3")))))
  (testing "replace"
    (let [one-to-nine (parse-button "[1->9]")]
      (is (= "0" (one-to-nine "0")))
      (is (= "9" (one-to-nine "1")))
      (is (= "90" (one-to-nine "10")))))
  (testing "oct"
    (let [oct (parse-button "[oct]")]
      (is (= "173" (oct "123")))
      (is (= "255" (oct "173")))))
  (testing "bksp"
    (let [bksp (parse-button "[bksp]")]
      (is (= "2" (bksp "26")))
      (is (= "0" (bksp "2"))))))

(deftest test-part-1 (is (= 4268 (part-1 "[9] [*9] [/2] [1->9] [oct] [bksp]"))))

(run-tests)
