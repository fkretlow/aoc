(ns aoc.26.05
  (:require
   [aoc.lib.io :refer [get-puzzle-input]]
   [aoc.lib.queue :refer [queue]]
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

(defn- dfs
  "Given a function `edge-fn` that maps to each vertex its neighbours, a
  maximum `depth` and a vertex `v` to start from, perform a depth first
  search on the graph. Return a seq of all encountered vertices (excluding
  the starting `v`) that may contain vertices multiple times if the graph
  contains cycles."
  [edge-fn depth v]
  (when-not (zero? depth)
    (->> (edge-fn v)
         (mapcat (fn [u]
                   (cons u (lazy-seq (dfs edge-fn (dec depth) u))))))))

(defn part-1 [input]
  (let [button-fns (map parse-button (str/split input #" "))
        edge-fn (apply juxt button-fns)]
    (->> (dfs edge-fn 3 "0")
         (into #{"0"}) ; dfs omits the start vertex, add it here
         (map parse-long)
         (apply +))))

(defn- bfs
  "Given a function `edge-fn` that maps to each vertex its neighbours and
  a vertex `v` to start from, perform a breadth first search on the graph.
  Return a set of all visited nodes including `v`."
  [edge-fn v]
  (loop [Q (queue [v]), visited #{}]
    (let [u (peek Q), Q' (pop Q)]
      (if u
        (recur (apply conj Q' (->> (edge-fn u) (filter (complement visited))))
               (conj visited u))
        visited))))

(defn part-2 [input]
  (let [button-fns (map parse-button (str/split input #" "))
        next-values (apply juxt button-fns)
        valid? (fn [numstr] (< (count numstr) 5))
        edge-fn (fn [v] (->> (next-values v) (filter valid?)))]
    (->> (bfs edge-fn "0")
         (map parse-long)
         (apply +))))

(let [input (str/trim (get-puzzle-input 26 5))]
  (println "Part 1: " (time (part-1 input)))
  (println "Part 2: " (time (part-2 input))))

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

(deftest test-part-1
  (is (= 4268 (part-1 "[9] [*9] [/2] [1->9] [oct] [bksp]"))))

(deftest test-bfs
  (is (= #{:a :b :c} (bfs {:a [:b], :b [:a :c]} :a))))

(deftest test-part-2
  (is (= 35332647 (part-2 "[9] [*9] [/2] [1->9] [oct] [bksp]"))))

(run-tests)
