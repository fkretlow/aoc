(ns aoc.26.08
  (:require
   [aoc.lib.io :refer [get-puzzle-input]]
   [clojure.string :as str]
   [clojure.test :refer [deftest is run-tests]]))

(def ^:private config-regex #"^Seed: (?<seed>[a-z]+)\nPassword start: (?<start>\d+)\nPassword length: (?<length>\d+)$")

(defn- parse-config [input]
  (let [[_ seed start length] (re-matches config-regex (str/trim input))]
    {:seed seed, :start (parse-long start), :length (parse-long length)}))

(defn- generate-password [{:keys [seed start length]}]
  (let [s (loop [s seed, n 1]
            (if (<= (+ start length) (count s))
              s
              (recur (apply str s (reverse (let [i (dec n)] (subs s i (+ i n)))))
                     (inc n))))
        i (dec start)]
    (subs s i (+ i length))))

(defn part-1 [input] (generate-password (parse-config input)))

(let [input (get-puzzle-input 26 8)]
  (println "Part 1: " (time (part-1 input))))

; Tests
; -----

(def ^:private test-input "Seed: abcde\nPassword start: 60\nPassword length: 8")

(deftest parse-config-test
  (is (= {:seed "abcde", :start 60, :length 8}
         (parse-config test-input))))

(deftest generate-password-test
  (is (= "dceacbed"
         (generate-password {:seed "abcde", :start 60, :length 8}))))

(run-tests)
