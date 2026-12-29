(ns wanderlust.util-test
  "Port of FastLimitedQueueTest, RouletteSelectorTest, SetUtilitiesTest, and
   SubsetIteratorTest."
  (:require [clojure.test :refer [deftest is]]
            [wanderlust.util :as util]))

(deftest fast-limited-queue-test
  (is (thrown? clojure.lang.ExceptionInfo (util/fast-limited-queue -1)))
  (is (thrown? clojure.lang.ExceptionInfo (util/fast-limited-queue 0)))
  (let [q (util/fast-limited-queue 3)]
    (is (= 3 (util/flq-size-limit q)))
    (is (= 0 (util/flq-size q)))
    (is (true? (util/flq-add q 1)))
    (is (false? (util/flq-add q 1)))
    (is (true? (util/flq-add q 2)))
    (is (true? (util/flq-add q 3)))
    (is (= 3 (util/flq-size q)))
    (is (true? (util/flq-contains? q 1)))
    (is (true? (util/flq-contains? q 2)))
    (is (true? (util/flq-contains? q 3)))
    (is (true? (util/flq-add q 4)))
    (is (= 3 (util/flq-size q)))
    (is (false? (util/flq-contains? q 1)))
    (is (true? (util/flq-contains? q 2)))
    (is (true? (util/flq-contains? q 3)))
    (is (true? (util/flq-contains? q 4)))
    (is (= 2 (util/flq-remove q)))
    (is (= 2 (util/flq-size q)))
    (is (false? (util/flq-contains? q 2)))
    (is (= 3 (util/flq-remove q)))
    (is (= 4 (util/flq-remove q)))
    (is (nil? (util/flq-remove q)))
    (is (= 0 (util/flq-size q))))
  (let [q (util/fast-limited-queue 2)]
    (is (true? (util/flq-add-all q [1 2 1 3])))
    (is (false? (util/flq-add-all q [2 3])))
    (is (= 2 (util/flq-size q)))
    (is (util/flq-contains? q 2))
    (is (util/flq-contains? q 3))
    (is (not (util/flq-contains? q 1)))
    (util/flq-clear! q)
    (is (= 0 (util/flq-size q)))
    (is (not (util/flq-contains? q 2)))))

(deftest roulette-selector-test
  (is (thrown? clojure.lang.ExceptionInfo (util/roulette-select nil [1.0])))
  (is (thrown? clojure.lang.ExceptionInfo (util/roulette-select [:a] nil)))
  (is (thrown? clojure.lang.ExceptionInfo (util/roulette-select [:a :b] [1.0])))
  (is (nil? (util/roulette-select [] [])))
  (is (thrown? clojure.lang.ExceptionInfo (util/roulette-select [:a] [-1.0])))
  (is (thrown? Throwable (util/roulette-select [:a] [nil])))
  (is (nil? (util/roulette-select [:a :b] [0.0 0.0])))
  (is (every? #{:a} (repeatedly 20 #(util/roulette-select [:a :b] [1.0 0.0]))))
  (let [counts (frequencies (repeatedly 4000 #(util/roulette-select [:a :b :c] [1.0 3.0 0.0])))]
    (is (zero? (:c counts 0)))
    (is (< 700 (:a counts 0) 1300))
    (is (< 2700 (:b counts 0) 3300))))

(deftest set-utilities-test
  (let [s (set (range 100))]
    (dotimes [_ 50]
      (is (contains? s (util/random-element s))))
    (is (thrown? clojure.lang.ExceptionInfo (util/random-element #{})))
    (doseq [k [0 1 10 50 100]]
      (let [sub (util/random-subset s k)]
        (is (= k (count sub)))
        (is (every? s sub))))
    (is (thrown? clojure.lang.ExceptionInfo (util/random-subset s -1)))
    (is (thrown? clojure.lang.ExceptionInfo (util/random-subset s 101)))
    (is (= #{} (util/random-subset #{} 0)))))

(deftest subset-iterator-test
  (let [ids (set (range 5))]
    (is (thrown? clojure.lang.ExceptionInfo (util/subset-iterator nil 2)))
    (is (thrown? clojure.lang.ExceptionInfo (util/subset-iterator #{} 2)))
    (is (thrown? clojure.lang.ExceptionInfo (util/subset-iterator ids -1)))
    (is (thrown? clojure.lang.ExceptionInfo (util/subset-iterator ids 6)))
    (is (thrown? clojure.lang.ExceptionInfo (util/subset-iterator ids 4 3)))
    (doseq [[min-s max-s expected] [[2 2 10] [1 1 5] [0 0 1] [5 5 1]
                                    [3 3 10] [4 4 5] [1 3 25] [0 5 32]]]
      (let [it (util/subset-iterator ids min-s max-s)
            results (loop [acc []]
                      (if (util/has-next? it)
                        (recur (conj acc (util/next-solution it)))
                        acc))]
        (is (= expected (count results)))
        (is (= expected (count (set results))))
        (is (every? #(<= min-s (count %) max-s) results))
        (is (every? #(every? ids %) results))
        (is (thrown? clojure.lang.ExceptionInfo (util/next-solution it)))))
    (let [it (util/subset-iterator ids 2)]
      (is (= 10 (count (loop [acc []]
                         (if (util/has-next? it)
                           (recur (conj acc (util/next-solution it)))
                           acc))))))))
