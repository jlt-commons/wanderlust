(ns wanderlust.search-descent-test
  "Port of RandomDescentTest, SteepestDescentTest, and MetropolisSearchTest."
  (:require [clojure.test :refer [deftest is testing]]
            [wanderlust.search.core :as sc]
            [wanderlust.search.algo.descent :as descent]
            [wanderlust.subset.problem :as sp]
            [wanderlust.subset.solution :as ss]
            [wanderlust.evaluation :as ev]
            [wanderlust.validation :as v]
            [wanderlust.search-helpers :as h]))

(defn- run-with-steps [search n]
  (sc/add-stop-criterion search (sc/max-steps n))
  (sc/start! search))

(deftest random-descent-test
  (testing "single run"
    (let [s (descent/random-descent (h/make-subset-problem false) (h/swap-neigh))]
      (run-with-steps s 50)
      (is (some? (sc/best-solution s)))
      (is (v/passed? (sc/best-solution-validation s)))
      (is (= 5 (ss/num-selected (sc/best-solution s))))
      (sc/dispose! s)))
  (testing "empty neighbourhood stops"
    (let [s (descent/random-descent (h/make-subset-problem false) (h/empty-neigh))]
      (run-with-steps s 50)
      (is (<= (sc/steps s) 2))
      (sc/dispose! s)))
  (testing "unsatisfiable mandatory constraint yields nil best"
    (let [p (sp/add-mandatory-constraint (h/make-subset-problem false) (h/never-satisfied))
          s (descent/random-descent p (h/swap-neigh))]
      (run-with-steps s 20)
      (is (nil? (sc/best-solution s)))
      (sc/dispose! s)))
  (testing "penalizing constraint"
    (let [p (sp/add-penalizing-constraint (h/make-subset-problem false) (h/never-penalized 7.8))
          s (descent/random-descent p (h/swap-neigh))]
      (run-with-steps s 20)
      (is (some? (sc/best-solution s)))
      (is (< (Math/abs (- (h/penalty-difference s) 7.8)) 1e-9))
      (sc/dispose! s)))
  (testing "subsequent runs and minimizing"
    (doseq [minimizing? [false true]]
      (let [s (descent/random-descent (h/make-subset-problem minimizing?) (h/swap-neigh))
            vals (atom [])]
        (sc/add-stop-criterion s (sc/max-steps 20))
        (dotimes [_ 3]
          (sc/start! s)
          (swap! vals conj (ev/value (sc/best-solution-evaluation s))))
        (let [vs @vals]
          (if minimizing?
            (is (every? true? (map <= (rest vs) vs)))
            (is (every? true? (map >= (rest vs) vs)))))
        (sc/dispose! s)))))

(deftest steepest-descent-test
  (testing "naturally terminates at global optimum for sum-of-IDs swap"
    (let [s (descent/steepest-descent (h/make-subset-problem false) (h/swap-neigh))]
      (sc/start! s)
      (is (= #{15 16 17 18 19} (ss/selected-ids (sc/best-solution s))))
      (is (= 85.0 (ev/value (sc/best-solution-evaluation s))))
      (is (h/valid-best? s))
      (sc/dispose! s)))
  (testing "empty neighbourhood terminates"
    (let [s (descent/steepest-descent (h/make-subset-problem false) (h/empty-neigh))]
      (sc/start! s)
      (is (<= (sc/steps s) 1))
      (sc/dispose! s)))
  (testing "unsatisfiable mandatory constraint"
    (let [p (sp/add-mandatory-constraint (h/make-subset-problem false) (h/never-satisfied))
          s (descent/steepest-descent p (h/swap-neigh))]
      (sc/start! s)
      (is (nil? (sc/best-solution s)))
      (sc/dispose! s)))
  (testing "penalizing constraint"
    (let [p (sp/add-penalizing-constraint (h/make-subset-problem false) (h/never-penalized 7.8))
          s (descent/steepest-descent p (h/swap-neigh))]
      (sc/start! s)
      (is (some? (sc/best-solution s)))
      (is (< (Math/abs (- (h/penalty-difference s) 7.8)) 1e-9))
      (sc/dispose! s)))
  (testing "minimizing finds minimum sum"
    (let [s (descent/steepest-descent (h/make-subset-problem true) (h/swap-neigh))]
      (sc/start! s)
      (is (= #{0 1 2 3 4} (ss/selected-ids (sc/best-solution s))))
      (is (= 10.0 (ev/value (sc/best-solution-evaluation s))))
      (sc/dispose! s)))
  (testing "subsequent runs retain best"
    (let [s (descent/steepest-descent (h/make-subset-problem false) (h/swap-neigh))]
      (sc/start! s)
      (is (= 85.0 (ev/value (sc/best-solution-evaluation s))))
      (sc/start! s)
      (is (= 85.0 (ev/value (sc/best-solution-evaluation s))))
      (sc/dispose! s))))

(deftest metropolis-search-test
  (testing "temperature validation and mutators"
    (let [p (h/make-subset-problem false)
          n (h/swap-neigh)]
      (is (thrown? clojure.lang.ExceptionInfo (descent/metropolis-search p n 0.0)))
      (is (thrown? clojure.lang.ExceptionInfo (descent/metropolis-search p n -1.0)))
      (let [s (descent/metropolis-search p n 1.0)]
        (is (= 1.0 (descent/temperature s)))
        (is (identical? s (descent/set-temperature! s 2.5)))
        (is (= 2.5 (descent/temperature s)))
        (is (thrown? clojure.lang.ExceptionInfo (descent/set-temperature! s 0.0)))
        (sc/dispose! s))))
  (testing "single run"
    (let [s (descent/metropolis-search (h/make-subset-problem false) (h/swap-neigh) 5.0)]
      (run-with-steps s 100)
      (is (some? (sc/best-solution s)))
      (is (v/passed? (sc/best-solution-validation s)))
      (sc/dispose! s)))
  (testing "empty neighbourhood stops"
    (let [s (descent/metropolis-search (h/make-subset-problem false) (h/empty-neigh) 1.0)]
      (run-with-steps s 20)
      (is (<= (sc/steps s) 2))
      (sc/dispose! s)))
  (testing "constraints"
    (let [p (sp/add-mandatory-constraint (h/make-subset-problem false) (h/never-satisfied))
          s (descent/metropolis-search p (h/swap-neigh) 1.0)]
      (run-with-steps s 20)
      (is (nil? (sc/best-solution s)))
      (sc/dispose! s))
    (let [p (sp/add-penalizing-constraint (h/make-subset-problem false) (h/never-penalized 7.8))
          s (descent/metropolis-search p (h/swap-neigh) 1.0)]
      (run-with-steps s 20)
      (is (< (Math/abs (- (h/penalty-difference s) 7.8)) 1e-9))
      (sc/dispose! s)))
  (testing "subsequent runs and minimizing"
    (doseq [minimizing? [false true]]
      (let [s (descent/metropolis-search (h/make-subset-problem minimizing?) (h/swap-neigh) 2.0)
            vals (atom [])]
        (sc/add-stop-criterion s (sc/max-steps 30))
        (sc/start! s)
        (swap! vals conj (ev/value (sc/best-solution-evaluation s)))
        (sc/start! s)
        (swap! vals conj (ev/value (sc/best-solution-evaluation s)))
        (let [[a b] @vals]
          (if minimizing? (is (<= b a)) (is (>= b a))))
        (sc/dispose! s)))))
