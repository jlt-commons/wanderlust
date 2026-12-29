(ns wanderlust.search-baselines-test
  "Port of RandomSearchTest and ExhaustiveSearchTest."
  (:require [clojure.test :refer [deftest is testing]]
            [wanderlust.search.core :as sc]
            [wanderlust.search.algo.baselines :as baselines]
            [wanderlust.subset.problem :as sp]
            [wanderlust.subset.solution :as ss]
            [wanderlust.subset.search :as ssearch]
            [wanderlust.problem :as pr]
            [wanderlust.objective :as obj]
            [wanderlust.evaluation :as ev]
            [wanderlust.validation :as v]
            [wanderlust.search-helpers :as h]))

(deftest random-search-test
  (testing "single run finds valid best and stops"
    (let [s (baselines/random-search (h/make-subset-problem false))]
      (sc/add-stop-criterion s (sc/max-steps 50))
      (sc/start! s)
      (is (some? (sc/best-solution s)))
      (is (v/passed? (sc/best-solution-validation s)))
      (is (h/valid-best? s))
      (sc/dispose! s)))
  (testing "unsatisfiable constraint"
    (let [p (sp/add-mandatory-constraint (h/make-subset-problem false) (h/never-satisfied))
          s (baselines/random-search p)]
      (sc/add-stop-criterion s (sc/max-steps 20))
      (sc/start! s)
      (is (nil? (sc/best-solution s)))
      (sc/dispose! s)))
  (testing "unsatisfiable penalizing constraint"
    (let [p (sp/add-penalizing-constraint (h/make-subset-problem false) (h/never-penalized 7.8))
          s (baselines/random-search p)]
      (sc/add-stop-criterion s (sc/max-steps 20))
      (sc/start! s)
      (is (some? (sc/best-solution s)))
      (is (< (Math/abs (- (h/penalty-difference s) 7.8)) 1e-9))
      (sc/dispose! s)))
  (testing "subsequent runs and minimizing"
    (doseq [minimizing? [false true]]
      (let [s (baselines/random-search (h/make-subset-problem minimizing?))
            es (atom [])]
        (sc/add-stop-criterion s (sc/max-steps 20))
        (dotimes [_ 3]
          (sc/start! s)
          (swap! es conj (ev/value (sc/best-solution-evaluation s))))
        (let [vs @es]
          (if minimizing?
            (is (every? true? (map <= (rest vs) vs)))
            (is (every? true? (map >= (rest vs) vs)))))
        (sc/dispose! s)))))

(defn- exhaustive-problem [minimizing?]
  (sp/subset-problem {:ids #{1 2 3 4}} (h/sum-ids-objective minimizing?) 2))

(deftest exhaustive-search-test
  (testing "constructor validation"
    (is (thrown? clojure.lang.ExceptionInfo
                 (baselines/exhaustive-search (exhaustive-problem false) nil))))
  (testing "small exhaustive run finds optimum"
    (let [it (ssearch/subset-solution-iterator #{1 2 3 4} 2)
          s (baselines/exhaustive-search (exhaustive-problem false) it)]
      (sc/start! s)
      (is (= #{3 4} (ss/selected-ids (sc/best-solution s))))
      (is (= 7.0 (ev/value (sc/best-solution-evaluation s))))
      (sc/dispose! s)))
  (testing "lazy sequence iterator"
    (let [s (baselines/exhaustive-search
             (pr/generic-problem nil (obj/objective false (fn [x _] (ev/simple-evaluation (double x)))) (fn [_ _] 0))
             (map identity [1 5 3 2]))]
      (sc/start! s)
      (is (= 5 (sc/best-solution s)))
      (sc/dispose! s)))
  (testing "unsatisfiable mandatory constraint"
    (let [p (sp/add-mandatory-constraint (exhaustive-problem false) (h/never-satisfied))
          s (baselines/exhaustive-search p (ssearch/subset-solution-iterator #{1 2 3 4} 2))]
      (sc/start! s)
      (is (nil? (sc/best-solution s)))
      (sc/dispose! s)))
  (testing "penalizing constraint subtracts penalty"
    (let [p (sp/add-penalizing-constraint (exhaustive-problem false) (h/never-penalized 7.8))
          s (baselines/exhaustive-search p (ssearch/subset-solution-iterator #{1 2 3 4} 2))]
      (sc/start! s)
      (is (some? (sc/best-solution s)))
      (is (< (Math/abs (- (h/penalty-difference s) 7.8)) 1e-9))
      (sc/dispose! s)))
  (testing "subsequent runs retain best; minimizing"
    (doseq [minimizing? [false true]]
      (let [p (exhaustive-problem minimizing?)
            s (baselines/exhaustive-search p (ssearch/subset-solution-iterator #{1 2 3 4} 2))]
        (sc/start! s)
        (let [first-best (ev/value (sc/best-solution-evaluation s))]
          (sc/start! s)
          (is (= first-best (ev/value (sc/best-solution-evaluation s))))
          (if minimizing?
            (is (= #{1 2} (ss/selected-ids (sc/best-solution s))))
            (is (= #{3 4} (ss/selected-ids (sc/best-solution s))))))
        (sc/dispose! s)))))
