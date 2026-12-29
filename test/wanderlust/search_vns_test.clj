(ns wanderlust.search-vns-test
  "Port of VariableNeighbourhoodDescentTest, ReducedVariableNeighbourhoodSearchTest,
   and VariableNeighbourhoodSearchTest."
  (:require [clojure.test :refer [deftest is testing]]
            [wanderlust.search.core :as sc]
            [wanderlust.search.algo.vns :as vns]
            [wanderlust.subset.problem :as sp]
            [wanderlust.subset.neighborhood :as sn]
            [wanderlust.subset.solution :as ss]
            [wanderlust.evaluation :as ev]
            [wanderlust.validation :as v]
            [wanderlust.search-helpers :as h]))

(defn- run-steps [search n]
  (sc/add-stop-criterion search (sc/max-steps n))
  (sc/start! search))

(deftest vnd-test
  (testing "constructor validation"
    (is (thrown? clojure.lang.ExceptionInfo
                 (vns/variable-neighbourhood-descent (h/make-subset-problem false) [])))
    (is (thrown? clojure.lang.ExceptionInfo
                 (vns/variable-neighbourhood-descent (h/make-subset-problem false) nil)))
    (is (thrown? clojure.lang.ExceptionInfo
                 (vns/variable-neighbourhood-descent (h/make-subset-problem false) [(h/swap-neigh) nil]))))
  (testing "single run reaches optimum; set neighbourhoods"
    (let [s (vns/variable-neighbourhood-descent (h/make-subset-problem false)
                                                [(h/swap-neigh) (sn/single-deletion-neighbourhood)])]
      (sc/start! s)
      (is (= #{15 16 17 18 19} (ss/selected-ids (sc/best-solution s))))
      (is (= 85.0 (ev/value (sc/best-solution-evaluation s))))
      (is (thrown? clojure.lang.ExceptionInfo (vns/set-neighbourhoods! s [])))
      (is (thrown? clojure.lang.ExceptionInfo (vns/set-neighbourhoods! s nil)))
      (is (identical? s (vns/set-neighbourhoods! s [(h/swap-neigh)])))
      (is (= 1 (count (vns/neighbourhoods s))))
      (sc/dispose! s)))
  (testing "constraints"
    (let [p (sp/add-mandatory-constraint (h/make-subset-problem false) (h/never-satisfied))
          s (vns/variable-neighbourhood-descent p [(h/swap-neigh)])]
      (sc/start! s)
      (is (nil? (sc/best-solution s)))
      (sc/dispose! s))
    (let [p (sp/add-penalizing-constraint (h/make-subset-problem false) (h/never-penalized 7.8))
          s (vns/variable-neighbourhood-descent p [(h/swap-neigh)])]
      (sc/start! s)
      (is (< (Math/abs (- (h/penalty-difference s) 7.8)) 1e-9))
      (sc/dispose! s)))
  (testing "subsequent runs and minimizing"
    (doseq [minimizing? [false true]]
      (let [s (vns/variable-neighbourhood-descent (h/make-subset-problem minimizing?)
                                                  [(h/swap-neigh)])]
        (sc/start! s)
        (let [e1 (ev/value (sc/best-solution-evaluation s))]
          (sc/start! s)
          (let [e2 (ev/value (sc/best-solution-evaluation s))]
            (if minimizing? (is (<= e2 e1)) (is (>= e2 e1)))))
        (sc/dispose! s)))))

(deftest reduced-variable-neighbourhood-search-test
  (testing "constructor validation"
    (is (thrown? clojure.lang.ExceptionInfo
                 (vns/reduced-variable-neighbourhood-search (h/make-subset-problem false) [])))
    (is (thrown? clojure.lang.ExceptionInfo
                 (vns/reduced-variable-neighbourhood-search (h/make-subset-problem false) nil))))
  (testing "single run with max runtime"
    (let [s (vns/reduced-variable-neighbourhood-search (h/make-subset-problem false)
                                                       [(h/swap-neigh)])
          rt (sc/max-runtime 30 :ms)]
      (sc/add-stop-criterion s rt)
      (sc/start! s)
      (is (>= (sc/runtime s) 30))
      (is (some? (sc/best-solution s)))
      (sc/dispose! s)))
  (testing "empty neighbourhood with cycling and without"
    (let [s (vns/reduced-variable-neighbourhood-search (h/make-subset-problem false)
                                                       [(h/empty-neigh)])
          rt (sc/max-runtime 25 :ms)]
      (sc/add-stop-criterion s rt)
      (sc/start! s)
      (is (>= (sc/runtime s) 25))
      (sc/remove-stop-criterion s rt)
      (is (identical? s (vns/set-cycle-neighbourhoods! s false)))
      (is (identical? s (vns/set-cycle-neighbourhoods! s true)))
      (vns/set-cycle-neighbourhoods! s false)
      (sc/start! s)
      (is (>= (sc/steps s) 1))
      (sc/dispose! s)))
  (testing "without cycling terminates naturally"
    (let [s (vns/reduced-variable-neighbourhood-search (h/make-subset-problem false)
                                                       [(h/swap-neigh)]
                                                       {:cycle-neighbourhoods false})]
      (sc/start! s)
      (is (some? (sc/best-solution s)))
      (is (v/passed? (sc/best-solution-validation s)))
      (sc/dispose! s)))
  (testing "constraints; subsequent runs; minimizing"
    (let [p (sp/add-mandatory-constraint (h/make-subset-problem false) (h/never-satisfied))
          s (vns/reduced-variable-neighbourhood-search p [(h/swap-neigh)])]
      (run-steps s 10)
      (is (nil? (sc/best-solution s)))
      (sc/dispose! s))
    (let [p (sp/add-penalizing-constraint (h/make-subset-problem false) (h/never-penalized 7.8))
          s (vns/reduced-variable-neighbourhood-search p [(h/swap-neigh)])]
      (run-steps s 10)
      (is (< (Math/abs (- (h/penalty-difference s) 7.8)) 1e-9))
      (sc/dispose! s))
    (doseq [minimizing? [false true]]
      (let [s (vns/reduced-variable-neighbourhood-search (h/make-subset-problem minimizing?)
                                                         [(h/swap-neigh)])
            vals (atom [])]
        (sc/add-stop-criterion s (sc/max-steps 20))
        (sc/start! s)
        (swap! vals conj (ev/value (sc/best-solution-evaluation s)))
        (sc/start! s)
        (swap! vals conj (ev/value (sc/best-solution-evaluation s)))
        (let [[a b] @vals]
          (if minimizing? (is (<= b a)) (is (>= b a))))
        (sc/dispose! s)))))

(deftest variable-neighbourhood-search-test
  (testing "constructor validation"
    (is (thrown? clojure.lang.ExceptionInfo
                 (vns/variable-neighbourhood-search (h/make-subset-problem false) [] (fn [p] nil))))
    (is (thrown? clojure.lang.ExceptionInfo
                 (vns/variable-neighbourhood-search (h/make-subset-problem false) nil (fn [p] nil))))
    (is (thrown? clojure.lang.ExceptionInfo
                 (vns/variable-neighbourhood-search (h/make-subset-problem false) [(h/swap-neigh)] nil))))
  (testing "single run with VND factory and custom factory"
    (let [s (vns/variable-neighbourhood-search (h/make-subset-problem false)
                                               [(h/swap-neigh) (sn/single-perturbation-neighbourhood)]
                                               {:neighborhoods [(h/swap-neigh)]})]
      (run-steps s 15)
      (is (some? (sc/best-solution s)))
      (is (v/passed? (sc/best-solution-validation s)))
      (is (thrown? clojure.lang.ExceptionInfo (vns/set-local-search-factory! s nil)))
      (is (identical? s (vns/set-local-search-factory! s (vns/get-local-search-factory s))))
      (sc/dispose! s))
    (let [created (atom 0)
          factory (fn [problem]
                    (swap! created inc)
                    (vns/variable-neighbourhood-descent problem [(h/swap-neigh)]))
          s (vns/variable-neighbourhood-search (h/make-subset-problem false)
                                               [(h/swap-neigh)] factory)]
      (run-steps s 5)
      (is (pos? @created))
      (sc/dispose! s)))
  (testing "constraints; subsequent runs; minimizing"
    (let [p (sp/add-mandatory-constraint (h/make-subset-problem false) (h/never-satisfied))
          s (vns/variable-neighbourhood-search p [(h/swap-neigh)]
                                               {:neighborhoods [(h/swap-neigh)]})]
      (run-steps s 5)
      (is (nil? (sc/best-solution s)))
      (sc/dispose! s))
    (let [p (sp/add-penalizing-constraint (h/make-subset-problem false) (h/never-penalized 7.8))
          s (vns/variable-neighbourhood-search p [(h/swap-neigh)]
                                               {:neighborhoods [(h/swap-neigh)]})]
      (run-steps s 5)
      (is (< (Math/abs (- (h/penalty-difference s) 7.8)) 1e-9))
      (sc/dispose! s))
    (doseq [minimizing? [false true]]
      (let [s (vns/variable-neighbourhood-search (h/make-subset-problem minimizing?)
                                                 [(h/swap-neigh)]
                                                 {:neighborhoods [(h/swap-neigh)]})
            vals (atom [])]
        (sc/add-stop-criterion s (sc/max-steps 10))
        (sc/start! s)
        (swap! vals conj (ev/value (sc/best-solution-evaluation s)))
        (sc/start! s)
        (swap! vals conj (ev/value (sc/best-solution-evaluation s)))
        (let [[a b] @vals]
          (if minimizing? (is (<= b a)) (is (>= b a))))
        (sc/dispose! s)))))
