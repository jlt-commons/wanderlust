(ns wanderlust.search-tabu-test
  "Port of FullTabuMemoryTest, TabuSearchTest, TabuSearchTest2,
   FirstBestAdmissibleTabuSearchTest, and FirstBestAdmissibleTabuSearchTest2."
  (:require [clojure.test :refer [deftest is testing]]
            [wanderlust.search.core :as sc]
            [wanderlust.search.algo.tabu :as tabu]
            [wanderlust.subset.problem :as sp]
            [wanderlust.subset.solution :as ss]
            [wanderlust.subset.moves :as sm]
            [wanderlust.subset.search :as ssearch]
            [wanderlust.evaluation :as ev]
            [wanderlust.validation :as v]
            [wanderlust.search-helpers :as h]))

(defn- run-steps [search n]
  (sc/add-stop-criterion search (sc/max-steps n))
  (sc/start! search))

(defn- sol-of [selected]
  (ss/make-subset-solution (set (range 6)) selected))

(defn- sum6-problem []
  (sp/subset-problem {:ids (set (range 6))} (h/sum-ids-objective false)))

(deftest full-solution-tabu-memory-test
  (is (thrown? clojure.lang.ExceptionInfo (tabu/full-tabu-memory 0)))
  (is (thrown? clojure.lang.ExceptionInfo (tabu/full-tabu-memory -1)))
  (let [mem (tabu/full-tabu-memory 3)
        s0 (sol-of #{0 1 2})
        s1 (sol-of #{0 1 3})
        s2 (sol-of #{0 2 3})
        s3 (sol-of #{1 2 3})
        s4 (sol-of #{2 3 4})
        m01 (sm/swap-move 3 2)
        m10 (sm/swap-move 2 3)]
    (is (false? (tabu/is-tabu? mem m01 s0)))
    (tabu/register-visited! mem s1 nil)
    (is (true? (tabu/is-tabu? mem m01 s0)))
    (is (false? (tabu/is-tabu? mem m10 s1)))
    (tabu/register-visited! mem s2 nil)
    (tabu/register-visited! mem s3 nil)
    (is (true? (tabu/is-tabu? mem (sm/swap-move 3 2) s0))) ;; s1
    (is (true? (tabu/is-tabu? mem (sm/swap-move 3 1) s0))) ;; s2
    (is (true? (tabu/is-tabu? mem (sm/swap-move 2 0) s1))) ;; s3
    (tabu/register-visited! mem s4 nil)
    ;; size 3: s1 evicted
    (is (false? (tabu/is-tabu? mem (sm/swap-move 3 2) s0)))
    (is (true? (tabu/is-tabu? mem (sm/swap-move 3 1) s0)))
    (tabu/clear-tabu-memory! mem)
    (is (false? (tabu/is-tabu? mem (sm/swap-move 3 1) s0)))
    (is (false? (tabu/is-tabu? mem (sm/swap-move 2 0) s1)))))

(deftest tabu-search-test
  (testing "constructor validation"
    (is (thrown? clojure.lang.ExceptionInfo
                 (tabu/tabu-search (h/make-subset-problem false) nil (tabu/full-tabu-memory 5))))
    (is (thrown? clojure.lang.ExceptionInfo
                 (tabu/tabu-search (h/make-subset-problem false) (h/swap-neigh) nil))))
  (testing "clear/set memory"
    (let [mem (tabu/full-tabu-memory 5)
          s (tabu/tabu-search (h/make-subset-problem false) (h/swap-neigh) mem)]
      (is (= mem (tabu/search-tabu-memory s)))
      (let [mem2 (tabu/full-tabu-memory 3)]
        (is (identical? s (tabu/set-search-tabu-memory! s mem2)))
        (is (= mem2 (tabu/search-tabu-memory s))))
      (is (thrown? clojure.lang.ExceptionInfo (tabu/set-search-tabu-memory! s nil)))
      (is (identical? s (tabu/clear-search-tabu-memory! s)))
      (sc/dispose! s)))
  (testing "single run, constraints, subsequent runs, minimizing"
    (let [s (tabu/tabu-search (h/make-subset-problem false) (h/swap-neigh) (tabu/full-tabu-memory 5))]
      (run-steps s 20)
      (is (some? (sc/best-solution s)))
      (is (v/passed? (sc/best-solution-validation s)))
      (sc/dispose! s))
    (let [s (tabu/tabu-search (h/make-subset-problem false) (h/empty-neigh) (tabu/full-tabu-memory 5))]
      (run-steps s 5)
      (is (<= (sc/steps s) 2))
      (sc/dispose! s))
    (let [p (sp/add-mandatory-constraint (h/make-subset-problem false) (h/never-satisfied))
          s (tabu/tabu-search p (h/swap-neigh) (tabu/full-tabu-memory 5))]
      (run-steps s 10)
      (is (nil? (sc/best-solution s)))
      (sc/dispose! s))
    (let [p (sp/add-penalizing-constraint (h/make-subset-problem false) (h/never-penalized 7.8))
          s (tabu/tabu-search p (h/swap-neigh) (tabu/full-tabu-memory 5))]
      (run-steps s 10)
      (is (some? (sc/best-solution s)))
      (is (< (Math/abs (- (h/penalty-difference s) 7.8)) 1e-9))
      (sc/dispose! s))
    (doseq [minimizing? [false true]]
      (let [s (tabu/tabu-search (h/make-subset-problem minimizing?) (h/swap-neigh)
                                (tabu/full-tabu-memory 5))
            vals (atom [])]
        (sc/add-stop-criterion s (sc/max-steps 20))
        (sc/start! s)
        (swap! vals conj (ev/value (sc/best-solution-evaluation s)))
        (sc/start! s)
        (swap! vals conj (ev/value (sc/best-solution-evaluation s)))
        (let [[a b] @vals]
          (if minimizing? (is (<= b a)) (is (>= b a))))
        (sc/dispose! s))))
  (testing "id-based subset tabu memory integration"
    (let [p (sum6-problem)
          s (tabu/tabu-search p (h/swap-neigh) (ssearch/id-based-subset-tabu-memory 3))]
      (run-steps s 20)
      (is (some? (sc/best-solution s)))
      (is (v/passed? (sc/best-solution-validation s)))
      (sc/dispose! s))))

(deftest first-best-admissible-tabu-search-test
  (testing "constructor validation"
    (is (thrown? clojure.lang.ExceptionInfo
                 (tabu/first-best-admissible-tabu-search (h/make-subset-problem false) nil
                                                         (tabu/full-tabu-memory 5))))
    (is (thrown? clojure.lang.ExceptionInfo
                 (tabu/first-best-admissible-tabu-search (h/make-subset-problem false)
                                                         (h/swap-neigh) nil))))
  (testing "single run and constraints"
    (let [s (tabu/first-best-admissible-tabu-search (h/make-subset-problem false)
                                                    (h/swap-neigh) (tabu/full-tabu-memory 5))]
      (run-steps s 20)
      (is (some? (sc/best-solution s)))
      (is (v/passed? (sc/best-solution-validation s)))
      (sc/dispose! s))
    (let [s (tabu/first-best-admissible-tabu-search (h/make-subset-problem false)
                                                    (h/empty-neigh) (tabu/full-tabu-memory 5))]
      (run-steps s 5)
      (is (<= (sc/steps s) 2))
      (sc/dispose! s))
    (let [p (sp/add-penalizing-constraint (h/make-subset-problem false) (h/never-penalized 7.8))
          s (tabu/first-best-admissible-tabu-search p (h/swap-neigh) (tabu/full-tabu-memory 5))]
      (run-steps s 10)
      (is (< (Math/abs (- (h/penalty-difference s) 7.8)) 1e-9))
      (sc/dispose! s))
    (doseq [minimizing? [false true]]
      (let [s (tabu/first-best-admissible-tabu-search (h/make-subset-problem minimizing?)
                                                      (h/swap-neigh) (tabu/full-tabu-memory 5))
            vals (atom [])]
        (sc/add-stop-criterion s (sc/max-steps 20))
        (sc/start! s)
        (swap! vals conj (ev/value (sc/best-solution-evaluation s)))
        (sc/start! s)
        (swap! vals conj (ev/value (sc/best-solution-evaluation s)))
        (let [[a b] @vals]
          (if minimizing? (is (<= b a)) (is (>= b a))))
        (sc/dispose! s)))))

(defn- always-tabu-memory []
  (reify
    tabu/TabuMemory
    (is-tabu? [_ _ _] true)
    (register-visited! [_ _ _] nil)
    (clear-tabu-memory! [_] nil)))

(deftest tabu-all-moves-tabu-test
  (doseq [minimizing? [false true]]
    (let [problem (sp/subset-problem {:ids (set (range 20))} (h/sum-ids-objective minimizing?) 5)
          optimal (ss/select-all (sp/create-empty-subset-solution problem)
                                 (if minimizing? #{0 1 2 3 4} #{15 16 17 18 19}))
          s (tabu/tabu-search problem (h/swap-neigh) (always-tabu-memory))]
      (sc/set-current-solution! s optimal)
      (sc/add-stop-criterion s (sc/max-steps 5))
      (sc/start! s)
      (is (= optimal (sc/best-solution s)))
      (is (= 0 (sc/num-accepted-moves s)))
      (is (<= (sc/steps s) 1))
      (sc/dispose! s))))
