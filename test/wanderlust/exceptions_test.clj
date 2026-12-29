(ns wanderlust.exceptions-test
  "Port of the source exception/error-contract tests: invalid delta
   evaluation/validation, incompatible tabu memory, stop criteria, search
   lifecycle, solution copying/modification, and move modification errors."
  (:require [clojure.test :refer [deftest is testing]]
            [wanderlust.search.core :as sc]
            [wanderlust.search.algo.descent :as descent]
            [wanderlust.search.algo.tabu :as tabu]
            [wanderlust.subset.solution :as ss]
            [wanderlust.subset.moves :as sm]
            [wanderlust.subset.problem :as sp]
            [wanderlust.subset.search :as ssearch]
            [wanderlust.problem :as pr]
            [wanderlust.objective :as obj]
            [wanderlust.constraint :as c]
            [wanderlust.protocols :as p]
            [wanderlust.search-helpers :as h]))

(deftest invalid-delta-contracts-test
  (let [p (h/make-subset-problem false)
        sol (pr/problem-random-solution p)
        val (pr/problem-validate p sol)
        bad-move (reify p/IMove (apply-move [_ s] s))]
    (testing "subset delta validation rejects non-subset moves"
      (let [ex (try (pr/validate-move p bad-move sol val)
                    nil
                    (catch clojure.lang.ExceptionInfo e e))]
        (is (some? ex))
        (is (re-find #"SubsetMove" (ex-message ex)))
        (is (contains? (ex-data ex) :move))))
    (testing "constraint delta callback error propagates as ex-info"
      (let [c-bad (c/constraint (fn [_ _] true)
                                (fn [_ _ _ _] (throw (ex-info "incompatible delta" {:kind :delta}))))
            p2 (sp/add-mandatory-constraint p c-bad)
            m (sm/swap-move (first (ss/unselected-seq sol)) (first (ss/selected-seq sol)))]
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"incompatible delta"
                              (pr/validate-move p2 m sol val)))))))

(deftest incompatible-tabu-memory-test
  (let [mem (ssearch/id-based-subset-tabu-memory 5)
        bad (reify p/IMove (apply-move [_ s] s))
        sol (ss/make-subset-solution (set (range 6)) #{0 1 2})]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"SubsetMove"
                          (tabu/is-tabu? mem bad sol)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"SubsetMove"
                          (tabu/register-visited! mem sol bad)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"SubsetMove"
                          (tabu/register-transition! mem sol bad sol)))))

(deftest stop-criterion-errors-test
  (testing "constructors reject invalid bounds"
    (is (thrown? clojure.lang.ExceptionInfo (sc/max-steps 0)))
    (is (thrown? clojure.lang.ExceptionInfo (sc/max-steps -5)))
    (is (thrown? clojure.lang.ExceptionInfo (sc/max-steps-without-improvement 0)))
    (is (thrown? clojure.lang.ExceptionInfo (sc/max-runtime 999 :microseconds)))
    (is (thrown? clojure.lang.ExceptionInfo (sc/max-runtime -1 :ms)))
    (is (thrown? clojure.lang.ExceptionInfo (sc/max-time-without-improvement 0 :ms)))
    (is (thrown? clojure.lang.ExceptionInfo (sc/min-delta-criterion 0.0)))
    (is (thrown? clojure.lang.ExceptionInfo (sc/min-delta-criterion -0.1))))
  (testing "check period validation"
    (let [s (descent/random-descent (h/make-subset-problem false) (h/swap-neigh))]
      (is (thrown? clojure.lang.ExceptionInfo (sc/set-stop-criterion-check-period s 0 :ms)))
      (is (identical? s (sc/set-stop-criterion-check-period s 1 :ms)))
      (sc/dispose! s))))

(deftest search-lifecycle-errors-test
  (let [s (descent/random-descent (h/make-subset-problem false) (h/swap-neigh))]
    (is (thrown? clojure.lang.ExceptionInfo (descent/set-neighbourhood! s nil)))
    (is (thrown? clojure.lang.ExceptionInfo (sc/set-current-solution! s nil)))
    (sc/dispose! s)
    (is (= :disposed (sc/status s)))
    (is (thrown? clojure.lang.ExceptionInfo (sc/start! s)))
    (is (thrown? clojure.lang.ExceptionInfo (sc/add-search-listener s {:step-completed (fn [_ _] nil)})))
    (is (thrown? clojure.lang.ExceptionInfo (sc/add-stop-criterion s (sc/max-steps 1)))))
  (let [p (h/make-subset-problem false)]
    (is (thrown? clojure.lang.ExceptionInfo (sc/make-search nil)))
    (is (thrown? clojure.lang.ExceptionInfo (pr/generic-problem nil nil (fn [_ _] nil))))
    (is (thrown? clojure.lang.ExceptionInfo (pr/generic-problem nil (obj/objective false (fn [_ _] 1)) nil)))))

(deftest solution-copy-and-modification-errors-test
  (testing "immutable checked copy equals original and modifications do not alias"
    (let [sol (ss/make-subset-solution (set (range 10)) #{1 2 3})
          copy (ss/subset-solution-copy sol)
          modified (ss/select-id copy 4)]
      (is (= sol copy))
      (is (= #{1 2 3} (ss/selected-ids sol)))
      (is (= #{1 2 3 4} (ss/selected-ids modified)))))
  (testing "selecting/deselecting unknown IDs throws with solution attached"
    (let [sol (ss/make-subset-solution #{1 2 3} #{1})]
      (let [ex (try (ss/select-id sol 99) nil (catch clojure.lang.ExceptionInfo e e))]
        (is (some? ex))
        (is (= 99 (:id (ex-data ex))))
        (is (= sol (:solution (ex-data ex)))))
      (let [ex (try (ss/deselect-id sol 99) nil (catch clojure.lang.ExceptionInfo e e))]
        (is (some? ex))
        (is (= 99 (:id (ex-data ex))))))))

(deftest subset-problem-constructor-errors-test
  (let [o (h/sum-ids-objective false)]
    (is (thrown? clojure.lang.ExceptionInfo (sp/subset-problem nil o 5)))
    (is (thrown? clojure.lang.ExceptionInfo (sp/subset-problem {:ids #{1 2 3}} nil 1)))
    (is (thrown? clojure.lang.ExceptionInfo (sp/subset-problem {:ids #{1 2 3}} o -1 2)))
    (is (thrown? clojure.lang.ExceptionInfo (sp/subset-problem {:ids #{1 2 3}} o 1 4)))
    (is (thrown? clojure.lang.ExceptionInfo (sp/subset-problem {:ids #{1 2 3}} o 2 1)))
    (let [p (sp/subset-problem {:ids #{1 2 3}} o 1 2)]
      (is (thrown? clojure.lang.ExceptionInfo (sp/set-subset-problem-data p nil)))
      (is (thrown? clojure.lang.ExceptionInfo (sp/set-min-subset-size p 0)))
      (is (thrown? clojure.lang.ExceptionInfo (sp/set-max-subset-size p 4))))))
