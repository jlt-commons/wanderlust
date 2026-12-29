(ns wanderlust.search-piped-parallel-test
  "Port of PipedLocalSearchTest, ParallelTemperingTest, and
   BasicParallelSearchTest."
  (:require [clojure.test :refer [deftest is testing]]
            [wanderlust.search.core :as sc]
            [wanderlust.search.algo.descent :as descent]
            [wanderlust.search.algo.baselines :as baselines]
            [wanderlust.search.algo.piped :as piped]
            [wanderlust.search.algo.parallel :as parallel]
            [wanderlust.subset.problem :as sp]
            [wanderlust.subset.solution :as ss]
            [wanderlust.subset.search :as ssearch]
            [wanderlust.problem :as pr]
            [wanderlust.objective :as obj]
            [wanderlust.evaluation :as ev]
            [wanderlust.validation :as v]
            [wanderlust.search-helpers :as h]))

;; ---------------------------------------------------------------------------
;; PipedLocalSearchTest
;; ---------------------------------------------------------------------------

(deftest piped-local-search-test
  (let [p (h/make-subset-problem false)
        p2 (sp/subset-problem {:ids (set (range 10))}
                              (obj/objective false (fn [_ _] (ev/simple-evaluation 1.0))) 3)
        rd (descent/random-descent p (h/swap-neigh))
        sd (descent/steepest-descent p (h/swap-neigh))]
    (testing "constructor validation"
      (is (thrown? clojure.lang.ExceptionInfo (piped/piped-local-search p nil)))
      (is (thrown? clojure.lang.ExceptionInfo (piped/piped-local-search p [])))
      (is (thrown? clojure.lang.ExceptionInfo (piped/piped-local-search p [nil])))
      (is (thrown? clojure.lang.ExceptionInfo
                   (piped/piped-local-search p [(descent/random-descent p2 (h/swap-neigh))]))))
    (sc/dispose! rd)
    (sc/dispose! sd))
  (testing "single run minimizing pipeline"
    (let [p (h/make-subset-problem true)
          s (piped/piped-local-search p [(descent/random-descent p (h/swap-neigh))
                                         (descent/steepest-descent p (h/swap-neigh))])]
      (sc/add-stop-criterion s (sc/max-runtime 100 :ms))
      (sc/start! s)
      (is (some? (sc/best-solution s)))
      (is (v/passed? (sc/best-solution-validation s)))
      (sc/dispose! s)))
  (testing "constraints"
    (let [p (sp/add-mandatory-constraint (h/make-subset-problem false) (h/never-satisfied))
          s (piped/piped-local-search p [(descent/random-descent p (h/swap-neigh))
                                         (descent/steepest-descent p (h/swap-neigh))])]
      (sc/add-stop-criterion s (sc/max-runtime 50 :ms))
      (sc/start! s)
      (is (nil? (sc/best-solution s)))
      (sc/dispose! s))
    (let [p (sp/add-penalizing-constraint (h/make-subset-problem false) (h/never-penalized 7.8))
          s (piped/piped-local-search p [(descent/random-descent p (h/swap-neigh))
                                         (descent/steepest-descent p (h/swap-neigh))])]
      (sc/add-stop-criterion s (sc/max-runtime 50 :ms))
      (sc/start! s)
      (is (< (Math/abs (- (h/penalty-difference s) 7.8)) 1e-9))
      (sc/dispose! s)))
  (testing "dummy first stage followed by steepest descent"
    (let [p (h/make-subset-problem false)
          dummy (sc/make-search p "Dummy" {:kind :local
                                            :init-fn (fn [s] (sc/local-init! s))
                                            :step-fn (fn [s] (sc/stop! s))})
          sd (descent/steepest-descent p (h/swap-neigh))
          s (piped/piped-local-search p [dummy sd])]
      (sc/add-stop-criterion s (sc/max-runtime 100 :ms))
      (sc/start! s)
      (is (= #{15 16 17 18 19} (ss/selected-ids (sc/best-solution s))))
      (sc/dispose! s)))
  (testing "never ending stages are interrupted by parent runtime stop"
    (let [p (h/make-subset-problem false)
          stages (vec (repeatedly 3 #(descent/random-descent p (h/swap-neigh))))
          s (piped/piped-local-search p stages)]
      (sc/add-stop-criterion s (sc/max-runtime 30 :ms))
      (sc/start! s)
      (is (>= (sc/runtime s) 30))
      (doseq [st stages] (is (not= :running (sc/status st))))
      (sc/dispose! s)
      (doseq [st stages] (is (= :disposed (sc/status st))))))
  (testing "stop propagates and dispose disposes stages"
    (let [p (h/make-subset-problem false)
          st1 (descent/random-descent p (h/swap-neigh))
          st2 (descent/steepest-descent p (h/swap-neigh))
          s (piped/piped-local-search p [st1 st2])]
      (is (= 2 (count (piped/pipeline s))))
      (sc/dispose! s)
      (is (= :disposed (sc/status s)))
      (is (= :disposed (sc/status st1)))
      (is (= :disposed (sc/status st2))))))

;; ---------------------------------------------------------------------------
;; ParallelTemperingTest
;; ---------------------------------------------------------------------------

(deftest parallel-tempering-test
  (let [p (sp/subset-problem {:ids (set (range 10))} (h/sum-ids-objective false) 3)
        n (h/swap-neigh)]
    (testing "constructor validation"
      (is (thrown? clojure.lang.ExceptionInfo (parallel/parallel-tempering p nil 2 0.1 1.0)))
      (is (thrown? clojure.lang.ExceptionInfo (parallel/parallel-tempering p n 0 0.1 1.0)))
      (is (thrown? clojure.lang.ExceptionInfo (parallel/parallel-tempering p n 2 0.0 1.0)))
      (is (thrown? clojure.lang.ExceptionInfo (parallel/parallel-tempering p n 2 0.1 0.0)))
      (is (thrown? clojure.lang.ExceptionInfo (parallel/parallel-tempering p n 2 1.0 0.1)))
      (is (thrown? clojure.lang.ExceptionInfo (parallel/parallel-tempering p n 2 0.1 1.0 nil))))
    (testing "setReplicaSteps validation"
      (let [s (parallel/parallel-tempering p n 2 0.1 1.0)]
        (is (thrown? clojure.lang.ExceptionInfo (parallel/set-replica-steps! s 0)))
        (is (thrown? clojure.lang.ExceptionInfo (parallel/set-replica-steps! s -1)))
        (is (identical? s (parallel/set-replica-steps! s 7)))
        (is (= 7 (parallel/replica-steps s)))
        (sc/dispose! s)))
    (testing "custom factory, temperatures, set-neighbourhood and set-current propagate"
      (let [created (atom [])
            factory (fn [pr nb t]
                      (let [r (descent/metropolis-search "Replica" pr nb t)]
                        (swap! created conj [r t])
                        r))
            s (parallel/parallel-tempering p n 5 0.1 1.0 factory)]
        (is (= 5 (count @created)))
        (is (= 5 (count (parallel/replicas s))))
        (let [temps (mapv second @created)]
          (is (= (first temps) 0.1))
          (is (= (last temps) 1.0))
          (is (apply < temps)))
        (let [n2 (h/add-neigh)]
          (is (identical? s (descent/set-neighbourhood! s n2)))
          (doseq [r (parallel/replicas s)]
            (is (= n2 (descent/neighbourhood r)))))
        (is (thrown? clojure.lang.ExceptionInfo (descent/set-neighbourhood! s nil)))
        (let [sol (pr/problem-random-solution p)]
          (sc/set-current-solution! s sol)
          (doseq [r (parallel/replicas s)]
            (is (= sol (sc/current-solution r)))))
        (sc/dispose! s)
        (doseq [r (parallel/replicas s)] (is (= :disposed (sc/status r))))))
    (testing "single run, counters, constraints"
      (let [s (parallel/parallel-tempering p n 4 0.001 1.0)]
        (parallel/set-replica-steps! s 2)
        (sc/add-stop-criterion s (sc/max-steps 3))
        (sc/start! s)
        (is (some? (sc/best-solution s)))
        (is (v/passed? (sc/best-solution-validation s)))
        (is (pos? (+ (sc/num-accepted-moves s) (sc/num-rejected-moves s))))
        (sc/dispose! s))
      (let [pbad (sp/add-mandatory-constraint p (h/never-satisfied))
            s (parallel/parallel-tempering pbad n 2 0.001 1.0)]
        (parallel/set-replica-steps! s 1)
        (sc/add-stop-criterion s (sc/max-steps 2))
        (sc/start! s)
        (is (nil? (sc/best-solution s)))
        (sc/dispose! s))
      (let [ppen (sp/add-penalizing-constraint p (h/never-penalized 7.8))
            s (parallel/parallel-tempering ppen n 2 0.001 1.0)]
        (parallel/set-replica-steps! s 1)
        (sc/add-stop-criterion s (sc/max-steps 2))
        (sc/start! s)
        (is (< (Math/abs (- (h/penalty-difference s) 7.8)) 1e-9))
        (sc/dispose! s)))
    (testing "subsequent runs and minimizing"
      (doseq [minimizing? [false true]]
        (let [p2 (sp/subset-problem {:ids (set (range 10))} (h/sum-ids-objective minimizing?) 3)
              s (parallel/parallel-tempering p2 n 2 0.001 1.0)
              vals (atom [])]
          (parallel/set-replica-steps! s 1)
          (sc/add-stop-criterion s (sc/max-steps 4))
          (sc/start! s)
          (swap! vals conj (ev/value (sc/best-solution-evaluation s)))
          (sc/start! s)
          (swap! vals conj (ev/value (sc/best-solution-evaluation s)))
          (let [[a b] @vals]
            (if minimizing? (is (<= b a)) (is (>= b a))))
          (sc/dispose! s))))
    (testing "interrupt replica execution with runtime stop"
      (let [s (parallel/parallel-tempering p n 2 0.001 1.0)]
        (parallel/set-replica-steps! s 100000)
        (sc/add-stop-criterion s (sc/max-runtime 30 :ms))
        (sc/start! s)
        (is (>= (sc/runtime s) 30))
        (sc/dispose! s)))))

;; ---------------------------------------------------------------------------
;; BasicParallelSearchTest
;; ---------------------------------------------------------------------------

(deftest basic-parallel-search-test
  (let [p0 (h/make-subset-problem false)
        p (sp/subset-problem {:ids (set (range 10))} (h/sum-ids-objective false) 3)
        n (h/swap-neigh)
        subsearches [(descent/random-descent p n)
                     (descent/steepest-descent p n)
                     (baselines/random-search p)
                     (descent/metropolis-search p n 0.01)
                     (baselines/exhaustive-search p (ssearch/subset-solution-iterator (set (range 10)) 3))]
        parallel-search (parallel/basic-parallel-search p)]
    (testing "add/remove validation and searches list"
      (is (thrown? clojure.lang.ExceptionInfo
                   (parallel/add-search! parallel-search (baselines/random-search p0))))
      (is (thrown? clojure.lang.ExceptionInfo
                   (parallel/add-search! parallel-search (baselines/random-search p0))))
      (doseq [s subsearches]
        (is (identical? parallel-search (parallel/add-search! parallel-search s))))
      (is (= subsearches (parallel/searches parallel-search)))
      (let [r (first subsearches)
            rest (vec (rest subsearches))]
        (is (true? (parallel/remove-search! parallel-search r)))
        (is (= rest (parallel/searches parallel-search)))
        (parallel/add-search! parallel-search r)
        (is (true? (parallel/remove-search! parallel-search r)))
        (parallel/add-search! parallel-search r)))
    (testing "no subsearches throws on start"
      (let [empty-p (parallel/basic-parallel-search p)]
        (is (thrown? clojure.lang.ExceptionInfo (sc/start! empty-p)))
        (sc/dispose! empty-p)))
    (testing "single run, parent best aggregates subsearch bests, constraints, subsequent, minimizing"
      (let [ps (parallel/basic-parallel-search p)]
        (doseq [s subsearches] (parallel/add-search! ps s))
        (sc/add-stop-criterion ps (sc/max-runtime 80 :ms))
        (sc/start! ps)
        (is (some? (sc/best-solution ps)))
        (is (v/passed? (sc/best-solution-validation ps)))
        (let [pv (ev/value (sc/best-solution-evaluation ps))]
          (doseq [s subsearches]
            (when-let [e (sc/best-solution-evaluation s)]
              (is (>= pv (ev/value e))))))
        (sc/dispose! ps)
        (doseq [s subsearches] (is (= :disposed (sc/status s)))))
      (let [bad (sp/add-mandatory-constraint p (h/never-satisfied))
            ps (parallel/basic-parallel-search bad)
            s1 (descent/random-descent bad n)
            s2 (descent/steepest-descent bad n)]
        (parallel/add-search! ps s1)
        (parallel/add-search! ps s2)
        (sc/add-stop-criterion ps (sc/max-runtime 30 :ms))
        (sc/start! ps)
        (is (nil? (sc/best-solution ps)))
        (sc/dispose! ps))
      (let [pen (sp/add-penalizing-constraint p (h/never-penalized 7.8))
            ps (parallel/basic-parallel-search pen)
            s1 (descent/random-descent pen n)]
        (sc/add-stop-criterion s1 (sc/max-steps 5))
        (parallel/add-search! ps s1)
        (sc/add-stop-criterion ps (sc/max-steps 1))
        (sc/start! ps)
        (is (< (Math/abs (- (h/penalty-difference ps) 7.8)) 1e-9))
        (sc/dispose! ps)))
    (testing "subsequent runs monotonic and minimizing"
      (doseq [minimizing? [false true]]
        (let [p2 (sp/subset-problem {:ids (set (range 10))} (h/sum-ids-objective minimizing?) 3)
              ps (parallel/basic-parallel-search p2)
              s1 (descent/random-descent p2 n)
              s2 (descent/steepest-descent p2 n)]
          (sc/add-stop-criterion s1 (sc/max-steps 2))
          (parallel/add-search! ps s1)
          (parallel/add-search! ps s2)
          (sc/add-stop-criterion ps (sc/max-steps 2))
          (sc/start! ps)
          (let [a (ev/value (sc/best-solution-evaluation ps))]
            (sc/start! ps)
            (let [b (ev/value (sc/best-solution-evaluation ps))]
              (if minimizing? (is (<= b a)) (is (>= b a)))))
          (sc/dispose! ps))))))
