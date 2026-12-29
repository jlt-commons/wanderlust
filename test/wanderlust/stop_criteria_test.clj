(ns wanderlust.stop-criteria-test
  "Port of MaxRuntimeTest, MaxStepsTest, MaxStepsWithoutImprovementTest,
   MaxTimeWithoutImprovementTest, and MinDeltaTest."
  (:require [clojure.test :refer [deftest is testing]]
            [wanderlust.search.core :as sc]
            [wanderlust.search.algo.descent :as descent]
            [wanderlust.problem :as pr]
            [wanderlust.objective :as obj]
            [wanderlust.evaluation :as ev]
            [wanderlust.search-helpers :as h]))

(defn- identity-problem
  ([minimizing?]
   (pr/generic-problem nil
                       (obj/objective minimizing? (fn [sol _] (ev/simple-evaluation (double sol))))
                       (fn [_ _] 0))))

(defn- plain-search [minimizing? step-fn name]
  (sc/make-search (identity-problem minimizing?) name {:kind :plain :step-fn step-fn}))

(deftest max-steps-test
  (is (thrown? clojure.lang.ExceptionInfo (sc/max-steps 0)))
  (is (thrown? clojure.lang.ExceptionInfo (sc/max-steps -1)))
  (testing "default period, short period, subsequent runs, minimizing"
    (doseq [minimizing? [false true]]
      (let [s (plain-search minimizing? (fn [s] nil) "MaxStepsSearch")]
        (sc/add-stop-criterion s (sc/max-steps 10))
        (sc/start! s)
        (is (= 10 (sc/steps s)))
        (sc/set-stop-criterion-check-period s 1 :ms)
        (dotimes [_ 4]
          (sc/start! s)
          (is (= 10 (sc/steps s))))
        (sc/dispose! s)))
    (let [step-counter (atom 0)
          s (plain-search false (fn [s]
                                  (let [n (swap! step-counter inc)]
                                    (when (even? n) (sc/update-best-solution! s n))))
                          "ImprovingSearch")]
      (sc/add-stop-criterion s (sc/max-steps 10))
      (sc/start! s)
      (is (= 10 (sc/steps s)))
      (is (= 10 (sc/best-solution s)))
      (is (= 10.0 (ev/value (sc/best-solution-evaluation s))))
      (sc/dispose! s))))

(deftest max-steps-without-improvement-test
  (is (thrown? clojure.lang.ExceptionInfo (sc/max-steps-without-improvement 0)))
  (is (thrown? clojure.lang.ExceptionInfo (sc/max-steps-without-improvement -1)))
  (testing "stops after limit of steps without improvement; improvement resets counter"
    (let [s (plain-search false
                          (fn [s]
                            (when (= 2 (sc/steps s))
                              (sc/update-best-solution! s 10)))
                          "SwiSearch")]
      (sc/add-stop-criterion s (sc/max-steps-without-improvement 3))
      (sc/start! s)
      (is (= 6 (sc/steps s)))
      (is (= 10 (sc/best-solution s)))
      (sc/set-stop-criterion-check-period s 1 :ms)
      (sc/dispose! s)))
  (testing "improvement at final step of limit prevents stop"
    (let [s (plain-search false
                          (fn [s]
                            (let [k (sc/steps s)]
                              (when (zero? (mod k 2)) (sc/update-best-solution! s k))))
                          "SwiResetSearch")]
      (sc/add-stop-criterion s (sc/max-steps-without-improvement 2))
      (sc/add-stop-criterion s (sc/max-steps 8))
      (sc/start! s)
      (is (= 8 (sc/steps s)))
      (sc/dispose! s))))

(deftest max-runtime-test
  (is (thrown? clojure.lang.ExceptionInfo (sc/max-runtime 999 :microseconds)))
  (is (thrown? clojure.lang.ExceptionInfo (sc/max-runtime 0 :ms)))
  (testing "stops at runtime limit"
    (let [s (plain-search false (fn [s]
                                  (try (Thread/sleep 5) (catch Throwable _ nil)))
                          "RuntimeSearch")]
      (sc/add-stop-criterion s (sc/max-runtime 30 :ms))
      (sc/start! s)
      (is (>= (sc/runtime s) 30))
      (is (pos? (sc/steps s)))
      (sc/set-stop-criterion-check-period s 1 :ms)
      (sc/dispose! s)))
  (testing "subsequent runs with runtime limit monotonic best and minimizing"
    (doseq [minimizing? [false true]]
      (let [p (h/make-subset-problem minimizing?)
            s (descent/random-descent p (h/swap-neigh))
            values (atom [])]
        (sc/add-stop-criterion s (sc/max-runtime 25 :ms))
        (dotimes [_ 3]
          (sc/start! s)
          (when-let [e (sc/best-solution-evaluation s)]
            (swap! values conj (ev/value e))))
        ;; best is retained: successive values nondecreasing (max) / nonincreasing (min)
        (let [vs @values]
          (if minimizing?
            (is (every? true? (map <= (rest vs) vs)))
            (is (every? true? (map >= (rest vs) vs)))))
        (sc/dispose! s)))))

(deftest max-time-without-improvement-test
  (is (thrown? clojure.lang.ExceptionInfo (sc/max-time-without-improvement 999 :microseconds)))
  (is (thrown? clojure.lang.ExceptionInfo (sc/max-time-without-improvement 0 :ms)))
  (testing "stops after time without improvement"
    (let [s (plain-search false (fn [s]
                                  (try (Thread/sleep 5) (catch Throwable _ nil)))
                          "TimeSwiSearch")]
      (sc/add-stop-criterion s (sc/max-time-without-improvement 25 :ms))
      (sc/start! s)
      (is (>= (sc/time-without-improvement s) 25))
      (is (pos? (sc/steps s)))
      (sc/dispose! s)))
  (testing "improvements reset time without improvement"
    (let [s (plain-search false (fn [s]
                                  (try (Thread/sleep 5) (catch Throwable _ nil))
                                  (sc/update-best-solution! s (inc (sc/steps s))))
                          "TimeResetSearch")]
      (sc/add-stop-criterion s (sc/max-time-without-improvement 50 :ms))
      (sc/add-stop-criterion s (sc/max-steps 3))
      (sc/start! s)
      (is (= 3 (sc/steps s)))
      (is (< (sc/runtime s) 50))
      (sc/dispose! s))))

(deftest stop-criterion-check-period-scheduled-test
  (letfn [(probe [period-ms]
            (let [in-step? (atom false)
                  during-step-calls (atom 0)
                  status-after-sleep (atom nil)
                  criterion (reify sc/StopCriterion
                              (search-should-stop? [_ _]
                                (when @in-step?
                                  (swap! during-step-calls inc)
                                  true)))
                  s (plain-search false
                                  (fn [s]
                                    (reset! in-step? true)
                                    (try
                                      (Thread/sleep 120)
                                      (reset! status-after-sleep (sc/status s))
                                      (finally (reset! in-step? false))))
                                  "PeriodicCheckSearch")]
              (sc/add-stop-criterion s criterion)
              (sc/add-stop-criterion s (sc/max-steps 1))
              (sc/set-stop-criterion-check-period s period-ms :ms)
              (sc/start! s)
              (let [res {:steps (sc/steps s)
                         :status-after-sleep @status-after-sleep
                         :during-step-calls @during-step-calls}]
                (sc/dispose! s)
                res)))]
    (let [fast (probe 1)
          slow (probe 100000)]
      (is (= 1 (:steps fast) (:steps slow)))
      (is (pos? (:during-step-calls fast)))
      (is (zero? (:during-step-calls slow)))
      (is (= :terminating (:status-after-sleep fast)))
      (is (= :running (:status-after-sleep slow))))))

(deftest min-delta-test
  (is (thrown? clojure.lang.ExceptionInfo (sc/min-delta-criterion 0.0)))
  (is (thrown? clojure.lang.ExceptionInfo (sc/min-delta-criterion -1e-13)))
  (testing "stops when observed improvement delta falls below threshold"
    (doseq [minimizing? [false true]]
      (let [updates (if minimizing? [29 19 10] [10 20 29])
            s (plain-search minimizing?
                            (fn [s]
                              (let [k (sc/steps s)]
                                (when (< k (count updates))
                                  (sc/update-best-solution! s (nth updates k)))))
                            "MinDeltaSearch")]
        (sc/add-stop-criterion s (sc/min-delta-criterion 9.5))
        (sc/start! s)
        (is (= 3 (sc/steps s)))
        (is (= 9.0 (sc/min-delta s)))
        (sc/set-stop-criterion-check-period s 1 :ms)
        (sc/dispose! s))))
  (testing "min delta not triggered above threshold"
    (let [s (plain-search false
                          (fn [s]
                            (let [k (sc/steps s)]
                              (when (< k 3)
                                (sc/update-best-solution! s (* (inc k) 10)))))
                          "MinDeltaNoStopSearch")]
      (sc/add-stop-criterion s (sc/min-delta-criterion 5.0))
      (sc/add-stop-criterion s (sc/max-steps 4))
      (sc/start! s)
      (is (= 4 (sc/steps s)))
      (is (= 10.0 (sc/min-delta s)))
      (sc/dispose! s))))
