(ns wanderlust.search-core-test
  "Port of SearchTest, NeighbourhoodSearchTest, Single/MultiNeighbourhoodSearchTest."
  (:require [clojure.test :refer [deftest is testing]]
            [wanderlust.search.core :as sc]
            [wanderlust.search.algo.descent :as descent]
            [wanderlust.problem :as pr]
            [wanderlust.objective :as obj]
            [wanderlust.evaluation :as ev]
            [wanderlust.validation :as v]
            [wanderlust.util :as util]
            [wanderlust.subset.solution :as ss]
            [wanderlust.subset.problem :as sp]
            [wanderlust.subset.moves :as sm]
            [wanderlust.protocols :as p]
            [wanderlust.search-helpers :as h]))

(defn- identity-problem []
  (pr/generic-problem nil (obj/objective false (fn [sol _] (ev/simple-evaluation (double sol))))
                      (fn [_ _] 0)))

(defn- make-stepper
  "Search whose step-fn calls f with the search and returns; f stops or updates."
  [f]
  (sc/make-search (identity-problem) "Stepper" {:kind :plain :step-fn f}))

(deftest search-names-and-unique-ids-test
  (let [p (identity-problem)
        default (sc/make-search p)
        s2 (sc/make-search p "Named" {})]
    (is (= "Search" (sc/search-name default)))
    (is (= "Named" (sc/search-name s2)))
    (is (not= (sc/search-id default) (sc/search-id s2)))
    (sc/dispose! default)
    (sc/dispose! s2))
  (let [p (identity-problem)
        searches (vec (repeatedly 100 #(sc/make-search p "S" {})))]
    (is (= 100 (count (set (map sc/search-id searches)))))
    (doseq [s searches] (sc/dispose! s))))

(deftest search-lifecycle-and-status-test
  (testing "stop on idle has no effect"
    (let [s (make-stepper (fn [s] (sc/stop! s)))]
      (sc/stop! s)
      (is (= :idle (sc/status s)))
      (sc/dispose! s)))
  (testing "start/stop/status/runtime/steps metadata"
    (let [count-step (atom 0)
          s (make-stepper (fn [s]
                            (swap! count-step inc)
                            (when (>= @count-step 5) (sc/stop! s))))]
      (is (= :idle (sc/status s)))
      (is (= util/invalid-time-span (sc/runtime s)))
      (is (= util/invalid-step-count (sc/steps s)))
      (is (= util/invalid-time-span (sc/time-without-improvement s)))
      (is (= util/invalid-step-count (sc/steps-without-improvement s)))
      (is (= util/invalid-delta (sc/min-delta s)))
      (sc/start! s)
      (is (= :idle (sc/status s)))
      (is (= 5 (sc/steps s)))
      (is (>= (sc/runtime s) 0))
      (is (>= (sc/time-without-improvement s) 0))
      (is (<= (sc/time-without-improvement s) (sc/runtime s)))
      (is (>= (sc/steps-without-improvement s) 0))
      (is (<= (sc/steps-without-improvement s) (sc/steps s)))
      (is (or (= util/invalid-delta (sc/min-delta s)) (> (sc/min-delta s) 0)))
      (is (>= (sc/runtime s) 0))
      (sc/dispose! s)
      (is (= :disposed (sc/status s)))
      (sc/dispose! s)
      (is (= :disposed (sc/status s)))
      (is (>= (sc/runtime s) 0))))
  (testing "dispose non-idle throws; assert-idle while running throws"
    (let [s (make-stepper (fn [s]
                            (try (Thread/sleep 2) (catch Throwable _ nil))))
          f (future (sc/start! s))]
      (loop [_ 0]
        (when-not (= :running (sc/status s))
          (Thread/sleep 2)
          (recur 0)))
      (is (thrown? clojure.lang.ExceptionInfo (sc/assert-idle s "must be idle")))
      (is (thrown? clojure.lang.ExceptionInfo (sc/dispose! s)))
      (sc/stop! s)
      @f
      (is (= :idle (sc/status s)))
      (sc/dispose! s)
      (is (= :disposed (sc/status s)))
      (is (thrown? clojure.lang.ExceptionInfo (sc/start! s))))))

(deftest search-listeners-and-stop-criteria-test
  (let [events (atom [])
        listener {:search-started (fn [s] (swap! events conj [:started (sc/status s)]))
                  :new-best-solution (fn [s sol ev val] (swap! events conj [:best sol]))
                  :step-completed (fn [s n] (swap! events conj [:step n]))
                  :search-stopped (fn [s] (swap! events conj [:stopped]))
                  :status-changed (fn [s st] (swap! events conj [:status st]))}
        step-fn (fn [s]
                  (let [done (sc/steps s)]
                    (cond
                      (= done 0) (sc/update-best-solution! s 1)
                      (= done 2) (sc/update-best-solution! s 3))))
        s (make-stepper step-fn)
        l2 {:step-completed (fn [_ _] nil)}]
    (is (identical? s (sc/add-search-listener s listener)))
    (is (false? (sc/remove-search-listener s l2)))
    (is (identical? s (sc/add-stop-criterion s (sc/max-steps 5))))
    (let [crit (sc/max-runtime 10000 :ms)]
      (is (identical? s (sc/add-stop-criterion s crit)))
      (is (true? (sc/remove-stop-criterion s crit)))
      (is (false? (sc/remove-stop-criterion s crit))))
    (sc/start! s)
    (is (= 5 (sc/steps s)))
    (is (= 3 (sc/best-solution s)))
    (is (= 3.0 (ev/value (sc/best-solution-evaluation s))))
    (is (= 2.0 (sc/min-delta s)))
    (is (= 2 (sc/steps-without-improvement s)))
    (is (= 1 (count (filter #(= :started (first %)) @events))))
    (is (= 1 (count (filter #(= :stopped (first %)) @events))))
    (is (= 5 (count (filter #(= :step (first %)) @events))))
    (is (= [1 3] (mapv second (filter #(= :best (first %)) @events))))
    (is (= [[:status :initializing]
            [:started :initializing]
            [:status :running]
            [:status :terminating]
            [:stopped]
            [:status :idle]]
           (vec (remove #(= :step (first %)) (remove #(= :best (first %)) @events)))))
    (testing "second run resets steps and retains best"
      (reset! events [])
      (sc/start! s)
      (is (= 5 (sc/steps s)))
      (is (= 3 (sc/best-solution s)))
      ;; no improvement in second run (solutions 1 and 3 do not beat retained best 3)
      (is (empty? (filter #(= :best (first %)) @events))))
    (sc/clear-search-listeners s)
    (reset! events [])
    (sc/start! s)
    (is (empty? @events))
    (sc/clear-stop-criteria s)
    (sc/dispose! s))
  (testing "remove listener works"
    (let [called (atom 0)
          l {:step-completed (fn [_ _] (swap! called inc))}
          s (make-stepper (fn [s] (sc/stop! s)))]
      (sc/add-search-listener s l)
      (is (true? (sc/remove-search-listener s l)))
      (sc/start! s)
      (is (= 0 @called))
      (sc/dispose! s))))

(deftest neighbourhood-search-core-test
  (let [problem (h/make-subset-problem false)
        initial (ss/make-subset-solution h/ids #{0 1 2 3 4})
        s (descent/random-descent problem (h/swap-neigh))]
    (sc/set-current-solution! s initial)
    (is (= initial (sc/current-solution s)))
    (is (= 10.0 (ev/value (sc/current-solution-evaluation s))))
    (is (= 10.0 (ev/value (sc/best-solution-evaluation s))))
    (is (thrown? clojure.lang.ExceptionInfo (sc/set-current-solution! s nil)))
    (sc/dispose! s))
  (testing "single/multi-neighbourhood set and validation"
    (let [s (descent/steepest-descent (h/make-subset-problem false) (h/swap-neigh))
          n2 (h/add-neigh)]
      (is (identical? s (descent/set-neighbourhood! s n2)))
      (is (= n2 (descent/neighbourhood s)))
      (is (thrown? clojure.lang.ExceptionInfo (descent/set-neighbourhood! s nil)))
      (sc/dispose! s)))
  (testing "accept/reject counters and statuses"
    (let [p (h/make-subset-problem false)
          s (descent/random-descent p (h/swap-neigh))]
      (sc/add-stop-criterion s (sc/max-steps 20))
      (sc/start! s)
      (is (>= (+ (sc/num-accepted-moves s) (sc/num-rejected-moves s)) 20))
      (is (>= (sc/num-accepted-moves s) 0))
      (is (>= (sc/num-rejected-moves s) 0))
      (sc/dispose! s))))

(deftest search-with-constraint-test
  (testing "unsatisfiable mandatory constraint yields no best solution"
    (let [p (sp/add-mandatory-constraint (h/make-subset-problem false) (h/never-satisfied))
          s (descent/random-descent p (h/swap-neigh))]
      (sc/add-stop-criterion s (sc/max-steps 10))
      (sc/start! s)
      (is (nil? (sc/best-solution s)))
      (sc/dispose! s)))
  (testing "satisfied mandatory constraint"
    (let [p (sp/add-mandatory-constraint (h/make-subset-problem false) (h/always-satisfied))
          s (descent/random-descent p (h/swap-neigh))]
      (sc/add-stop-criterion s (sc/max-steps 10))
      (sc/start! s)
      (is (some? (sc/best-solution s)))
      (is (v/passed? (sc/best-solution-validation s)))
      (sc/dispose! s))))

(deftest neighbourhood-get-best-move-and-accept-test
  (let [p (h/make-subset-problem false)
        neigh (h/swap-neigh)
        s (descent/random-descent p neigh)
        sol0 (ss/make-subset-solution h/ids #{0 1 2 3 4})]
    (sc/set-current-solution! s sol0)
    (is (true? (sc/is-improvement? s (sm/swap-move 9 0))))
    (let [improving (sm/swap-move 9 0)
          small-imp (sm/swap-move 5 4)
          moves [small-imp improving]]
      (testing "best move picks largest delta; first-improvement picks first improving"
        (is (= improving (sc/get-best-move s moves true false)))
        (is (= small-imp (sc/get-best-move s moves true true)))
        (is (= improving (sc/get-best-move s moves false false))))
      (testing "filters restrict candidate moves"
        (is (= small-imp (sc/get-best-move s moves false false [(fn [m] (= 5 (:add m)))])))
        (is (nil? (sc/get-best-move s moves false false [(constantly false)])))))
    (testing "no improving move returns nil when required"
      (let [sol-opt (ss/make-subset-solution h/ids #{15 16 17 18 19})]
        (sc/set-current-solution! s sol-opt)
        (is (false? (sc/is-improvement? s (sm/swap-move 14 19))))
        (is (nil? (sc/get-best-move s (p/all-moves neigh sol-opt) true)))))
    (testing "accept and reject counters/current update"
      (sc/set-current-solution! s sol0)
      (is (true? (sc/accept-move! s (sm/swap-move 9 0))))
      (is (= #{1 2 3 4 9} (ss/selected-ids (sc/current-solution s))))
      (is (= 1 (sc/num-accepted-moves s)))
      (sc/reject-move! s (sm/swap-move 8 1))
      (is (= 1 (sc/num-rejected-moves s))))
    (sc/dispose! s)))
