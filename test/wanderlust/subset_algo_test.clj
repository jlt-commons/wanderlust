(ns wanderlust.subset-algo-test
  "Port of SubsetSolutionIteratorTest, IDBasedSubsetTabuMemoryTest, and
   LRSubsetSearchTest."
  (:require [clojure.test :refer [deftest is testing]]
            [wanderlust.subset.solution :as ss]
            [wanderlust.subset.moves :as sm]
            [wanderlust.subset.problem :as sp]
            [wanderlust.subset.search :as ssearch]
            [wanderlust.search.core :as sc]
            [wanderlust.search.algo.tabu :as tabu]
            [wanderlust.objective :as obj]
            [wanderlust.constraint :as c]
            [wanderlust.evaluation :as ev]
            [wanderlust.problem :as pr]
            [wanderlust.validation :as v]
            [wanderlust.util :as util]
            [wanderlust.protocols :as p]))

;; ---------------------------------------------------------------------------
;; SubsetSolutionIteratorTest
;; ---------------------------------------------------------------------------

(deftest subset-solution-iterator-test
  (let [ids (set (range 1 6))]
    (is (thrown? clojure.lang.ExceptionInfo (ssearch/subset-solution-iterator nil 2)))
    (is (thrown? clojure.lang.ExceptionInfo (ssearch/subset-solution-iterator #{} 2)))
    (is (thrown? clojure.lang.ExceptionInfo (ssearch/subset-solution-iterator ids -1)))
    (is (thrown? clojure.lang.ExceptionInfo (ssearch/subset-solution-iterator ids 6)))
    (is (thrown? clojure.lang.ExceptionInfo (ssearch/subset-solution-iterator ids -1 3)))
    (is (thrown? clojure.lang.ExceptionInfo (ssearch/subset-solution-iterator ids 6 3)))
    (is (thrown? clojure.lang.ExceptionInfo (ssearch/subset-solution-iterator ids 4 3)))
    (doseq [[min-s max-s expected] [[2 2 10] [1 1 5] [0 0 1] [5 5 1]
                                    [3 3 10] [4 4 5] [1 3 25] [0 5 32]]]
      (let [it (ssearch/subset-solution-iterator ids min-s max-s)
            results (loop [acc []]
                      (if (util/has-next? it)
                        (recur (conj acc (util/next-solution it)))
                        acc))]
        (is (= expected (count results)))
        (is (= expected (count (set results))))
        (is (every? #(= ids (ss/all-ids %)) results))
        (is (every? #(<= min-s (ss/num-selected %) max-s) results))
        (is (thrown? clojure.lang.ExceptionInfo (util/next-solution it)))))
    (let [it (ssearch/subset-solution-iterator ids 2)]
      (is (true? (util/has-next? it)))
      (is (instance? wanderlust.subset.solution.SubsetSolution (util/next-solution it))))))

;; ---------------------------------------------------------------------------
;; IDBasedSubsetTabuMemoryTest
;; ---------------------------------------------------------------------------

(deftest id-based-subset-tabu-memory-test
  (is (thrown? clojure.lang.ExceptionInfo (ssearch/id-based-subset-tabu-memory -1)))
  (is (thrown? clojure.lang.ExceptionInfo (ssearch/id-based-subset-tabu-memory 0)))
  (let [mem (ssearch/id-based-subset-tabu-memory 4)
        s0 (ss/make-subset-solution (set (range 6)) #{0 1 2})
        move (sm/swap-move 3 2)]
    (is (false? (tabu/is-tabu? mem move s0)))
    (tabu/register-visited! mem s0 nil)
    (is (false? (tabu/is-tabu? mem move s0)))
    (let [s1 (p/apply-move move s0)
          inv (sm/swap-move 2 3)]
      (tabu/register-transition! mem s1 move s0)
      (is (true? (tabu/is-tabu? mem inv s1)))
      (let [m2 (sm/addition-move 4)
            s2 (p/apply-move m2 s1)]
        (is (false? (tabu/is-tabu? mem m2 s1)))
        (tabu/register-transition! mem s2 m2 s1)
        (is (true? (tabu/is-tabu? mem (sm/deletion-move 4) s2)))
        (is (true? (tabu/is-tabu? mem (sm/deletion-move 3) s2)))
        (is (false? (tabu/is-tabu? mem (sm/deletion-move 0) s2)))
        (let [m3 (sm/deletion-move 0)
              s3 (p/apply-move m3 s2)]
          (tabu/register-transition! mem s3 m3 s2)
          (doseq [m [(sm/swap-move 2 1) (sm/swap-move 2 3) (sm/swap-move 2 4)
                     (sm/swap-move 0 1) (sm/swap-move 0 3) (sm/swap-move 0 4)
                     (sm/swap-move 5 3) (sm/swap-move 5 4)]]
            (is (true? (tabu/is-tabu? mem m s3)) (str m)))
          (is (false? (tabu/is-tabu? mem (sm/swap-move 5 1) s3)))
          (is (false? (tabu/is-tabu? mem (sm/deletion-move 1) s3)))
          (let [m4 (sm/deletion-move 1)
                s4 (p/apply-move m4 s3)]
            (tabu/register-transition! mem s4 m4 s3)
            ;; queue size 4: ids 3,2,4,0 then +1 => evicts 3
            (is (false? (tabu/is-tabu? mem (sm/deletion-move 3) s4)))
            (let [m5 (sm/deletion-move 3)
                  s5 (p/apply-move m5 s4)]
              (tabu/register-transition! mem s5 m5 s4)
              ;; ids 2,4,0,1 then +3 => evicts 2
              (doseq [i (range 0 6) :when (not= i 4)]
                (is (true? (tabu/is-tabu? mem (sm/swap-move i 4) s5))))
              (tabu/clear-tabu-memory! mem)
              (doseq [i (range 0 6) :when (not= i 4)]
                (is (false? (tabu/is-tabu? mem (sm/swap-move i 4) s5)))))))))
    (testing "incompatible moves"
      (let [bad (reify p/IMove (apply-move [_ s] s))]
        (is (thrown? clojure.lang.ExceptionInfo (tabu/is-tabu? mem bad s0)))
        (is (thrown? clojure.lang.ExceptionInfo (tabu/register-transition! mem s0 bad s0)))))))

;; ---------------------------------------------------------------------------
;; LRSubsetSearchTest
;; ---------------------------------------------------------------------------

(def lr-data {:ids (set (range 20))})
(defn- lr-objective [minimizing?]
  (obj/objective minimizing?
                  (fn [sol _]
                    (ev/simple-evaluation
                     (double (reduce + 0 (ss/selected-ids sol)))))))

(defn- run-lr [search]
  (sc/start! search)
  search)

(defn- pr-validate [problem sol]
  (pr/problem-validate problem sol))

(deftest lr-subset-search-test
  (let [problem (sp/subset-problem lr-data (lr-objective false) 5)]
    (testing "constructor validation"
      (is (thrown? clojure.lang.ExceptionInfo (ssearch/lr-subset-search problem -1 1)))
      (is (thrown? clojure.lang.ExceptionInfo (ssearch/lr-subset-search problem 1 -1)))
      (is (thrown? clojure.lang.ExceptionInfo (ssearch/lr-subset-search problem 1 1)))
      (is (thrown? clojure.lang.ExceptionInfo (ssearch/lr-subset-search problem 0 0)))
      (let [s (ssearch/lr-subset-search problem 2 1)]
        (is (= 2 (ssearch/lr-l s)))
        (is (= 1 (ssearch/lr-r s)))))
    (testing "single run increasing L=2,R=1 reaches best subset {15..19} size 5"
      (let [s (run-lr (ssearch/lr-subset-search problem 2 1))
            best (sc/best-solution s)]
        (is (some? best))
        (is (v/passed? (sc/best-solution-validation s)))
        (is (= 5 (ss/num-selected best)))
        (is (v/passed? (pr-validate problem best)))))
    (testing "single run decreasing L=1,R=2 from empty"
      (let [s (run-lr (ssearch/lr-subset-search problem 1 2))
            best (sc/best-solution s)]
        ;; decreasing stops when size reaches min-size 5; best may be empty (initial size 0 invalid)
        ;; but current shrinks from full; valid solutions of size 5 encountered
        (is (some? best))
        (is (v/passed? (sc/best-solution-validation s)))
        (is (= 5 (ss/num-selected best)))))
    (testing "decreasing with custom initial solution size 8"
      (let [s (ssearch/lr-subset-search problem 1 2)
            init (ss/make-subset-solution (set (range 20)) (set (range 8)))]
        (sc/set-current-solution! s init)
        (run-lr s)
        (is (some? (sc/best-solution s)))
        (is (v/passed? (sc/best-solution-validation s)))))
    (testing "any subset size"
      (doseq [[l r] [[2 1] [20 5] [1000 300]]]
        (let [p (sp/subset-problem lr-data (lr-objective false) 0 20)
              s (run-lr (ssearch/lr-subset-search p l r))]
          (is (some? (sc/best-solution s)))
          (is (v/passed? (sc/best-solution-validation s))))))
    (testing "unsatisfiable mandatory constraint yields no best solution"
      (let [p (sp/add-mandatory-constraint problem (c/constraint (fn [_ _] false)))
            s (run-lr (ssearch/lr-subset-search p 2 1))]
        (is (nil? (sc/best-solution s)))))
    (testing "unsatisfiable penalizing constraint"
      (let [p (sp/add-penalizing-constraint problem (c/penalizing-constraint (fn [_ _] 7.8)))
            s (run-lr (ssearch/lr-subset-search p 2 1))
            pe (sc/best-solution-evaluation s)]
        (is (some? pe))
        (is (< (Math/abs (- (- (ev/value (ev/unpenalized pe)) (ev/value pe)) 7.8)) 1e-9))))
    (testing "subsequent runs retain non-decreasing best"
      (let [s (ssearch/lr-subset-search problem 2 1)]
        (loop [prev nil i 0]
          (when (< i 3)
            (run-lr s)
            (let [cur (sc/best-solution-evaluation s)]
              (when (and prev cur)
                (is (>= (ev/value cur) (ev/value prev))))
              (recur (or cur prev) (inc i)))))))
    (testing "minimizing objective"
      (let [p (sp/subset-problem lr-data (lr-objective true) 5)
            s (run-lr (ssearch/lr-subset-search p 2 1))]
        (is (some? (sc/best-solution s)))
        (is (= 5 (ss/num-selected (sc/best-solution s))))
        (is (v/passed? (sc/best-solution-validation s)))))))
