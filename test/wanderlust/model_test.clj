(ns wanderlust.model-test
  "Port of the core evaluation, validation, problem, and generic-problem tests
   (SimpleEvaluationTest, evaluations, validation classes, ProblemTest,
   GenericProblemTest)."
  (:require [clojure.test :refer [deftest is testing]]
            [wanderlust.evaluation :as ev]
            [wanderlust.validation :as v]
            [wanderlust.protocols :as p]
            [wanderlust.problem :as pr]
            [wanderlust.objective :as obj]
            [wanderlust.constraint :as c]
            [wanderlust.subset.solution :as ss]
            [wanderlust.subset.moves :as sm]))

;; ---------------------------------------------------------------------------
;; SimpleEvaluation / PenalizedEvaluation
;; ---------------------------------------------------------------------------

(deftest simple-evaluation-test
  (let [e (ev/simple-evaluation 987.654)]
    (is (= 987.654 (ev/value e))))
  (let [e (ev/simple-evaluation 123.456)]
    (is (= 123.456 (ev/value e)))
    (is (= 123.456 (ev/evaluation-value e))))
  (testing "numbers and evaluation maps implement value extraction"
    (is (= 5 (ev/value 5)))
    (is (= 7 (ev/value {:value 7 :aux :x})))
    (is (thrown? clojure.lang.ExceptionInfo (ev/value {:value :not-a-number})))))

(deftest penalized-evaluation-test
  (let [base (ev/simple-evaluation 10.0)
        p-pass v/penalizing-passed
        p-fail (v/penalizing-failed 3.0)]
    (testing "minimizing adds penalties"
      (let [pe (ev/penalized-evaluation base true {:a p-pass :b p-fail})]
        (is (= 13.0 (ev/value pe)))
        (is (= 10.0 (ev/value (ev/unpenalized pe))))
        (is (= p-fail (get (:penalties pe) :b)))))
    (testing "maximizing subtracts penalties"
      (let [pe (ev/penalized-evaluation base false {:a p-pass :b p-fail})]
        (is (= 7.0 (ev/value pe)))))))

;; ---------------------------------------------------------------------------
;; Validation classes
;; ---------------------------------------------------------------------------

(deftest simple-validation-test
  (is (true? (v/passed? (v/simple-validation true))))
  (is (false? (v/passed? (v/simple-validation false))))
  (is (true? (v/passed? v/passed)))
  (is (false? (v/passed? v/failed))))

(deftest simple-penalizing-validation-test
  (testing "FAILED factory assigns penalty"
    (let [pv (v/penalizing-failed 123.456)]
      (is (= 123.456 (v/penalty pv)))
      (is (false? (v/passed? pv)))))
  (testing "constructor validation"
    (is (thrown? clojure.lang.ExceptionInfo (v/penalizing-validation false 0.0)))
    (is (thrown? clojure.lang.ExceptionInfo (v/penalizing-validation false -3.6)))
    (is (true? (v/passed? (v/penalizing-validation true 6.3))))
    (is (true? (v/passed? (v/penalizing-validation true -1.0))))
    (is (true? (v/passed? (v/penalizing-validation true 0.0)))))
  (testing "getPenalty"
    (is (= 123.456 (v/penalty (v/penalizing-validation false 123.456))))
    (is (= 0.0 (v/penalty (v/penalizing-validation true 123.456))))
    (is (= 0.0 (v/penalty (v/penalizing-validation true -1))))
    (is (= 0.0 (v/penalty (v/penalizing-validation true 0))))))

(deftest unanimous-validation-test
  (let [uv0 (v/unanimous-validation)
        uv1 (v/add-validation uv0 :p v/passed)
        uv2 (v/add-validation uv1 :f v/failed)]
    (is (true? (v/passed? uv0)))
    (is (true? (v/passed? uv1)))
    (is (false? (v/passed? uv2)))
    (is (= v/passed (v/get-validation uv2 :p)))
    (is (= v/failed (v/get-validation uv2 :f)))))

;; ---------------------------------------------------------------------------
;; Problem default delta evaluation / validation (ProblemTest)
;; ---------------------------------------------------------------------------

(defn- sum-ids [sol]
  (reduce + 0 (ss/selected-ids sol)))

(defn- odd-only? [sol]
  (every? odd? (ss/selected-ids sol)))

(defn- make-odd-problem []
  (reify pr/Problem
    (problem-evaluate [_ sol] (ev/simple-evaluation (double (sum-ids sol))))
    (problem-validate [_ sol] (v/simple-validation (odd-only? sol)))
    (problem-minimizing? [_] false)
    (problem-random-solution [_] nil)))

(deftest problem-default-delta-test
  (let [problem (make-odd-problem)
        sol0 (ss/make-subset-solution #{1 2 3 4 5})
        eval0 (pr/problem-evaluate problem sol0)]
    (testing "default delta evaluation applies move, evaluates, and leaves solution unchanged"
      (is (= 0.0 (ev/value eval0)))
      (let [m1 (sm/addition-move 3)
            e1 (pr/evaluate-move problem m1 sol0 eval0)]
        (is (= 3.0 (ev/value e1)))
        (is (= 0 (ss/num-selected sol0)))
        (let [sol1 (p/apply-move m1 sol0)
              m2 (sm/addition-move 5)
              e2 (pr/evaluate-move problem m2 sol1 e1)]
          (is (= 8.0 (ev/value e2)))
          (let [sol2 (p/apply-move m2 sol1)
                m3 (sm/addition-move 2)
                e3 (pr/evaluate-move problem m3 sol2 e2)]
            (is (= 10.0 (ev/value e3)))))))
    (testing "default delta validation"
      (let [val0 (pr/problem-validate problem sol0)]
        (is (true? (v/passed? val0)))
        (let [m1 (sm/addition-move 3)
              v1 (pr/validate-move problem m1 sol0 val0)]
          (is (true? (v/passed? v1)))
          (let [sol1 (p/apply-move m1 sol0)
                m2 (sm/addition-move 5)
                v2 (pr/validate-move problem m2 sol1 v1)]
            (is (true? (v/passed? v2)))
            (let [sol2 (p/apply-move m2 sol1)
                  m3 (sm/addition-move 2)
                  v3 (pr/validate-move problem m3 sol2 v2)]
              (is (false? (v/passed? v3))))))))))

;; ---------------------------------------------------------------------------
;; GenericProblem
;; ---------------------------------------------------------------------------

(defn- fixed-objective
  ([v] (fixed-objective v false))
  ([v minimizing?]
   (obj/objective minimizing? (fn [_ _] (ev/simple-evaluation (double v))))))

(defn- always-satisfied-constraint []
  (c/constraint (fn [_ _] true)))

(defn- never-satisfied-constraint []
  (c/constraint (fn [_ _] false)))

(defn- always-satisfied-penalizing []
  (c/penalizing-constraint (fn [_ _] 0)))

(defn- never-satisfied-penalizing [pen]
  (c/penalizing-constraint (fn [_ _] pen)))

(deftest generic-problem-test
  (testing "constructor validation"
    (is (thrown? clojure.lang.ExceptionInfo
                 (pr/generic-problem nil nil (fn [_ _] nil))))
    (is (thrown? clojure.lang.ExceptionInfo
                 (pr/generic-problem nil (fixed-objective 10.0) nil))))
  (let [o0 (fixed-objective 10.0)
        base (pr/generic-problem nil o0 (fn [_ _] nil))]
    (testing "objective/data/random-generator accessors and error checks"
      (is (= o0 (:objective base)))
      (is (nil? (:data base)))
      (let [dummy "Dummy Data Object"]
        (is (= dummy (:data (pr/set-data base dummy)))))
      (is (thrown? clojure.lang.ExceptionInfo (pr/set-objective base nil)))
      (is (thrown? clojure.lang.ExceptionInfo (pr/set-random-solution-generator base nil)))
      (let [o1 (fixed-objective 128736.0)]
        (is (= o1 (:objective (pr/set-objective base o1)))))
      (let [gen (fn [_ _] 42)]
        (is (= gen (:random-generator (pr/set-random-solution-generator base gen))))))
    (testing "mandatory and penalizing constraint add/remove"
      (let [c0 (always-satisfied-constraint)
            c1 (never-satisfied-constraint)
            c2 (always-satisfied-penalizing)
            p1 (pr/add-mandatory-constraint base c0)
            p2 (pr/add-mandatory-constraint p1 c1)]
        (is (= 2 (count (pr/mandatory-constraints p2))))
        (let [[p3 removed2] (pr/remove-mandatory-constraint p2 c2)]
          (is (false? removed2))
          (is (= 2 (count (pr/mandatory-constraints p3)))))
        (let [[p4 r0] (pr/remove-mandatory-constraint p2 c0)
              [p5 r1] (pr/remove-mandatory-constraint p4 c1)
              [p6 r0b] (pr/remove-mandatory-constraint p5 c0)
              [p7 r1b] (pr/remove-mandatory-constraint p6 c1)]
          (is r0) (is r1) (is (not r0b)) (is (not r1b))
          (is (= 0 (count (pr/mandatory-constraints p7))))))
      (let [pc (always-satisfied-penalizing)
            pc2 (never-satisfied-penalizing 123.0)
            q1 (pr/add-penalizing-constraint base pc)]
        (is (= 1 (count (pr/penalizing-constraints q1))))
        (let [[q2 r1] (pr/remove-penalizing-constraint q1 pc2)
              [q3 r1b] (pr/remove-mandatory-constraint q1 pc)
              [q4 r2] (pr/remove-penalizing-constraint q1 pc)
              [q5 r3] (pr/remove-penalizing-constraint q4 pc)]
          (is (not r1)) (is (not r1b)) (is r2) (is (not r3))
          (is (= 0 (count (pr/penalizing-constraints q5)))))))
    (testing "validate without constraints and with unsatisfiable mandatory/penalizing"
      (let [sol (ss/make-subset-solution #{1 2 3})]
        (is (true? (v/passed? (pr/problem-validate base sol))))
        (let [p1 (pr/add-mandatory-constraint base (always-satisfied-constraint))
              p2 (pr/add-penalizing-constraint p1 (always-satisfied-penalizing))
              p3 (pr/add-mandatory-constraint p2 (never-satisfied-constraint))]
          (is (true? (v/passed? (pr/problem-validate p2 sol))))
          (is (false? (v/passed? (pr/problem-validate p3 sol))))
          (let [[p4 _] (pr/remove-mandatory-constraint p3 (last (pr/mandatory-constraints p3)))]
            (is (true? (v/passed? (pr/problem-validate p4 sol)))))
          (let [p4 (pr/add-penalizing-constraint p2 (never-satisfied-penalizing 123.0))]
            ;; penalizing constraint does not cause solution invalidity
            (is (true? (v/passed? (pr/problem-validate p4 sol))))))))
    (testing "delta validation with a custom constraint (inapplicable supported)"
      (let [prob (pr/generic-problem nil (fixed-objective 0.0) (fn [_ _] nil))
            cpos (c/constraint (fn [sol _] (pos? sol)))
            prob (pr/add-mandatory-constraint prob cpos)
            sol0 0
            curval (pr/problem-validate prob sol0)]
        (is (false? (v/passed? curval)))
        ;; custom move implemented via IMove returning incremented value
        (let [inc-move (reify p/IMove (apply-move [_ x] (inc x)))]
          ;; default delta validation applies pure move to solution
          (is (true? (v/passed? (pr/validate-move prob inc-move sol0 curval))))))))
  (testing "getViolatedConstraints"
    (let [sol (ss/make-subset-solution #{1 2 3})
          base (pr/generic-problem nil (fixed-objective 10.0) (fn [_ _] nil))]
      (is (empty? (pr/violated-constraints base sol)))
      (let [c0 (always-satisfied-constraint)
            pc0 (always-satisfied-penalizing)
            p1 (-> base (pr/add-mandatory-constraint c0) (pr/add-penalizing-constraint pc0))]
        (is (empty? (pr/violated-constraints p1 sol))))
      (let [bad (never-satisfied-constraint)
            p1 (pr/add-mandatory-constraint base bad)]
        (is (= #{bad} (pr/violated-constraints p1 sol))))
      (let [bad2 (never-satisfied-penalizing 123.0)
            p1 (pr/add-penalizing-constraint base bad2)]
        (is (= #{bad2} (pr/violated-constraints p1 sol))))))
  (testing "evaluate with fixed objective and penalizing constraints (max/min)"
    (let [sol (ss/make-subset-solution #{1 2 3})
          fixed 123.0
          base (pr/generic-problem nil (fixed-objective fixed) (fn [_ _] nil))
          c1 (always-satisfied-penalizing)
          c3 (never-satisfied-penalizing 1234.0)
          c4 (never-satisfied-penalizing 12345.0)]
      (is (= fixed (ev/value (pr/problem-evaluate base sol))))
      (let [p1 (pr/add-penalizing-constraint base c1)]
        (is (= fixed (ev/value (pr/problem-evaluate p1 sol)))))
      (let [p2 (pr/add-penalizing-constraint (pr/add-penalizing-constraint base c1) c3)]
        (is (= (- fixed 1234.0) (ev/value (pr/problem-evaluate p2 sol))))
        (let [p2min (pr/set-objective p2 (fixed-objective fixed true))]
          (is (= (+ fixed 1234.0) (ev/value (pr/problem-evaluate p2min sol)))))
        (let [p3 (pr/add-penalizing-constraint p2 c4)]
          (is (= (- fixed 1234.0 12345.0) (ev/value (pr/problem-evaluate p3 sol))))
          (let [p3min (pr/set-objective p3 (fixed-objective fixed true))]
            (is (= (+ fixed 1234.0 12345.0) (ev/value (pr/problem-evaluate p3min sol))))))))
    (testing "isMinimizing"
      (let [sol (ss/make-subset-solution #{1 2 3})
            base (pr/generic-problem nil (fixed-objective 123.0) (fn [_ _] nil))]
        (is (false? (pr/problem-minimizing? base)))
        (is (true? (pr/problem-minimizing? (pr/set-objective base (fixed-objective 123.0 true)))))))))

(deftest generic-problem-delta-penalty-test
  ;; Evaluate move updates the penalized evaluation with penalty delta or full penalty.
  (let [sol (ss/make-subset-solution #{1 2 3} #{1 3})
        objective (obj/objective true (fn [s _] (ev/simple-evaluation (double (sum-ids s)))))
        pc (c/penalizing-constraint (fn [s _] (if (contains? (ss/selected-ids s) 3) 10 0)))
        prob (pr/generic-problem nil objective (fn [_ _] nil) nil [pc])
        cur-eval (pr/problem-evaluate prob sol)]
    (is (= 14.0 (ev/value cur-eval))) ;; minimizing: 1+3 + 10
    (let [new-eval (pr/evaluate-move prob (sm/addition-move 2) sol cur-eval)]
      (is (= 16.0 (ev/value new-eval)))) ;; 1+2+3 + 10
    (let [new-eval (pr/evaluate-move prob (sm/deletion-move 1) sol cur-eval)]
      (is (= 13.0 (ev/value new-eval)))))) ;; 3 + 10
