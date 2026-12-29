(ns wanderlust.subset-test
  "Port of SubsetSolutionTest, SubsetValidationTest, and SubsetProblemTest."
  (:require [clojure.test :refer [deftest is testing]]
            [wanderlust.subset.solution :as ss]
            [wanderlust.subset.problem :as sp]
            [wanderlust.subset.moves :as sm]
            [wanderlust.objective :as obj]
            [wanderlust.constraint :as c]
            [wanderlust.evaluation :as ev]
            [wanderlust.validation :as v]
            [wanderlust.problem :as pr]
            [wanderlust.protocols :as p]
            [wanderlust.util :as util]))

(def ids (set (range 100)))

(deftest subset-solution-constructor-test
  (testing "invalid inputs are rejected"
    (is (thrown? clojure.lang.ExceptionInfo (ss/make-subset-solution nil)))
    (is (thrown? clojure.lang.ExceptionInfo (ss/make-subset-solution #{1 nil 3})))
    (is (thrown? clojure.lang.ExceptionInfo (ss/make-subset-solution #{})))
    (is (thrown? clojure.lang.ExceptionInfo (ss/make-subset-solution #{1 2 3} nil)))
    (is (thrown? clojure.lang.ExceptionInfo (ss/make-subset-solution #{1 2 3} #{2 nil})))
    (is (thrown? clojure.lang.ExceptionInfo (ss/make-subset-solution #{1 2 3} #{2 4}))))
  (testing "initial selection"
    (let [s (ss/make-subset-solution #{1 2 3} #{2})]
      (is (= #{1 2 3} (ss/all-ids s)))
      (is (= #{2} (ss/selected-ids s)))
      (is (= #{1 3} (ss/unselected-ids s)))
      (is (= [1 2 3] (ss/all-seq s)))
      (is (= [2] (ss/selected-seq s)))
      (is (= [1 3] (ss/unselected-seq s))))))

(deftest subset-solution-select-deselect-test
  (let [base (ss/make-subset-solution ids)]
    (testing "select valid/unselected/selected/unknown"
      (let [s1 (ss/select-id base 5)]
        (is (= #{5} (ss/selected-ids s1)))
        (is (= 0 (ss/num-selected base)))
        (let [s2 (ss/select-id s1 5)]
          (is (= s1 s2)))
        (is (thrown? clojure.lang.ExceptionInfo (ss/select-id base 100)))
        (let [d1 (ss/deselect-id s1 5)]
          (is (= #{} (ss/selected-ids d1)))
          (is (= d1 (ss/deselect-id d1 5)))
          (is (thrown? clojure.lang.ExceptionInfo (ss/deselect-id base 100))))))
    (testing "selectAll/deselectAll with collections and no args"
      (let [sel (set (range 0 100 2))
            s1 (ss/select-all base sel)]
        (is (= sel (ss/selected-ids s1)))
        (is (= sel (ss/selected-ids (ss/select-all s1 #{0 2 4}))))
        (is (thrown? clojure.lang.ExceptionInfo (ss/select-all base #{100 101})))
        (is (= (disj sel 0 2 4) (ss/selected-ids (ss/deselect-all s1 #{0 2 4}))))
        (is (= sel (ss/selected-ids (ss/deselect-all s1 #{99}))))
        (is (thrown? clojure.lang.ExceptionInfo (ss/deselect-all s1 #{100})))
        (is (= ids (ss/selected-ids (ss/select-all base))))
        (is (= #{} (ss/selected-ids (ss/deselect-all s1))))))))

(deftest subset-solution-views-counts-equality-test
  (let [sol (ss/make-subset-solution #{0 1 2 3 4 5} #{2 4 5})]
    (is (= #{0 1 2 3 4 5} (ss/all-ids sol)))
    (is (= #{2 4 5} (ss/selected-ids sol)))
    (is (= #{0 1 3} (ss/unselected-ids sol)))
    (is (= 3 (ss/num-selected sol)))
    (is (= 3 (ss/num-unselected sol)))
    (is (= 6 (ss/total-ids sol)))
    (let [same (ss/make-subset-solution #{5 4 3 2 1 0} #{5 4 2})]
      (is (= sol same))
      (is (= (hash sol) (hash same)))
      (is (contains? #{sol} same))
      (is (not= sol (ss/make-subset-solution #{0 1 2 3 4 5} #{2 4}))))
    (let [natural (ss/make-subset-solution #{1 2 3 4} #{1 3} {:order :natural})
          reverse (ss/make-subset-solution #{1 2 3 4} #{1 3} {:order :reverse})]
      (is (= natural reverse))
      (is (= (hash natural) (hash reverse)))
      (is (ss/subset-solution= natural reverse))
      (is (contains? #{natural} reverse))
      (is (= :found (get {natural :found} reverse)))
      (is (not= natural (ss/make-subset-solution #{1 2 3 4} #{1} {:order :reverse})))
      (is (not= natural (ss/make-subset-solution #{1 2 3 5} #{1 3} {:order :reverse}))))
    (is (= sol (ss/subset-solution-copy sol)))))

(deftest subset-solution-ordering-test
  (testing "natural ascending order"
    (let [sol (ss/make-subset-solution #{5 1 4 2 3} #{3 1} {:order :natural})]
      (is (= [1 2 3 4 5] (ss/all-seq sol)))
      (is (= [1 3] (ss/selected-seq sol)))
      (is (= [2 4 5] (ss/unselected-seq sol)))
      (let [s2 (ss/select-all sol)]
        (is (= [1 2 3 4 5] (ss/selected-seq s2)))
        (is (= [] (ss/unselected-seq s2))))))
  (testing "reverse order"
    (let [sol (ss/make-subset-solution #{5 1 4 2 3} #{3 1} {:order :reverse})]
      (is (= [5 4 3 2 1] (ss/all-seq sol)))
      (is (= [3 1] (ss/selected-seq sol)))
      (is (= [5 4 2] (ss/unselected-seq sol)))))
  (testing "custom comparator"
    (let [sol (ss/make-subset-solution #{1 2 3} #{2} {:order (fn [a b] (compare b a))})]
      (is (= [3 2 1] (ss/all-seq sol)))
      (is (= [2] (ss/selected-seq sol))))))

(deftest subset-validation-test
  (let [passed (v/subset-validation true v/passed)
        failed-size (v/subset-validation false v/passed)
        failed-constraint (v/subset-validation true v/failed)]
    (is (true? (v/valid-size? passed)))
    (is (= v/passed (v/constraint-validation passed)))
    (is (true? (v/passed? passed)))
    (is (false? (v/passed? failed-size)))
    (is (true? (v/subset-validation-passed? failed-size false)))
    (is (false? (v/subset-validation-passed? failed-size true)))
    (is (false? (v/passed? failed-constraint)))
    (is (false? (v/subset-validation-passed? failed-constraint false)))))

(def fake-data {:ids (set (range 10))})

(defn- sum-ids-objective [minimizing?]
  (obj/objective minimizing?
                  (fn [sol _]
                    (ev/simple-evaluation
                     (double (reduce + 0 (ss/selected-ids sol)))))))

(deftest subset-problem-constructor-data-test
  (let [o (sum-ids-objective false)]
    (is (thrown? clojure.lang.ExceptionInfo (sp/subset-problem fake-data nil 5)))
    (is (thrown? clojure.lang.ExceptionInfo (sp/subset-problem nil o 5)))
    (is (thrown? clojure.lang.ExceptionInfo (sp/subset-problem fake-data o -1)))
    (is (thrown? clojure.lang.ExceptionInfo (sp/subset-problem fake-data o 11)))
    (is (thrown? clojure.lang.ExceptionInfo (sp/subset-problem fake-data o 4 2)))
    (is (some? (sp/subset-problem fake-data o 2 4)))
    (is (some? (sp/subset-problem fake-data o 1 10)))
    (is (some? (sp/subset-problem fake-data o 1)))
    (is (some? (sp/subset-problem fake-data o 10))))
  (let [p (sp/subset-problem fake-data (sum-ids-objective false) 5)]
    (is (thrown? clojure.lang.ExceptionInfo (sp/set-subset-problem-data p nil)))
    (is (some? (sp/set-subset-problem-data p {:ids (set (range 10))})))))

(deftest subset-problem-random-and-empty-test
  (let [p1 (sp/subset-problem fake-data (sum-ids-objective false) 5)
        p2 (sp/subset-problem fake-data (sum-ids-objective false) 2 4)]
    (dotimes [_ 100]
      (let [s1 (pr/problem-random-solution p1)
            s2 (pr/problem-random-solution p2)]
        (is (= (set (range 10)) (ss/all-ids s1)))
        (is (= 5 (ss/num-selected s1)))
        (is (<= 2 (ss/num-selected s2) 4))
        (is (= s1 (ss/subset-solution-copy s1)))))
    (let [empty (sp/create-empty-subset-solution p1)]
      (is (= (set (range 10)) (ss/all-ids empty)))
      (is (= 0 (ss/num-selected empty))))))

(deftest subset-problem-size-bounds-test
  (let [p1 (sp/subset-problem fake-data (sum-ids-objective false) 5)
        p2 (sp/subset-problem fake-data (sum-ids-objective false) 2 4)]
    (is (= 5 (sp/min-subset-size p1)))
    (is (= 2 (sp/min-subset-size p2)))
    (is (= 5 (sp/max-subset-size p1)))
    (is (= 4 (sp/max-subset-size p2)))
    (doseq [p [p1 p2]]
      (is (thrown? clojure.lang.ExceptionInfo (sp/set-min-subset-size p -1)))
      (is (thrown? clojure.lang.ExceptionInfo (sp/set-min-subset-size p 0)))
      (is (thrown? clojure.lang.ExceptionInfo (sp/set-min-subset-size p (inc (sp/max-subset-size p)))))
      (is (= 1 (sp/min-subset-size (sp/set-min-subset-size p 1))))
      (is (= (sp/max-subset-size p)
             (sp/min-subset-size (sp/set-min-subset-size p (sp/max-subset-size p)))))
      (is (thrown? clojure.lang.ExceptionInfo (sp/set-min-subset-size p (inc (sp/max-subset-size p)))))
      (is (thrown? clojure.lang.ExceptionInfo (sp/set-max-subset-size p (dec (sp/min-subset-size p)))))
      (is (thrown? clojure.lang.ExceptionInfo (sp/set-max-subset-size p 11)))
      (is (= (sp/min-subset-size p)
             (sp/max-subset-size (sp/set-max-subset-size p (sp/min-subset-size p)))))
      (is (= 10 (sp/max-subset-size (sp/set-max-subset-size p 10)))))))

(deftest subset-problem-evaluate-test
  (let [scores {0 0.5 1 1.5 2 2.5 3 3.5 4 4.5 5 5.5 6 6.5 7 7.5 8 8.5 9 9.5}]
    (testing "problem 1 objective sum of selected IDs, no constraints"
      (let [p1 (sp/subset-problem fake-data (sum-ids-objective false) 5)]
        (dotimes [_ 20]
          (let [sol (pr/problem-random-solution p1)
                expected (reduce + 0 (ss/selected-ids sol))]
            (is (= (double expected) (ev/value (pr/problem-evaluate p1 sol))))))))
    (testing "problem 2 objective sum of scores and penalizing constraint"
      (let [spread (fn [s]
                     (let [sel (ss/selected-ids s)]
                       (- (apply max (map scores sel))
                          (apply min (map scores sel)))))
            objective (obj/objective false (fn [sol _]
                                             (ev/simple-evaluation
                                              (reduce + 0.0 (map scores (ss/selected-ids sol))))))
            constraint (c/penalizing-constraint
                        (fn [sol _]
                          (let [sp (spread sol)]
                            (if (<= sp 3.0) 0 (- sp 3.0)))))
            p2 (sp/subset-problem fake-data objective 5)
            p2c (sp/add-penalizing-constraint p2 constraint)
            sol (ss/select-all (sp/create-empty-subset-solution p2c) [0 1 2 3 4])
            base (reduce + 0.0 (map scores (ss/selected-ids sol)))
            penalty (if (<= (spread sol) 3.0) 0 (- (spread sol) 3.0))]
        (is (= (- base penalty) (ev/value (pr/problem-evaluate p2c sol))))))
    (testing "constraint satisfaction and violation via original-like fake constraint"
      (let [objective (obj/objective false (fn [sol _]
                                             (ev/simple-evaluation
                                              (double (reduce + 0 (ss/selected-ids sol))))))
            ;; penalize when ID 6 selected, penalty = count of missing allowed pattern
            pc (c/penalizing-constraint (fn [sol _]
                                          (if (contains? (ss/selected-ids sol) 6) 1.0 0.0)))
            p (sp/subset-problem fake-data objective 5)
            sol1 (ss/make-subset-solution (set (range 10)) #{0 1 3 7 9})
            sol2 (ss/make-subset-solution (set (range 10)) #{0 1 3 6 9})]
        (is (= 20.0 (ev/value (pr/problem-evaluate p sol1))))
        (let [p (sp/add-penalizing-constraint p pc)]
          (is (= 20.0 (ev/value (pr/problem-evaluate p sol1))))
          (is (= 18.0 (ev/value (pr/problem-evaluate p sol2)))))))))

(deftest subset-problem-validate-test
  (let [o (sum-ids-objective false)
        p2 (sp/subset-problem fake-data o 2 4)
        empty (sp/create-empty-subset-solution p2)]
    (let [s1 (ss/select-all empty (util/random-subset (ss/unselected-ids empty) 1))]
      (is (instance? wanderlust.validation.SubsetValidation (pr/problem-validate p2 s1)))
      (is (false? (v/passed? (pr/problem-validate p2 s1)))))
    (let [s2 (ss/select-all empty (util/random-subset (ss/unselected-ids empty) 5))]
      (is (false? (v/passed? (pr/problem-validate p2 s2)))))
    (let [s3 (ss/select-all empty (util/random-subset (ss/unselected-ids empty) 3))]
      (is (true? (v/passed? (pr/problem-validate p2 s3)))))
    (testing "delta validation with incompatible move throws"
      (let [p1 (sp/subset-problem fake-data o 5)
            sol (pr/problem-random-solution p1)
            cur-val (pr/problem-validate p1 sol)
            bad-move (reify p/IMove (apply-move [_ s] s))]
        (is (thrown? clojure.lang.ExceptionInfo
                     (pr/validate-move p1 bad-move sol cur-val)))))
    (testing "subset delta validation respects size and constraints"
      (let [p1 (sp/subset-problem fake-data o 5)
            sol (pr/problem-random-solution p1)
            cur-val (pr/problem-validate p1 sol)
            unselected (first (ss/unselected-seq sol))
            selected (first (ss/selected-seq sol))]
        (is (true? (v/passed? (pr/validate-move p1 (sm/swap-move unselected selected) sol cur-val))))
        (is (false? (v/passed? (pr/validate-move p1 (sm/addition-move unselected) sol cur-val))))
        (is (false? (v/passed? (pr/validate-move p1 (sm/deletion-move selected) sol cur-val))))))))

(deftest subset-problem-id-normalization-test
  (testing "problem-ids accepts sequences and deduplicates"
    (is (= #{1 2 3} (sp/problem-ids [1 2 3])))
    (is (= #{1 2} (sp/problem-ids {:ids [1 1 2]})))
    (is (nil? (sp/problem-ids {:other 1}))))
  (testing "sequence data works directly and duplicate IDs cannot inflate capacity"
    (let [o (sum-ids-objective false)]
      (is (thrown? clojure.lang.ExceptionInfo (sp/subset-problem [1 1 2] o 3)))
      (let [p (sp/subset-problem [1 1 2] o 2)]
        (dotimes [_ 100]
          (let [sol (pr/problem-random-solution p)]
            (is (= 2 (ss/num-selected sol)))
            (is (true? (v/passed? (pr/problem-validate p sol))))))
        (is (= #{1 2} (ss/all-ids (sp/create-empty-subset-solution p)))))
      (let [p (sp/subset-problem [1 2 3] o 2)]
        (dotimes [_ 100]
          (let [sol (pr/problem-random-solution p)]
            (is (= 2 (ss/num-selected sol)))
            (is (true? (v/passed? (pr/problem-validate p sol))))))))))

(deftest subset-problem-sorted-ids-test
  (let [p (sp/subset-problem fake-data (sum-ids-objective false) 5 5 {:order :natural})
        sol (pr/problem-random-solution p)]
    (let [all (ss/all-seq sol)
          sel (ss/selected-seq sol)
          unsel (ss/unselected-seq sol)]
      (is (apply < all))
      (is (apply < sel))
      (is (apply < unsel)))
    (let [empty (sp/create-empty-subset-solution p)
          all (ss/all-seq empty)]
      (is (apply < all)))
    (let [full (ss/select-all (sp/create-empty-subset-solution p))
          all (ss/all-seq full)
          sel (ss/selected-seq full)]
      (is (apply < all))
      (is (apply < sel)))))
