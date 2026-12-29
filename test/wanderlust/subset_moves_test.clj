(ns wanderlust.subset-moves-test
  "Port of AdditionMoveTest, DeletionMoveTest, SwapMoveTest, and
   GeneralSubsetMoveTest."
  (:require [clojure.test :refer [deftest is testing]]
            [wanderlust.subset.solution :as ss]
            [wanderlust.subset.moves :as sm]
            [wanderlust.protocols :as p]))

(def ids (set (range 100)))

(deftest addition-move-test
  (let [m (sm/addition-move 42)]
    (is (= #{42} (sm/added-ids m)))
    (is (= #{} (sm/deleted-ids m)))
    (is (= 1 (sm/num-added m)))
    (is (= 0 (sm/num-deleted m)))
    (is (= 42 (:add m))))
  (testing "apply and undo"
    (let [sol (ss/make-subset-solution ids #{1 2 3})
          m (sm/addition-move 5)
          s' (p/apply-move m sol)]
      (is (= #{1 2 3 5} (ss/selected-ids s')))
      (is (= #{1 2 3} (ss/selected-ids sol)))
      (let [s'' (p/apply-move (sm/undo-move m) s')]
        (is (= sol s''))))
    (let [sol (ss/make-subset-solution ids #{1 2 3})]
      (is (thrown? clojure.lang.ExceptionInfo (p/apply-move (sm/addition-move 1) sol)))
      (is (thrown? clojure.lang.ExceptionInfo (p/apply-move (sm/addition-move 123) sol)))))
  (testing "equality"
    (is (= (sm/addition-move 123) (sm/addition-move 123)))
    (is (= (hash (sm/addition-move 123)) (hash (sm/addition-move 123))))
    (is (not= (sm/addition-move 123) (sm/addition-move 456)))))

(deftest deletion-move-test
  (let [m (sm/deletion-move 7)]
    (is (= #{} (sm/added-ids m)))
    (is (= #{7} (sm/deleted-ids m)))
    (is (= 0 (sm/num-added m)))
    (is (= 1 (sm/num-deleted m)))
    (is (= 7 (:delete m))))
  (testing "apply and undo"
    (let [sol (ss/make-subset-solution ids #{1 2 3})
          m (sm/deletion-move 2)
          s' (p/apply-move m sol)]
      (is (= #{1 3} (ss/selected-ids s')))
      (is (= #{1 2 3} (ss/selected-ids sol)))
      (is (= sol (p/apply-move (sm/undo-move m) s'))))
    (let [sol (ss/make-subset-solution ids #{1 2 3})]
      (is (thrown? clojure.lang.ExceptionInfo (p/apply-move (sm/deletion-move 5) sol)))
      (is (thrown? clojure.lang.ExceptionInfo (p/apply-move (sm/deletion-move 123) sol)))))
  (testing "equality"
    (is (= (sm/deletion-move 123) (sm/deletion-move 123)))
    (is (= (hash (sm/deletion-move 123)) (hash (sm/deletion-move 123))))
    (is (not= (sm/deletion-move 123) (sm/deletion-move 456)))))

(deftest swap-move-test
  (testing "constructor rejects equal add/delete"
    (is (thrown? clojure.lang.ExceptionInfo (sm/swap-move 3 3))))
  (let [m (sm/swap-move 5 2)]
    (is (= #{5} (sm/added-ids m)))
    (is (= #{2} (sm/deleted-ids m)))
    (is (= 1 (sm/num-added m)))
    (is (= 1 (sm/num-deleted m)))
    (is (= 5 (:add m)))
    (is (= 2 (:delete m))))
  (testing "apply and undo"
    (let [sol (ss/make-subset-solution ids #{1 2 3})
          m (sm/swap-move 5 2)
          s' (p/apply-move m sol)]
      (is (= #{1 3 5} (ss/selected-ids s')))
      (is (= #{1 2 3} (ss/selected-ids sol)))
      (is (= sol (p/apply-move (sm/undo-move m) s'))))
    (let [sol (ss/make-subset-solution ids #{1 2 3})]
      (is (thrown? clojure.lang.ExceptionInfo (p/apply-move (sm/swap-move 1 2) sol)))
      (is (thrown? clojure.lang.ExceptionInfo (p/apply-move (sm/swap-move 5 6) sol)))
      (is (thrown? clojure.lang.ExceptionInfo (p/apply-move (sm/swap-move 123 4) sol)))
      (is (thrown? clojure.lang.ExceptionInfo (p/apply-move (sm/swap-move 4 123) sol)))))
  (testing "equality"
    (is (= (sm/swap-move 1 2) (sm/swap-move 1 2)))
    (is (= (hash (sm/swap-move 1 2)) (hash (sm/swap-move 1 2))))
    (is (not= (sm/swap-move 1 2) (sm/swap-move 3 4)))
    (is (not= (sm/swap-move 1 2) (sm/swap-move 1 4)))
    (is (not= (sm/swap-move 1 2) (sm/swap-move 3 2)))))

(deftest general-subset-move-test
  (let [m (sm/general-subset-move #{1 2 3} #{4 5 6})]
    (is (= #{1 2 3} (sm/added-ids m)))
    (is (= #{4 5 6} (sm/deleted-ids m)))
    (is (= 3 (sm/num-added m)))
    (is (= 3 (sm/num-deleted m))))
  (let [m (sm/general-subset-move nil #{4})]
    (is (= #{} (sm/added-ids m)))
    (is (= #{4} (sm/deleted-ids m))))
  (let [m (sm/general-subset-move #{4} nil)]
    (is (= #{4} (sm/added-ids m)))
    (is (= #{} (sm/deleted-ids m))))
  (testing "apply and undo"
    (let [sol (ss/make-subset-solution ids #{0 1 2 3})
          m (sm/general-subset-move #{4 5} #{1 2})
          s' (p/apply-move m sol)]
      (is (= #{0 3 4 5} (ss/selected-ids s')))
      (is (= #{0 1 2 3} (ss/selected-ids sol)))
      (is (= sol (p/apply-move (sm/undo-move m) s'))))
    (let [sol (ss/make-subset-solution ids #{1 2 3})]
      (is (thrown? clojure.lang.ExceptionInfo (p/apply-move (sm/general-subset-move #{1} #{2}) sol)))
      (is (thrown? clojure.lang.ExceptionInfo (p/apply-move (sm/general-subset-move #{5} #{6}) sol)))
      (is (thrown? clojure.lang.ExceptionInfo (p/apply-move (sm/general-subset-move #{123} #{}) sol)))))
  (testing "equality by sets, and cross-type effect equality"
    (let [m1 (sm/general-subset-move #{1 2 3} #{4 5 6})
          m2 (sm/general-subset-move #{1 2 3} #{4 5 6})
          m3 (sm/general-subset-move #{4 5 6} #{1 2 3})]
      (is (= m1 m2))
      (is (= (hash m1) (hash m2)))
      (is (not= m1 m3))
      (is (not= m1 nil))
      (is (not= m1 "Trudy"))
      (is (sm/same-subset-effect? (sm/general-subset-move #{6} #{}) (sm/addition-move 6)))
      (is (sm/same-subset-effect? (sm/general-subset-move #{} #{2}) (sm/deletion-move 2)))
      (is (sm/same-subset-effect? (sm/general-subset-move #{6} #{2}) (sm/swap-move 6 2))))))
