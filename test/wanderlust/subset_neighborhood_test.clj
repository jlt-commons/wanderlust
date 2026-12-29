(ns wanderlust.subset-neighborhood-test
  "Port of the single and advanced subset neighbourhood tests
   (SingleAddition/Deletion/Swap/Perturbation, Multi*, DisjointMulti*)."
  (:require [clojure.test :refer [deftest is testing]]
            [wanderlust.subset.solution :as ss]
            [wanderlust.subset.moves :as sm]
            [wanderlust.subset.neighborhood :as sn]
            [wanderlust.protocols :as p]))

(def n 20)
(def ids (set (range n)))
(defn sol-of [selected] (ss/make-subset-solution ids selected))
(defn choose [n k]
  (if (or (< k 0) (> k n)) 0
      (loop [i 0 acc 1]
        (if (< i k) (recur (inc i) (quot (* acc (- n i)) (inc i))) acc))))

(deftest single-addition-neighbourhood-test
  (is (thrown? clojure.lang.ExceptionInfo (sn/single-addition-neighbourhood -1)))
  (is (thrown? clojure.lang.ExceptionInfo (sn/single-addition-neighbourhood 0)))
  (is (some? (sn/single-addition-neighbourhood 10)))
  (let [unlimited (sn/single-addition-neighbourhood)
        limited (sn/single-addition-neighbourhood 5)
        empty-sol (sol-of #{})]
    (is (some? (p/random-move limited empty-sol)))
    (is (instance? wanderlust.subset.moves.AdditionMove (p/random-move limited empty-sol)))
    (let [full (sol-of ids)]
      (is (nil? (p/random-move limited full)))
      (is (nil? (p/random-move unlimited full))))
    (let [s5 (sol-of (set (range 5)))]
      (is (nil? (p/random-move limited s5)))
      (is (some? (p/random-move unlimited s5))))
    (testing "all moves counts and fixed IDs"
      (is (= n (count (p/all-moves limited empty-sol))))
      (is (= n (p/num-moves limited empty-sol)))
      (is (= 0 (count (p/all-moves limited (sol-of (set (range 5)))))))
      (let [fixed (set (range 0 n 2))
            nb (sn/single-addition-neighbourhood n fixed)
            s (sol-of (set (range 0 n 3)))]
        (is (every? (fn [m] (every? #(not (contains? fixed %)) (sm/added-ids m)))
                    (p/all-moves nb s)))
        (dotimes [_ 30]
          (when-let [m (p/random-move nb s)]
            (is (every? #(not (contains? fixed %)) (sm/added-ids m)))))
        (let [all-fixed (sn/single-addition-neighbourhood n ids)]
          (is (nil? (p/random-move all-fixed s)))
          (is (empty? (p/all-moves all-fixed s))))))
    (testing "generate/apply/undo/reapply 5 moves within size limit"
      (loop [s empty-sol i 0]
        (if (= i 5)
          (do (is (nil? (p/random-move limited s)))
              (is (empty? (p/all-moves limited s))))
          (let [m (p/random-move limited s)
                s' (p/apply-move m s)
                s'' (p/apply-move (sm/undo-move m) s')]
            (is (= s s''))
            (is (<= (ss/num-selected s') 5))
            (recur s' (inc i))))))))

(deftest single-deletion-neighbourhood-test
  (is (thrown? clojure.lang.ExceptionInfo (sn/single-deletion-neighbourhood -1)))
  (let [unlimited (sn/single-deletion-neighbourhood)
        limited (sn/single-deletion-neighbourhood 15)
        full (sol-of ids)
        empty-sol (sol-of #{})]
    (is (some? (p/random-move limited full)))
    (is (instance? wanderlust.subset.moves.DeletionMove (p/random-move limited full)))
    (is (nil? (p/random-move limited empty-sol)))
    (is (nil? (p/random-move unlimited empty-sol)))
    (let [s15 (sol-of (set (range 15)))]
      (is (nil? (p/random-move limited s15)))
      (is (some? (p/random-move unlimited s15))))
    (is (= n (count (p/all-moves limited full))))
    (is (= 0 (count (p/all-moves limited (sol-of (set (range 15)))))))
    (let [fixed (set (range 0 n 2))
          nb (sn/single-deletion-neighbourhood 0 fixed)
          s (sol-of (set (range 0 n 3)))]
      (is (every? (fn [m] (every? #(not (contains? fixed %)) (sm/deleted-ids m)))
                  (p/all-moves nb s)))
      (dotimes [_ 30]
        (when-let [m (p/random-move nb s)]
          (is (every? #(not (contains? fixed %)) (sm/deleted-ids m)))))
      (let [all-fixed (sn/single-deletion-neighbourhood 0 ids)]
        (is (nil? (p/random-move all-fixed s)))
        (is (empty? (p/all-moves all-fixed s)))))))

(deftest single-swap-neighbourhood-test
  (let [nb (sn/single-swap-neighbourhood)
        s (sol-of (set (range 6)))
        moves (p/all-moves nb s)]
    (is (= 84 (p/num-moves nb s)))
    (is (= 84 (count moves)))
    (is (every? #(= 1 (sm/num-added %) (sm/num-deleted %)) moves))
    (is (= 84 (p/num-moves nb s)))
    (is (nil? (p/random-move nb (sol-of #{}))))
    (is (nil? (p/random-move nb (sol-of ids))))
    (dotimes [_ 30]
      (let [m (p/random-move nb s)]
        (is (some? m))
        (is (= 6 (ss/num-selected (p/apply-move m s))))))
    (let [fixed (set (range 0 n 2))
          nb (sn/single-swap-neighbourhood fixed)
          s (sol-of (set (range 0 n 3)))]
      (is (every? (fn [m] (and (every? #(not (contains? fixed %)) (sm/added-ids m))
                               (every? #(not (contains? fixed %)) (sm/deleted-ids m))))
                  (p/all-moves nb s)))
      (is (empty? (p/all-moves (sn/single-swap-neighbourhood ids) s))))))

(deftest single-perturbation-neighbourhood-test
  (is (thrown? clojure.lang.ExceptionInfo (sn/single-perturbation-neighbourhood -1 5)))
  (is (thrown? clojure.lang.ExceptionInfo (sn/single-perturbation-neighbourhood 0 0)))
  (is (thrown? clojure.lang.ExceptionInfo (sn/single-perturbation-neighbourhood 5 4)))
  (let [nb (sn/single-perturbation-neighbourhood 2 4)]
    (doseq [size [2 3 4]]
      (let [s (sol-of (set (range size)))
            u (- n size)
            adds (if (< size 4) u 0)
            rems (if (> size 2) size 0)
            swaps (* size u)
            expected (+ adds rems swaps)]
        (is (= expected (p/num-moves nb s) (count (p/all-moves nb s))))
        (is (every? #(<= 2 (ss/num-selected (p/apply-move % s)) 4) (p/all-moves nb s)))
        (dotimes [_ 10]
          (let [m (p/random-move nb s)]
            (when (some? m)
              (is (<= 2 (ss/num-selected (p/apply-move m s)) 4)))))))
    (testing "fixed IDs"
      (let [fixed (range 0 n 2)
            nbf (sn/single-perturbation-neighbourhood 2 4 fixed)
            s (sol-of (set (range 3)))]
        (is (every? (fn [m] (and (every? #(not (contains? (set fixed) %)) (sm/added-ids m))
                                 (every? #(not (contains? (set fixed) %)) (sm/deleted-ids m))))
                    (p/all-moves nbf s)))))
    (testing "no moves possible when fixed all"
      (let [nbf (sn/single-perturbation-neighbourhood 0 n ids)
            s (sol-of (set (range 3)))]
        (is (nil? (p/random-move nbf s)))
        (is (empty? (p/all-moves nbf s)))))))

(deftest multi-addition-neighbourhood-test
  (is (thrown? clojure.lang.ExceptionInfo (sn/multi-addition-neighbourhood 0)))
  (is (thrown? clojure.lang.ExceptionInfo (sn/multi-addition-neighbourhood 1 0)))
  (let [nb (sn/multi-addition-neighbourhood 2 15)
        empty-sol (sol-of #{})]
    (is (= (+ (choose n 1) (choose n 2)) (p/num-moves nb empty-sol) (count (p/all-moves nb empty-sol))))
    (is (every? (fn [m] (and (>= (sm/num-added m) 1) (<= (sm/num-added m) 2)
                             (= 0 (sm/num-deleted m))))
                (p/all-moves nb empty-sol)))
    (is (= 0 (p/num-moves nb (sol-of (set (range 15))))))
    (is (= 6 (p/num-moves nb (sol-of (set (range 14))))))
    (dotimes [_ 20]
      (let [m (p/random-move nb empty-sol)]
        (is (some? m))
        (is (<= 1 (sm/num-added m) 2))))
    (let [fixed (set (range 0 n 2))
          nbf (sn/multi-addition-neighbourhood 2 15 fixed)
          s (sol-of #{1})]
      (is (every? (fn [m] (every? #(not (contains? fixed %)) (sm/added-ids m)))
                  (p/all-moves nbf s))))))

(deftest multi-deletion-neighbourhood-test
  (is (thrown? clojure.lang.ExceptionInfo (sn/multi-deletion-neighbourhood 0)))
  (is (thrown? clojure.lang.ExceptionInfo (sn/multi-deletion-neighbourhood 1 -1)))
  (let [nb (sn/multi-deletion-neighbourhood 2 2)
        s5 (sol-of (set (range 5)))]
    (is (= (+ (choose 5 1) (choose 5 2)) (p/num-moves nb s5) (count (p/all-moves nb s5))))
    (is (every? (fn [m] (and (>= (sm/num-deleted m) 1) (<= (sm/num-deleted m) 2)
                             (= 0 (sm/num-added m))))
                (p/all-moves nb s5)))
    (is (= 0 (p/num-moves nb (sol-of (set (range 2))))))
    (is (= 3 (p/num-moves nb (sol-of (set (range 3))))))
    (dotimes [_ 20]
      (let [m (p/random-move nb s5)]
        (is (<= 1 (sm/num-deleted m) 2))))
    (let [fixed (set (range 0 n 2))
          nbf (sn/multi-deletion-neighbourhood 2 0 fixed)
          s (sol-of (set (range 0 n 3)))]
      (is (every? (fn [m] (every? #(not (contains? fixed %)) (sm/deleted-ids m)))
                  (p/all-moves nbf s))))))

(deftest multi-swap-neighbourhood-test
  (is (thrown? clojure.lang.ExceptionInfo (sn/multi-swap-neighbourhood 0)))
  (let [nb (sn/multi-swap-neighbourhood 2)
        s3 (sol-of (set (range 3)))
        u (- n 3)
        expected (+ (* 3 u) (* (choose 3 2) (choose u 2)))]
    (is (= expected (p/num-moves nb s3) (count (p/all-moves nb s3))))
    (is (every? (fn [m] (= (sm/num-added m) (sm/num-deleted m))) (p/all-moves nb s3)))
    (is (nil? (p/random-move nb (sol-of #{}))))
    (is (nil? (p/random-move nb (sol-of ids))))
    (dotimes [_ 20]
      (let [m (p/random-move nb s3)]
        (is (some? m))
        (is (= (sm/num-added m) (sm/num-deleted m)))))
    (let [fixed (set (range 0 n 2))
          nbf (sn/multi-swap-neighbourhood 2 fixed)
          s (sol-of (set (range 1 n 3)))]
      (is (every? (fn [m] (and (every? #(not (contains? fixed %)) (sm/added-ids m))
                               (every? #(not (contains? fixed %)) (sm/deleted-ids m))))
                  (p/all-moves nbf s))))))

(deftest disjoint-multi-addition-neighbourhood-test
  (is (thrown? clojure.lang.ExceptionInfo (sn/disjoint-multi-addition-neighbourhood 0)))
  (is (thrown? clojure.lang.ExceptionInfo (sn/disjoint-multi-addition-neighbourhood 1 0)))
  (let [nb (sn/disjoint-multi-addition-neighbourhood 3 15)
        empty-sol (sol-of #{})]
    (is (= (choose n 3) (p/num-moves nb empty-sol) (count (p/all-moves nb empty-sol))))
    (is (every? #(= 3 (sm/num-added %)) (p/all-moves nb empty-sol)))
    (is (= 0 (p/num-moves nb (sol-of (set (range 15))))))
    (is (= 6 (p/num-moves nb (sol-of (set (range 14))))))
    (is (every? #(= 1 (sm/num-added %)) (p/all-moves nb (sol-of (set (range 14))))))
    (dotimes [_ 20]
      (let [m (p/random-move nb empty-sol)]
        (is (some? m))
        (is (<= 1 (sm/num-added m) 3))))
    (let [fixed (set (range 0 n 2))
          nbf (sn/disjoint-multi-addition-neighbourhood 2 15 fixed)
          s (sol-of #{1})]
      (is (every? (fn [m] (every? #(not (contains? fixed %)) (sm/added-ids m)))
                  (p/all-moves nbf s))))))

(deftest disjoint-multi-deletion-neighbourhood-test
  (is (thrown? clojure.lang.ExceptionInfo (sn/disjoint-multi-deletion-neighbourhood 0)))
  (is (thrown? clojure.lang.ExceptionInfo (sn/disjoint-multi-deletion-neighbourhood 1 -1)))
  (let [nb (sn/disjoint-multi-deletion-neighbourhood 3 2)
        s5 (sol-of (set (range 5)))]
    (is (= (choose 5 3) (p/num-moves nb s5) (count (p/all-moves nb s5))))
    (is (every? #(= 3 (sm/num-deleted %)) (p/all-moves nb s5)))
    (is (= 0 (p/num-moves nb (sol-of (set (range 2))))))
    (is (= 3 (p/num-moves nb (sol-of (set (range 3))))))
    (dotimes [_ 20]
      (let [m (p/random-move nb s5)]
        (is (some? m))
        (is (<= 1 (sm/num-deleted m) 3))))
    (let [fixed (set (range 0 n 2))
          nbf (sn/disjoint-multi-deletion-neighbourhood 2 0 fixed)
          s (sol-of (set (range 0 n 3)))]
      (is (every? (fn [m] (every? #(not (contains? fixed %)) (sm/deleted-ids m)))
                  (p/all-moves nbf s))))))

(deftest disjoint-multi-swap-neighbourhood-test
  (is (thrown? clojure.lang.ExceptionInfo (sn/disjoint-multi-swap-neighbourhood 0)))
  (let [nb (sn/disjoint-multi-swap-neighbourhood 2)
        s3 (sol-of (set (range 3)))
        u (- n 3)]
    (is (= (* (choose 3 2) (choose u 2)) (p/num-moves nb s3) (count (p/all-moves nb s3))))
    (is (every? (fn [m] (and (= 2 (sm/num-added m)) (= 2 (sm/num-deleted m))))
                (p/all-moves nb s3)))
    (is (nil? (p/random-move nb (sol-of #{}))))
    (is (nil? (p/random-move nb (sol-of ids))))
    (dotimes [_ 20]
      (let [m (p/random-move nb s3)]
        (is (some? m))
        (is (= 2 (sm/num-added m) (sm/num-deleted m)))))
    (let [fixed (set (range 0 n 2))
          nbf (sn/disjoint-multi-swap-neighbourhood 2 fixed)
          s (sol-of (set (range 1 8)))]
      (is (every? (fn [m] (and (every? #(not (contains? fixed %)) (sm/added-ids m))
                               (every? #(not (contains? fixed %)) (sm/deleted-ids m))))
                  (p/all-moves nbf s))))))
