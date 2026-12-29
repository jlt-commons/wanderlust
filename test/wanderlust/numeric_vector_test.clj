(ns wanderlust.numeric-vector-test
  "Parity, type-preservation, and fallback tests for native vector range moves."
  (:require [clojure.test :refer [deftest is testing]]
            [wanderlust.numeric-vector :as nv]))

(defn- expected-reverse [v i j]
  (vec (concat (subvec v 0 i)
               (reverse (subvec v i (inc j)))
               (subvec v (inc j)))))

(defn- expected-circular [v i j]
  (if (<= i j)
    (expected-reverse v i j)
    (let [n (count v)
          positions (vec (concat (range i n) (range 0 (inc j))))
          values (mapv #(nth v %) (reverse positions))]
      (reduce (fn [acc [pos val]] (assoc acc pos val))
              v
              (map vector positions values)))))

(defn- expected-insert [v from to]
  (let [elem (nth v from)]
    (if (< from to)
      (vec (concat (subvec v 0 from)
                   (subvec v (inc from) (inc to))
                   [elem]
                   (subvec v (inc to))))
      (vec (concat (subvec v 0 to)
                   [elem]
                   (subvec v to from)
                   (subvec v (inc from)))))))

(deftest native-reverse-range-parity-test
  (testing "long vectors across native and fallback thresholds"
    (doseq [n [10 64 100 128 300]
            frac [0.25 0.5 0.75 1.0]]
      (let [v (vec (range n))
            len (max 2 (long (* n frac)))
            i (min (quot n 5) (- n len))
            j (dec (+ i len))
            got (nv/reverse-range v i j)]
        (is (= (expected-reverse v i j) got))
        (is (vector? got))
        (is (every? int? got)))))
  (testing "double vectors preserve double elements"
    (doseq [n [64 128]]
      (let [v (mapv double (range n))
            got (nv/reverse-range v 0 (dec n))]
        (is (= (expected-reverse v 0 (dec n)) got))
        (is (every? double? got)))))
  (testing "subvectors and non-vector sequences"
    (let [sv (subvec (vec (range 100)) 5 95)]
      (is (= (expected-reverse sv 0 89) (nv/reverse-range sv 0 89))))
    (let [xs (apply list (range 100))]
      (is (= (expected-reverse (vec xs) 0 99) (nv/reverse-range xs 0 99)))))
  (testing "non-numeric, mixed, and BigInt vectors take the fallback"
    (let [strings (mapv #(str "v" %) (range 80))]
      (is (= (expected-reverse strings 0 79) (nv/reverse-range strings 0 79))))
    (let [mixed (vec (concat [1 2.0] (range 2 80)))]
      (is (= (expected-reverse mixed 0 (dec (count mixed)))
             (nv/reverse-range mixed 0 (dec (count mixed))))))
    (let [big (inc Long/MAX_VALUE)
          v (vec (concat [big 2] (range 3 80)))
          got (nv/reverse-range v 0 (dec (count v)))]
      (is (= (expected-reverse v 0 (dec (count v))) got))
      (is (= big (last got))))))

(deftest native-reverse-circular-parity-test
  (doseq [v [(vec (range 128))
             (mapv double (range 128))]]
    (testing "full and half wrapping ranges"
      (is (= (expected-circular v 64 63) (nv/reverse-circular v 64 63)))
      (is (= (expected-circular v 96 31) (nv/reverse-circular v 96 31))))
    (testing "non-wrapping ranges use the range kernel"
      (is (= (expected-circular v 10 90) (nv/reverse-circular v 10 90)))))
  (testing "small and fallback inputs"
    (let [kw (vec (take 100 (cycle [:a :b :c])))]
      (is (= (expected-circular kw 70 30) (nv/reverse-circular kw 70 30))))
    (is (= (expected-circular [:a :b :c :d :e] 4 1)
           (nv/reverse-circular [:a :b :c :d :e] 4 1)))))

(def ^:private fixnum-min (- (bit-shift-left 1 60)))
(def ^:private fixnum-max (dec (bit-shift-left 1 60)))

(deftest long-fixnum-range-guard-test
  (let [base (vec (range 100))
        outside [Long/MAX_VALUE Long/MIN_VALUE (inc fixnum-max) (dec fixnum-min)]
        boundary [fixnum-max fixnum-min]]
    (testing "outside the borrowed-fixnum range fall back for every operation"
      (doseq [x outside
              pos [0 50 99]]
        (let [v (assoc base pos x)]
          (is (= (expected-reverse v 0 99) (nv/reverse-range v 0 99)))
          (is (= (expected-reverse v 0 50) (nv/reverse-range v 0 50)))
          (is (= (expected-circular v 60 10) (nv/reverse-circular v 60 10)))
          (is (= (expected-insert v 0 99) (nv/insert v 0 99)))
          (is (= (expected-insert v 99 0) (nv/insert v 99 0)))
          (is (= (expected-insert v 0 50) (nv/insert v 0 50)))
          (is (= x (nth (nv/reverse-range v 0 99) (- 99 pos)))))))
    (testing "fixnum boundary values work on the native path"
      (doseq [x boundary]
        (let [v (assoc base 50 x)]
          (is (= (expected-reverse v 0 99) (nv/reverse-range v 0 99)))
          (is (= (expected-circular v 60 10) (nv/reverse-circular v 60 10)))
          (is (= (expected-insert v 0 99) (nv/insert v 0 99))))))))

(deftest native-insert-parity-test
  (doseq [v [(vec (range 128))
             (mapv double (range 128))]]
    (testing "large forward, backward, and near-full shifts"
      (is (= (expected-insert v 0 127) (nv/insert v 0 127)))
      (is (= (expected-insert v 127 0) (nv/insert v 127 0)))
      (is (= (expected-insert v 5 120) (nv/insert v 5 120)))
      (is (= (expected-insert v 120 5) (nv/insert v 120 5))))
    (testing "small shifts and no-op insertion"
      (is (= (expected-insert v 10 20) (nv/insert v 10 20)))
      (is (= v (nv/insert v 10 10)))))
  (testing "keyword vectors and subvectors"
    (let [kw (vec (take 100 (cycle [:a :b :c :d])))]
      (is (= (expected-insert kw 0 99) (nv/insert kw 0 99))))
    (let [sv (subvec (vec (range 100)) 5 95)]
      (is (= (expected-insert sv 0 89) (nv/insert sv 0 89))))))
