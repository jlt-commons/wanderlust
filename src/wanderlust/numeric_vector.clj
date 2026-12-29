(ns wanderlust.numeric-vector
  "Range moves on vector solutions: native array kernels for dense numeric
   vectors, with persistent-vector fallbacks for all other values."
  (:require [jolt.native :refer [defnative native]])
  (:import [clojure.lang IEditableCollection]))

;; ---------------------------------------------------------------------------
;; Native array kernels
;; ---------------------------------------------------------------------------

(defnative ^:private reverse-range-array! [a i j]
  (loop [lo i hi j]
    (if (< lo hi)
      (let [tmp (aget a lo)]
        (aset a lo (aget a hi))
        (aset a hi tmp)
        (recur (inc lo) (dec hi)))
      nil)))

(defnative ^:private next-index [i n]
  (if (== (inc i) n) 0 (inc i)))

(defnative ^:private prev-index [i n]
  (if (zero? i) (dec n) (dec i)))

(defnative ^:private reverse-circular-array! [a i j]
  (loop [k 0 lo i hi j]
    (if (< k (quot (+ (- (alength a) i) (inc j)) 2))
      (let [tmp (aget a lo)]
        (aset a lo (aget a hi))
        (aset a hi tmp)
        (recur (inc k) (next-index lo (alength a)) (prev-index hi (alength a))))
      nil)))

(defnative ^:private shift-left! [a from to]
  (let [elem (aget a from)]
    (loop [k from]
      (if (< k to)
        (do (aset a k (aget a (inc k))) (recur (inc k)))
        (do (aset a to elem) nil)))))

(defnative ^:private shift-right! [a from to]
  (let [elem (aget a from)]
    (loop [k from]
      (if (> k to)
        (do (aset a k (aget a (dec k))) (recur (dec k)))
        (do (aset a to elem) nil)))))

(defnative ^:private insert-array! [a from to]
  (if (< from to)
    (shift-left! a from to)
    (if (> from to)
      (shift-right! a from to)
      nil)))

;; ---------------------------------------------------------------------------
;; Native region call sites
;; ---------------------------------------------------------------------------

(defn- reverse-range-longs [^longs a i j]
  (native [^longs a ^long i ^long j] (reverse-range-array! a i j)))

(defn- reverse-range-doubles [^doubles a i j]
  (native [^doubles a ^long i ^long j] (reverse-range-array! a i j)))

(defn- reverse-circular-longs [^longs a i j]
  (native [^longs a ^long i ^long j] (reverse-circular-array! a i j)))

(defn- reverse-circular-doubles [^doubles a i j]
  (native [^doubles a ^long i ^long j] (reverse-circular-array! a i j)))

(defn- insert-longs [^longs a from to]
  (native [^longs a ^long from ^long to] (insert-array! a from to)))

(defn- insert-doubles [^doubles a from to]
  (native [^doubles a ^long from ^long to] (insert-array! a from to)))

(defn- run-reverse-range! [kind a i j]
  (if (= kind :long) (reverse-range-longs a i j) (reverse-range-doubles a i j)))

(defn- run-reverse-circular! [kind a i j]
  (if (= kind :long) (reverse-circular-longs a i j) (reverse-circular-doubles a i j)))

(defn- run-insert! [kind a from to]
  (if (= kind :long) (insert-longs a from to) (insert-doubles a from to)))

(def ^:private native-ready?
  (try
    (reverse-range-longs (long-array 0) 0 0)
    true
    (catch UnsupportedOperationException _ false)))

;; ---------------------------------------------------------------------------
;; Persistent-vector fallbacks
;; ---------------------------------------------------------------------------

(defn- as-vector [v]
  (if (vector? v) v (vec v)))

(defn- editable-transient [v]
  (if (instance? IEditableCollection v)
    (transient v)
    (transient (into [] v))))

(defn- persistent-reverse-range [v i j]
  (let [t (editable-transient v)]
    (loop [lo i hi j]
      (if (< lo hi)
        (let [a (nth t lo)
              b (nth t hi)]
          (assoc! t lo b)
          (assoc! t hi a)
          (recur (inc lo) (dec hi)))
        (persistent! t)))))

(defn- circular-positions [n i j]
  (vec (concat (range i n) (range 0 (inc j)))))

(defn- reverse-positions! [v positions]
  (loop [k 0 m (count positions) t (editable-transient v)]
    (if (< k m)
      (let [pos (nth positions k)
            val (nth v (nth positions (- (dec m) k)))]
        (assoc! t pos val)
        (recur (inc k) m t))
      (persistent! t))))

(defn- persistent-reverse-circular [v i j]
  (let [v (as-vector v)]
    (if (<= i j)
      (persistent-reverse-range v i j)
      (reverse-positions! v (circular-positions (count v) i j)))))

(defn- persistent-insert [v from to]
  (let [v (as-vector v)]
    (if (== from to)
      v
      (let [elem (nth v from)]
        (if (< from to)
          (into (subvec v 0 from)
                (concat (subvec v (inc from) (inc to)) [elem] (subvec v (inc to))))
          (into (conj (subvec v 0 to) elem)
                (concat (subvec v to from) (subvec v (inc from)))))))))

;; ---------------------------------------------------------------------------
;; Dispatch
;; ---------------------------------------------------------------------------

(defn- vector-kind [v]
  (when (and (vector? v) (pos? (count v)))
    (let [x (nth v 0)]
      (cond
        (int? x) :long
        (double? x) :double
        :else nil))))

(defn- fixnum-long?
  "True when x is a long that fits a borrowed native long-array
   (Chez fixnum range, -2^60 through 2^60-1)."
  [x]
  (and (int? x) (<= -1152921504606846976 x 1152921504606846975)))

(defn- numeric-kind [v]
  (let [kind (vector-kind v)]
    (when (cond
            (= kind :long) (every? fixnum-long? v)
            (= kind :double) (every? double? v)
            :else false)
      kind)))

(defn- numeric-array [v kind]
  (if (= kind :long) (long-array v) (double-array v)))

(defn- native-work? [n work num den]
  (and native-ready? (>= n 64) (>= (* work den) (* n num))))

(defn- reverse-valid? [v i j]
  (and (<= 0 i) (<= i j) (< j (count v))))

(defn- circular-valid? [v i j]
  (and (<= 0 j) (< j i) (< i (count v))))

(defn- insert-valid? [v from to]
  (and (<= 0 from) (< from (count v)) (<= 0 to) (< to (count v)) (not= from to)))

(defn- op-valid? [op v i j]
  (case op
    :reverse (reverse-valid? v i j)
    :circular (circular-valid? v i j)
    :insert (insert-valid? v i j)))

(defn- work-length [op v i j]
  (case op
    :reverse (inc (- j i))
    :circular (+ (- (count v) i) (inc j))
    :insert (Math/abs (- (long j) (long i)))))

(defn- op-threshold [op]
  (case op :reverse [2 5] [1 2]))

(defn- run-native! [op kind a {:keys [i j]}]
  (case op
    :reverse (run-reverse-range! kind a i j)
    :circular (run-reverse-circular! kind a i j)
    :insert (run-insert! kind a i j)))

(defn- fast-applicable? [op v i j]
  (let [[num den] (op-threshold op)]
    (and (vector? v) (op-valid? op v i j)
         (native-work? (count v) (work-length op v i j) num den))))

(defn- fast-op [op v i j]
  (when (fast-applicable? op v i j)
    (when-let [kind (numeric-kind v)]
      (let [a (numeric-array v kind)]
        (run-native! op kind a {:i i :j j})
        (mapv identity a)))))

(defn reverse-range
  "Reverses the inclusive index range i..j in vector v."
  [v i j]
  (or (fast-op :reverse v i j)
      (persistent-reverse-range v i j)))

(defn reverse-circular
  "Reverses the inclusive cyclic range i..j in vector v, wrapping when i > j."
  [v i j]
  (if (<= i j)
    (reverse-range v i j)
    (or (fast-op :circular v i j)
        (persistent-reverse-circular v i j))))

(defn insert
  "Removes the element at from and inserts it at to in vector v."
  [v from to]
  (or (fast-op :insert v from to)
      (persistent-insert v from to)))
