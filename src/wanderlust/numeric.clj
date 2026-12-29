(ns wanderlust.numeric
  "Exact-friendly numeric helpers shared by the problem model and the API."
  (:refer-clojure :exclude [ratio?]))

(defn bigdec? [x]
  (instance? java.math.BigDecimal x))

(defn ratio? [x]
  (clojure.core/ratio? x))

(defn finite?
  "True if x is a finite number."
  [x]
  (cond
    (not (number? x)) false
    (or (bigdec? x) (ratio? x) (integer? x)) true
    :else (let [d (double x)]
            (and (not (Double/isNaN d))
                 (not (Double/isInfinite d))))))

(defn- mixed-bigdec-ratio? [a b]
  (or (and (bigdec? a) (ratio? b))
      (and (ratio? a) (bigdec? b))))

(defn- exact-op
  "Applies op to a and b, rationalizing mixed BigDecimal/Ratio pairs first."
  [op a b]
  (let [args (if (mixed-bigdec-ratio? a b)
               [(rationalize a) (rationalize b)]
               [a b])]
    (apply op args)))

(defn add
  "Add two numbers, promoting BigDecimal/Ratio mixtures to exact rationals."
  [a b]
  (exact-op + a b))

(defn sub
  "Subtract b from a, promoting BigDecimal/Ratio mixtures to exact rationals."
  [a b]
  (exact-op - a b))

(defn compare-nonfinite?
  "Compare two numbers exactly when possible; mixed BigDecimal/Ratio are rationalized."
  [cmp a b]
  (exact-op cmp a b))

(defn better?
  "True if a is strictly better than b for the given goal."
  [minimizing? a b]
  (if minimizing?
    (compare-nonfinite? < a b)
    (compare-nonfinite? > a b)))

(defn improvement
  "Positive when current is better than previous."
  [minimizing? current previous]
  (if minimizing?
    (sub previous current)
    (sub current previous)))
