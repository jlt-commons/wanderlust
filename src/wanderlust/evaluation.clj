(ns wanderlust.evaluation
  "Evaluation values: simple numeric wrappers and penalized evaluations."
  (:require [wanderlust.protocols :as p]
            [wanderlust.numeric :as num]
            [wanderlust.validation :as v]))

(defprotocol IEvaluation
  "An evaluation value carrying a numeric objective quality."
  (value [evaluation] "Returns the objective score of this evaluation."))

(extend-protocol IEvaluation
  Number
  (value [x] x)
  clojure.lang.IPersistentMap
  (value [m] (p/eval-value m))
  nil
  (value [_] nil))

(defrecord SimpleEvaluation [value]
  IEvaluation
  (value [_] value))

(defn simple-evaluation
  "Creates a simple evaluation wrapping a number."
  [v]
  (->SimpleEvaluation v))

(defn evaluation-value
  "Returns the numeric value of an evaluation (number, map, or record)."
  [e]
  (cond
    (nil? e) nil
    (number? e) e
    (satisfies? IEvaluation e) (value e)
    :else (p/eval-value e)))

(defrecord PenalizedEvaluation [evaluation minimizing? penalties]
  IEvaluation
  (value [_]
    (let [base (evaluation-value evaluation)
          total (reduce (fn [acc [_ pv]]
                          (let [ok (if (fn? pv) false (v/passed? pv))
                                pen (cond
                                      (fn? pv) (pv)
                                      (satisfies? v/IPenalizingValidation pv) (v/penalty pv)
                                      (map? pv) (:penalty pv 0)
                                      :else 0)]
                            (if (or ok (nil? pen) (zero? pen))
                              acc
                              (if minimizing?
                                (num/add acc pen)
                                (num/sub acc pen)))))
                        base
                        penalties)]
      total))
)

(extend-protocol p/IValued
  PenalizedEvaluation
  (eval-value [this] (value this)))

(defn penalized-evaluation
  "Creates a penalized evaluation. penalties is a map key -> PenalizingValidation."
  ([evaluation minimizing? penalties]
   (->PenalizedEvaluation evaluation (boolean minimizing?) (or penalties {}))))

(defn unpenalized
  "Returns the unpenalized base evaluation of a penalized evaluation, or e itself."
  [e]
  (if (instance? PenalizedEvaluation e)
    (:evaluation e)
    e))
