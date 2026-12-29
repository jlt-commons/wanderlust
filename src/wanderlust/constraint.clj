(ns wanderlust.constraint
  "Constraint protocols and constructors."
  (:require [wanderlust.protocols :as p]
            [wanderlust.validation :as v]))

(defprotocol Constraint
  (constraint-validate [constraint solution data]
    "Validates solution against this constraint."))

(defprotocol DeltaConstraint
  (constraint-validate-move [constraint move solution cur-validation data]
    "Validates applying move to solution (delta validation)."))

#_{:jolt-metrics/ignore [:params]}
(defn validate-move
  "Validates move using a custom delta implementation when available, otherwise
   applies the move and performs a full validation."
  [constraint move solution cur-validation data]
  (if (satisfies? DeltaConstraint constraint)
    (constraint-validate-move constraint move solution cur-validation data)
    (constraint-validate constraint (p/apply-move move solution) data)))

(defrecord FnConstraint [check-fn delta-fn]
  Constraint
  (constraint-validate [_ solution data]
    (let [r (check-fn solution data)]
      (if (satisfies? v/IValidation r)
        r
        (v/simple-validation r))))
  DeltaConstraint
  (constraint-validate-move [_ move solution cur-validation data]
    (if delta-fn
      (delta-fn move solution cur-validation data)
      (let [r (check-fn (p/apply-move move solution) data)]
        (if (satisfies? v/IValidation r)
          r
          (v/simple-validation r))))))

(defrecord PenalizingFnConstraint [penalty-fn delta-fn]
  Constraint
  (constraint-validate [_ solution data]
    (let [r (penalty-fn solution data)]
      (cond
        (satisfies? v/IPenalizingValidation r) r
        (number? r) (if (zero? r)
                      v/penalizing-passed
                      (v/penalizing-failed r))
        :else (if r v/penalizing-passed (v/penalizing-failed 1.0)))))
  DeltaConstraint
  (constraint-validate-move [_ move solution cur-validation data]
    (if delta-fn
      (delta-fn move solution cur-validation data)
      (constraint-validate (->PenalizingFnConstraint penalty-fn nil)
                           (p/apply-move move solution) data))))

(defn constraint
  "Creates a mandatory constraint. check-fn is (fn [solution data]) returning
   truthy/falsy or a Validation; delta-fn, if given, is
   (fn [move solution cur-validation data])."
  ([check-fn] (->FnConstraint check-fn nil))
  ([check-fn delta-fn] (->FnConstraint check-fn delta-fn)))

(defn penalizing-constraint
  "Creates a penalizing constraint. penalty-fn is (fn [solution data]) returning
   a non-negative penalty (0 when satisfied) or a PenalizingValidation; delta-fn
   is optional (fn [move solution cur-validation data])."
  ([penalty-fn] (->PenalizingFnConstraint penalty-fn nil))
  ([penalty-fn delta-fn] (->PenalizingFnConstraint penalty-fn delta-fn)))
