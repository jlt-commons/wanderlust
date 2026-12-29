(ns wanderlust.validation
  "Validation values produced by constraints and problems.")

(defprotocol IValidation
  "Indicates whether a solution passed validation."
  (passed? [validation] "Returns true if validation passed."))

(defprotocol IPenalizingValidation
  "A validation carrying a penalty for violated constraints."
  (penalty [validation] "Returns the assigned penalty (0 when passed)."))

(extend-protocol IValidation
  Boolean
  (passed? [b] (boolean b))
  clojure.lang.IPersistentMap
  (passed? [m] (if (contains? m :passed) (boolean (:passed m)) (boolean (:passed? m))))
  nil
  (passed? [_] true))

(extend-protocol IPenalizingValidation
  clojure.lang.IPersistentMap
  (penalty [m] (or (:penalty m) 0)))

(defrecord SimpleValidation [passed]
  IValidation
  (passed? [_] (boolean passed)))

(def passed (->SimpleValidation true))
(def failed (->SimpleValidation false))

(defn simple-validation [b] (->SimpleValidation (boolean b)))

(defrecord SimplePenalizingValidation [passed penalty-value]
  IValidation
  (passed? [_] (boolean passed))
  IPenalizingValidation
  (penalty [_] (if passed 0.0 penalty-value)))

(defn penalizing-validation
  "Creates a penalizing validation. When passed is true the penalty is 0;
   when false the penalty must be strictly positive."
  [passed? penalty-value]
  (if passed?
    (->SimplePenalizingValidation true 0.0)
    (do
      (when-not (and (number? penalty-value) (> penalty-value 0))
        (throw (ex-info "The assigned penalty should be strictly positive."
                        {:penalty penalty-value})))
      (->SimplePenalizingValidation false penalty-value))))

(def penalizing-passed (->SimplePenalizingValidation true 0.0))

(defn penalizing-failed [p]
  (penalizing-validation false p))

(defrecord UnanimousValidation [validations]
  IValidation
  (passed? [_]
    (every? passed? (vals validations))))

(defn unanimous-validation
  ([] (->UnanimousValidation {}))
  ([validations] (->UnanimousValidation (or validations {}))))

(defn add-validation
  "Adds validation under key, returning a new UnanimousValidation."
  [uv key validation]
  (->UnanimousValidation (assoc (:validations uv) key validation)))

(defn get-validation [uv key]
  (get (:validations uv) key))

(defrecord SubsetValidation [valid-size constraint-validation]
  IValidation
  (passed? [this]
    (and valid-size
         (or (nil? constraint-validation) (passed? constraint-validation))))
  IPenalizingValidation
  (penalty [_] 0.0))

(defn subset-validation [valid-size constraint-validation]
  (->SubsetValidation (boolean valid-size) constraint-validation))

(defn subset-validation-passed?
  "Checks a SubsetValidation; when check-size? is false only constraints are checked."
  [sv check-size?]
  (and (or (not check-size?) (:valid-size sv))
       (let [cv (:constraint-validation sv)]
         (or (nil? cv) (passed? cv)))))

(defn valid-size? [sv] (:valid-size sv))
(defn constraint-validation [sv] (:constraint-validation sv))
