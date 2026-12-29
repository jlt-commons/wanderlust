(ns wanderlust.problem
  "Problem protocol, generic problem implementation, and move evaluation helpers."
  (:require [wanderlust.protocols :as p]
            [wanderlust.evaluation :as ev]
            [wanderlust.validation :as v]
            [wanderlust.objective :as obj]
            [wanderlust.constraint :as c]))

(defprotocol Problem
  (problem-evaluate [problem solution]
    "Returns the evaluation of solution.")
  (problem-validate [problem solution]
    "Returns the validation of solution.")
  (problem-minimizing? [problem]
    "True if this problem is minimized.")
  (problem-random-solution [problem]
    "Creates a new random solution."))

(defprotocol DeltaProblem
  (problem-evaluate-move [problem move solution cur-evaluation]
    "Returns the evaluation of applying move to solution.")
  (problem-validate-move [problem move solution cur-validation]
    "Returns the validation of applying move to solution."))

(defn evaluate-move
  "Delta-evaluates move when the problem supports it, else applies the move and
   evaluates the resulting solution."
  [problem move solution cur-evaluation]
  (if (satisfies? DeltaProblem problem)
    (problem-evaluate-move problem move solution cur-evaluation)
    (problem-evaluate problem (p/apply-move move solution))))

(defn validate-move
  "Delta-validates move when the problem supports it, else applies the move and
   validates the resulting solution."
  [problem move solution cur-validation]
  (if (satisfies? DeltaProblem problem)
    (problem-validate-move problem move solution cur-validation)
    (problem-validate problem (p/apply-move move solution))))

(defn- validate-remaining-constraints! [constraints validate-fn acc]
  (loop [cs constraints acc acc]
    (if (empty? cs)
      acc
      (let [c (first cs)
            cv (validate-fn c)
            acc' (v/add-validation acc c cv)]
        (cond
          (not (v/passed? cv)) acc'
          :else (recur (rest cs) acc'))))))

(defn- validate-all-constraints
  "Validates constraints with validate-fn until the first failure, returning a
   single validation directly or a UnanimousValidation for several constraints."
  [constraints validate-fn]
  (cond
    (empty? constraints) v/passed
    (= 1 (count constraints)) (validate-fn (first constraints))
    :else (validate-remaining-constraints! constraints validate-fn
                                           (v/unanimous-validation {}))))

(defn- prior-constraint-validation [c cur-uv solution data]
  (if cur-uv
    (or (get cur-uv c) (c/constraint-validate c solution data))
    (c/constraint-validate c solution data)))

(defrecord GenericProblem [data objective random-generator
                           mandatory-constraints penalizing-constraints]
  Problem
  (problem-evaluate [this solution]
    (if (empty? penalizing-constraints)
      (obj/objective-evaluate objective solution data)
      (let [base (obj/objective-evaluate objective solution data)
            minimizing? (obj/objective-minimizing? objective)
            penalties (reduce (fn [m c]
                                (assoc m c (c/constraint-validate c solution data)))
                              {}
                              penalizing-constraints)]
        (ev/penalized-evaluation base minimizing? penalties))))
  (problem-validate [this solution]
    (validate-all-constraints mandatory-constraints
                              (fn [c] (c/constraint-validate c solution data))))
  (problem-minimizing? [_]
    (obj/objective-minimizing? objective))
  (problem-random-solution [_]
    (random-generator nil data))

  DeltaProblem
  (problem-evaluate-move [this move solution cur-evaluation]
    (if (empty? penalizing-constraints)
      (obj/evaluate-move objective move solution cur-evaluation data)
      (let [cur-pen (if (instance? ev/PenalizedEvaluation cur-evaluation)
                      cur-evaluation
                      nil)
            cur-base (if cur-pen (:evaluation cur-pen) cur-evaluation)
            cur-penalties (if cur-pen (:penalties cur-pen) {})
            new-base (obj/evaluate-move objective move solution cur-base data)
            minimizing? (obj/objective-minimizing? objective)
            new-penalties (reduce (fn [m c]
                                    (let [cur-val (get cur-penalties c)]
                                      (assoc m c (c/validate-move c move solution cur-val data))))
                                  {}
                                  penalizing-constraints)]
        (ev/penalized-evaluation new-base minimizing? new-penalties))))
  (problem-validate-move [this move solution cur-validation]
    (let [cur-uv (when (instance? v/UnanimousValidation cur-validation)
                   (:validations cur-validation))]
      (validate-all-constraints
       mandatory-constraints
       (fn [c]
         (let [cur-cv (prior-constraint-validation c cur-uv solution data)]
           (c/validate-move c move solution cur-cv data)))))))

;; Five-argument arity is the public constructor API.
#_{:jolt-metrics/ignore [:params]}
(defn generic-problem
  "Creates a generic problem.
   Options:
   :data, :objective, :random-generator (required, random-generator is
   (fn [rnd data])), :mandatory-constraints, :penalizing-constraints."
  ([data objective random-generator]
   (generic-problem data objective random-generator nil nil))
  ([data objective random-generator mandatory-constraints penalizing-constraints]
   (when (nil? objective)
     (throw (ex-info "Error while creating generic problem: null not allowed for objective." {})))
   (when (nil? random-generator)
     (throw (ex-info "Error while creating generic problem: null not allowed for random solution generator." {})))
   (->GenericProblem data objective random-generator
                     (vec (or mandatory-constraints []))
                     (vec (or penalizing-constraints [])))))

(defn- wrapped-problem? [problem]
  (and (some? problem) (contains? problem :base)))

(defn add-mandatory-constraint [problem constraint]
  (if (wrapped-problem? problem)
    (assoc problem :base (add-mandatory-constraint (:base problem) constraint))
    (update problem :mandatory-constraints (fnil conj []) constraint)))

(defn- remove-constraint [problem k constraint remove-fn]
  (if (wrapped-problem? problem)
    (let [[base removed?] (remove-fn (:base problem) constraint)]
      [(assoc problem :base base) removed?])
    (let [cs (get problem k)
          idx (first (keep-indexed (fn [i c] (when (= c constraint) i)) cs))]
      (if (some? idx)
        [(assoc problem k (into (subvec cs 0 idx) (subvec cs (inc idx)))) true]
        [problem false]))))

(defn remove-mandatory-constraint [problem constraint]
  ;; Returns [new-problem removed?]
  (remove-constraint problem :mandatory-constraints constraint remove-mandatory-constraint))

(defn add-penalizing-constraint [problem constraint]
  (if (wrapped-problem? problem)
    (assoc problem :base (add-penalizing-constraint (:base problem) constraint))
    (update problem :penalizing-constraints (fnil conj []) constraint)))

(defn remove-penalizing-constraint [problem constraint]
  (remove-constraint problem :penalizing-constraints constraint remove-penalizing-constraint))

(defn mandatory-constraints [problem]
  (if (wrapped-problem? problem)
    (mandatory-constraints (:base problem))
    (:mandatory-constraints problem)))

(defn penalizing-constraints [problem]
  (if (wrapped-problem? problem)
    (penalizing-constraints (:base problem))
    (:penalizing-constraints problem)))

(defn problem-data [problem]
  (if (wrapped-problem? problem)
    (problem-data (:base problem))
    (:data problem)))

(defn- set-problem-field [problem {:keys [k value message set-fn]}]
  (when (nil? value)
    (throw (ex-info message {})))
  (if (wrapped-problem? problem)
    (assoc problem :base (set-fn (:base problem) value))
    (assoc problem k value)))

(defn set-objective [problem new-objective]
  (set-problem-field problem {:k :objective :value new-objective
                              :message "Error while setting objective: null is not allowed."
                              :set-fn set-objective}))

(defn set-random-solution-generator [problem gen]
  (set-problem-field problem {:k :random-generator :value gen
                              :message "Error while setting random solution generator: null is not allowed."
                              :set-fn set-random-solution-generator}))

(defn set-data [problem data]
  (if (wrapped-problem? problem)
    (assoc problem :base (set-data (:base problem) data))
    (assoc problem :data data)))

(defn violated-constraints
  "Returns the set of all violated mandatory and penalizing constraints."
  [problem solution]
  (if (wrapped-problem? problem)
    (violated-constraints (:base problem) solution)
    (let [all (concat (:mandatory-constraints problem)
                      (:penalizing-constraints problem))]
      (set (filter (fn [c]
                     (not (v/passed? (c/constraint-validate c solution (:data problem)))))
                   all)))))
