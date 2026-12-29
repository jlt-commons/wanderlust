(ns wanderlust.subset.problem
  "Subset problem combining a generic problem with subset size validation."
  (:require [wanderlust.problem :as pr]
            [wanderlust.validation :as v]
            [wanderlust.subset.solution :as ss]
            [wanderlust.subset.moves :as sm]
            [wanderlust.util :as util]
            [wanderlust.random :as rng]))

(defn problem-ids
  "Returns the set of unique integer IDs for a data object. Data may be a
   collection/seq of IDs or a map/record with an :ids key; duplicate IDs are
   collapsed before sizes are counted."
  [data]
  (letfn [(normalize [ids]
            (cond
              (nil? ids) nil
              (set? ids) ids
              (coll? ids) (set ids)
              :else nil))]
    (cond
      (nil? data) nil
      (map? data) (normalize (:ids data))
      :else (normalize data))))

(defrecord SubsetProblem [base min-subset-size max-subset-size order]
  pr/Problem
  (problem-evaluate [this solution]
    (pr/problem-evaluate (:base this) solution))
  (problem-validate [this solution]
    (let [base (:base this)
          valid-size (and (>= (ss/num-selected solution) (:min-subset-size this))
                          (<= (ss/num-selected solution) (:max-subset-size this)))]
      (if (empty? (:mandatory-constraints base))
        (v/subset-validation valid-size v/passed)
        (v/subset-validation valid-size (pr/problem-validate base solution)))))
  (problem-minimizing? [this]
    (pr/problem-minimizing? (:base this)))
  (problem-random-solution [this]
    (let [ids (problem-ids (:data (:base this)))
          min-size (:min-subset-size this)
          max-size (:max-subset-size this)
          size (+ min-size (rng/uniform (- max-size min-size -1)))
          selected (util/random-subset ids size)]
      (ss/make-subset-solution ids selected {:order (:order this)})))

  pr/DeltaProblem
  (problem-evaluate-move [this move solution cur-evaluation]
    (pr/problem-evaluate-move (:base this) move solution cur-evaluation))
  (problem-validate-move [this move solution cur-validation]
    (if (satisfies? sm/SubsetMove move)
      (let [base (:base this)
            new-size (+ (ss/num-selected solution) (sm/num-added move) (- (sm/num-deleted move)))
            valid-size (and (>= new-size (:min-subset-size this))
                            (<= new-size (:max-subset-size this)))]
        (if (empty? (:mandatory-constraints base))
          (v/subset-validation valid-size v/passed)
          (let [cur-constraint-val (when (instance? v/SubsetValidation cur-validation)
                                     (:constraint-validation cur-validation))
                new-constraint-val (pr/problem-validate-move base move solution cur-constraint-val)]
            (v/subset-validation valid-size new-constraint-val))))
      (throw (ex-info (str "Delta validation in subset problem expects moves of type SubsetMove. Received: "
                           (type move))
                      {:move move})))))

(defn- validate-subset-problem! [data objective min-size max-size]
  (when (nil? data)
    (throw (ex-info "Error while creating subset problem: data is required, can not be null." {})))
  (when (nil? objective)
    (throw (ex-info "Error while creating subset problem: objective can not be null." {})))
  (let [ids (problem-ids data)
        n (count ids)]
    (when (nil? ids)
      (throw (ex-info "Error while creating subset problem: data must provide IDs." {})))
    (when (<= n 0)
      (throw (ex-info "Error while creating subset problem: data contains no IDs." {})))
    (when (< min-size 0)
      (throw (ex-info "Error while creating subset problem: minimum subset size should be >= 0." {:min min-size})))
    (when (> max-size n)
      (throw (ex-info "Error while creating subset problem: maximum subset size can not be larger than number of items in underlying data." {:max max-size :n n})))
    (when (> min-size max-size)
      (throw (ex-info "Error while creating subset problem: minimum subset size should be <= maximum subset size." {:min min-size :max max-size})))
    n))

(defn- make-subset-problem [{:keys [data objective min-size max-size opts]}]
  (validate-subset-problem! data objective min-size max-size)
  (->SubsetProblem (pr/generic-problem data objective (fn [_ _] nil))
                   min-size max-size (:order opts)))

;; Five-argument arity is the public constructor API.
#_{:jolt-metrics/ignore [:params]}
(defn subset-problem
  "Creates a subset problem.
   (subset-problem data objective) uses full size range [0, n].
   (subset-problem data objective fixed-size) uses [fixed-size, fixed-size].
   (subset-problem data objective min-size max-size) / (... opts) with
   opts {:order :natural/:reverse/fn}."
  ([data objective] (subset-problem data objective 0 (count (problem-ids data)) {}))
  ([data objective fixed-size] (subset-problem data objective fixed-size fixed-size {}))
  ([data objective min-size max-size] (subset-problem data objective min-size max-size {}))
  ([data objective min-size max-size opts]
   (make-subset-problem {:data data :objective objective
                         :min-size min-size :max-size max-size :opts opts})))

(defn base-problem [^SubsetProblem sp] (:base sp))

(defn min-subset-size [^SubsetProblem sp] (:min-subset-size sp))
(defn max-subset-size [^SubsetProblem sp] (:max-subset-size sp))
(defn subset-problem-data [^SubsetProblem sp] (:data (:base sp)))

(defn set-subset-problem-data [^SubsetProblem sp data]
  (when (nil? data)
    (throw (ex-info "Error while setting data in subset problem: data can not be null." {})))
  (update sp :base pr/set-data data))

(defn create-empty-subset-solution [^SubsetProblem sp]
  (ss/make-subset-solution (problem-ids (:data (:base sp))) #{} {:order (:order sp)}))

(defn set-min-subset-size [^SubsetProblem sp min-size]
  (when (or (not (integer? min-size)) (<= min-size 0))
    (throw (ex-info "Error while setting minimum subset size: should be > 0." {:min min-size})))
  (when (> min-size (:max-subset-size sp))
    (throw (ex-info "Error while setting minimum subset size: should be <= maximum subset size." {:min min-size :max (:max-subset-size sp)})))
  (assoc sp :min-subset-size min-size))

(defn set-max-subset-size [^SubsetProblem sp max-size]
  (when (< max-size (:min-subset-size sp))
    (throw (ex-info "Error while setting maximum subset size: should be >= minimum subset size." {:max max-size :min (:min-subset-size sp)})))
  (let [n (count (problem-ids (:data (:base sp))))]
    (when (> max-size n)
      (throw (ex-info "Error while setting maximum subset size: can not be larger than number of items in underlying data." {:max max-size :n n}))))
  (assoc sp :max-subset-size max-size))

(defn add-mandatory-constraint [^SubsetProblem sp c]
  (update sp :base pr/add-mandatory-constraint c))

(defn remove-mandatory-constraint [^SubsetProblem sp c]
  (let [[base removed?] (pr/remove-mandatory-constraint (:base sp) c)]
    [(assoc sp :base base) removed?]))

(defn add-penalizing-constraint [^SubsetProblem sp c]
  (update sp :base pr/add-penalizing-constraint c))

(defn remove-penalizing-constraint [^SubsetProblem sp c]
  (let [[base removed?] (pr/remove-penalizing-constraint (:base sp) c)]
    [(assoc sp :base base) removed?]))

(defn mandatory-constraints [^SubsetProblem sp] (pr/mandatory-constraints (:base sp)))
(defn penalizing-constraints [^SubsetProblem sp] (pr/penalizing-constraints (:base sp)))
(defn violated-constraints [^SubsetProblem sp solution] (pr/violated-constraints (:base sp) solution))
