(ns wanderlust.search.stop
  "Stop criteria records and constructors."
  (:require [wanderlust.search.metrics :as m]
            [wanderlust.numeric :as num]
            [wanderlust.util :as util]))

(defprotocol StopCriterion
  (search-should-stop? [criterion search]))

(defrecord MaxRuntime [ms]
  StopCriterion
  (search-should-stop? [_ search]
    (>= (m/runtime search) ms)))

(defrecord MaxSteps [max-steps]
  StopCriterion
  (search-should-stop? [_ search]
    (>= (m/steps search) max-steps)))

(defrecord MaxStepsWithoutImprovement [max-steps]
  StopCriterion
  (search-should-stop? [_ search]
    (>= (m/steps-without-improvement search) max-steps)))

(defrecord MaxTimeWithoutImprovement [ms]
  StopCriterion
  (search-should-stop? [_ search]
    (>= (m/time-without-improvement search) ms)))

(defrecord MinDelta [threshold]
  StopCriterion
  (search-should-stop? [_ search]
    (let [d (m/min-delta search)]
      (and (not= d util/invalid-delta)
           (num/compare-nonfinite? < d threshold)))))

(defn- positive-ms [n unit criterion message]
  (let [ms (long (double (m/time-unit->ms n unit)))]
    (when (<= ms 0)
      (throw (ex-info message {:criterion criterion :value n :unit unit :ms ms})))
    ms))

(defn max-runtime
  ([ms] (max-runtime ms :ms))
  ([n unit]
   (->MaxRuntime
    (positive-ms n unit :max-runtime
                 "Error while creating stop criterion: maximum runtime should be at least 1 millisecond."))))

(defn max-steps [n]
  (when-not (and (integer? n) (> n 0))
    (throw (ex-info "Error while creating stop criterion: maximum number of steps should be > 0." {:max-steps n})))
  (->MaxSteps n))

(defn max-steps-without-improvement [n]
  (when-not (and (integer? n) (> n 0))
    (throw (ex-info "Error while creating stop criterion: maximum number of steps without improvement should be > 0."
                    {:max-steps-without-improvement n})))
  (->MaxStepsWithoutImprovement n))

(defn max-time-without-improvement
  ([ms] (max-time-without-improvement ms :ms))
  ([n unit]
   (->MaxTimeWithoutImprovement
    (positive-ms n unit :max-time-without-improvement
                 (str "Error while creating stop criterion: maximum time without improvement "
                      "should be at least 1 millisecond.")))))

(defn min-delta-criterion [d]
  (when-not (and (number? d) (> d 0.0))
    (throw (ex-info "Error while creating stop criterion: minimum delta should be > 0.0." {:min-delta d})))
  (->MinDelta d))
