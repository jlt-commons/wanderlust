(ns wanderlust.objective
  "Objective protocol, optional delta protocol, and constructors."
  (:require [wanderlust.protocols :as p]))

(defprotocol Objective
  (objective-evaluate [objective solution data]
    "Returns an evaluation of solution using data.")
  (objective-minimizing? [objective]
    "True if this objective is minimized."))

(defprotocol DeltaObjective
  (objective-evaluate-move [objective move solution cur-evaluation data]
    "Returns the evaluation of applying move to solution (delta evaluation)."))

#_{:jolt-metrics/ignore [:params]}
(defn evaluate-move
  "Evaluates move using a custom delta implementation when available, otherwise
   applies the move and performs a full evaluation."
  [objective move solution cur-evaluation data]
  (if (satisfies? DeltaObjective objective)
    (objective-evaluate-move objective move solution cur-evaluation data)
    (objective-evaluate objective (p/apply-move move solution) data)))

(defrecord FnObjective [minimizing? eval-fn delta-fn]
  Objective
  (objective-evaluate [_ solution data]
    (eval-fn solution data))
  (objective-minimizing? [_] (boolean minimizing?))
  DeltaObjective
  (objective-evaluate-move [_ move solution cur-evaluation data]
    (if delta-fn
      (delta-fn move solution cur-evaluation data)
      (objective-evaluate (->FnObjective minimizing? eval-fn nil)
                          (p/apply-move move solution) data))))

(defn objective
  "Creates an objective. eval-fn is (fn [solution data]) returning an evaluation
   or number; delta-fn, if given, is (fn [move solution cur-evaluation data])."
  ([minimizing? eval-fn]
   (->FnObjective (boolean minimizing?) eval-fn nil))
  ([minimizing? eval-fn delta-fn]
   (->FnObjective (boolean minimizing?) eval-fn delta-fn)))

(defn minimizing? [objective]
  (objective-minimizing? objective))
