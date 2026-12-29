(ns wanderlust.search.cache
  "Evaluated-move cache protocol and single-entry implementation.")

(defprotocol EvaluatedMoveCache
  (cache-move-evaluation! [cache move evaluation])
  (get-cached-move-evaluation [cache move])
  (cache-move-validation! [cache move validation])
  (get-cached-move-validation [cache move])
  (clear-cache! [cache]))

(defrecord SingleEvaluatedMoveCache [state]
  EvaluatedMoveCache
  (cache-move-evaluation! [_ move evaluation]
    (swap! state assoc :evaluated-move move :evaluation evaluation))
  (get-cached-move-evaluation [_ move]
    (let [s @state]
      (when (and (:evaluated-move s) (= (:evaluated-move s) move))
        (:evaluation s))))
  (cache-move-validation! [_ move validation]
    (swap! state assoc :validated-move move :validation validation))
  (get-cached-move-validation [_ move]
    (let [s @state]
      (when (and (:validated-move s) (= (:validated-move s) move))
        (:validation s))))
  (clear-cache! [_]
    (reset! state {:evaluated-move nil :evaluation nil
                   :validated-move nil :validation nil})))

(defn single-evaluated-move-cache []
  (->SingleEvaluatedMoveCache (atom {:evaluated-move nil :evaluation nil
                                     :validated-move nil :validation nil})))
