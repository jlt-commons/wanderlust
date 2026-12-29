(ns wanderlust.api.wiring
  "Error context, callback-thread marking, and problem/neighborhood wrapping
   for the declarative API."
  (:require [wanderlust.protocols :as p]
            [wanderlust.neighborhood :as n]
            [wanderlust.search.core :as sc]
            [wanderlust.api.problem :as ap]
            [wanderlust.api.runtime :as rt]))

(defn make-error-ctx []
  {:v-error (atom nil)
   :v-search (atom nil)})

(defn failed? [error-ctx]
  (and error-ctx (some? @(:v-error error-ctx))))

(defn record-error!
  [{:keys [v-error v-search]} t]
  (when (nil? @v-error)
    (reset! v-error t))
  (when-let [s @v-search]
    (try (sc/stop! s) (catch Throwable _ nil)))
  nil)

(defn with-callback-flag [f] (rt/with-search-flag f))

(defn- wrap-fn [f]
  (when f
    (fn [& args]
      (rt/with-flag (apply f args)))))

(defn- wrap-constraint-map [constraint keys]
  (reduce (fn [c k]
            (if (fn? (get c k)) (update c k wrap-fn) c))
          constraint
          keys))

(defn wrap-constraint-list [constraints keys]
  (mapv #(wrap-constraint-map % keys) constraints))

(defn wrap-problem-map [prob]
  (cond-> prob
    (fn? (:init prob)) (update :init wrap-fn)
    (fn? (:score prob)) (update :score wrap-fn)
    (fn? (:score-delta prob)) (update :score-delta wrap-fn)
    (seq (:hard-constraints prob))
    (update :hard-constraints wrap-constraint-list [:check :check-delta])
    (seq (:soft-constraints prob))
    (update :soft-constraints wrap-constraint-list [:penalty :penalty-delta])))

(defn build-problem-bundle [prob]
  (ap/validate-problem! prob)
  (let [wrapped (wrap-problem-map prob)
        bundle (ap/build-problem wrapped)]
    (assoc bundle :raw-problem prob
           :fixed-init? (not (fn? (:init prob))))))

(defrecord MarkedMove [inner]
  p/IMove
  (apply-move [_ sol]
    (rt/with-flag (p/apply-move inner sol)))
  p/IMoveType
  (move-type [_] (n/move-type inner))
  p/IUnwrapMove
  (unwrap-move [_] (p/unwrap-move inner)))

(defn wrap-neighborhood [neigh]
  (let [norm (n/normalize-neighborhood neigh)]
    (reify p/INeighborhood
      (random-move [_ sol]
        (rt/with-search-flag
         (fn []
           (let [m (p/random-move norm sol)]
             (when (some? m) (->MarkedMove m))))))
      (all-moves [_ sol]
        (rt/with-search-flag
         (fn []
           (map (fn [m] (->MarkedMove m)) (p/all-moves norm sol)))))
      (num-moves [_ sol]
        (rt/with-search-flag (fn [] (p/num-moves norm sol)))))))

(defn safe-invoke-callback! [error-ctx f arg]
  (when f
    (try
      (with-callback-flag (fn [] (f arg)))
      (catch Throwable t
        (if error-ctx
          (record-error! error-ctx t)
          (throw t))))))

(defn safe-swap! [state-atom error-ctx f]
  (try
    (with-callback-flag (fn [] (swap! state-atom f)))
    (catch Throwable t
      (when error-ctx
        (record-error! error-ctx t))
      @state-atom)))
