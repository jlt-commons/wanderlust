(ns wanderlust.api
  "Declarative neighborhood-search API facade over the Wanderlust core: a problem
   map with :goal/:init/:score (and optional deltas/constraints), normalized
   neighborhoods, multiple search strategies, async handles, and callbacks."
  (:refer-clojure :exclude [await])
  (:require [wanderlust.search.core :as sc]
            [wanderlust.numeric :as num]
            [wanderlust.api.problem :as ap]
            [wanderlust.api.options :as opt]
            [wanderlust.api.wiring :as wiring]
            [wanderlust.api.build :as build]
            [wanderlust.api.events :as events]
            [wanderlust.api.async :as async]
            [wanderlust.api.runtime :as rt]))

(def optimize-async async/optimize-async)
(def stop! async/stop!)
(def await async/await)

;; ---------------------------------------------------------------------------
;; Synchronous optimize
;; ---------------------------------------------------------------------------

(defn- dispose-quietly! [search]
  (try
    (when-not (= :disposed (sc/status search))
      (sc/dispose! search))
    (catch Throwable _ nil)))

(defn- run-sync!
  [{:keys [search opts problem-bundle state-atom error-ctx attach-stages built-stages]}]
  (rt/with-search-flag
    (fn []
      (try
        (when-let [cal-err @(:v-error error-ctx)]
          (throw cal-err))
        (build/attach-stop-criteria! search (:stop opts) problem-bundle)
        (events/attach-listeners! search state-atom problem-bundle
                                  {:opts opts :error-ctx error-ctx})
        (when built-stages
          (attach-stages search built-stages))
        (sc/start! search)
        (finally
          (dispose-quietly! search))))))

(defn optimize
  "Runs a search synchronously until a stop criterion is met (or a naturally
   terminating strategy finishes), disposes resources, and returns the final
   result map."
  [problem opts]
  (ap/validate-problem! problem)
  (opt/validate-opts! opts true)
  (let [problem-bundle (wiring/build-problem-bundle problem)
        fixed-init? (:fixed-init? problem-bundle)
        error-ctx (wiring/make-error-ctx)
        attach-stages (events/make-stage-attacher problem-bundle error-ctx nil)
        {:keys [search calibrated-temps built-stages]}
        (build/build-search problem-bundle fixed-init? opts attach-stages)
        _ (reset! (:v-search error-ctx) search)
        state-atom (atom (events/initial-state-map calibrated-temps (get opts :history? true)))]
    (run-sync! {:search search :opts opts :problem-bundle problem-bundle
                :state-atom state-atom :error-ctx error-ctx
                :attach-stages attach-stages :built-stages built-stages})
    (when-let [err @(:v-error error-ctx)]
      (throw err))
    (events/ensure-finalized! state-atom (:v-search error-ctx) false nil)
    @state-atom))

;; ---------------------------------------------------------------------------
;; compare-strategies
;; ---------------------------------------------------------------------------

(defn- safe-mean
  "Overflow-safe arithmetic mean: scale by the largest magnitude before
   summing, so finite inputs cannot overflow to infinity."
  [nums]
  (let [xs (mapv double nums)
        scale (double (reduce (fn [m x] (max m (Math/abs x))) 0.0 xs))]
    (if (zero? scale)
      0.0
      (* scale (/ (reduce + 0.0 (map #(/ % scale) xs)) (double (count xs)))))))

(defn- compare-strategy [ctx [label strat-opts]]
  (let [{:keys [problem shared runs minimizing?]} ctx
        merged (merge shared strat-opts)
        results (mapv (fn [_] (optimize problem merged)) (range runs))
        valid-runs (filterv #(some? (:score %)) results)
        scores (map :score valid-runs)
        best-run (when (seq valid-runs)
                   (reduce (fn [a b]
                             (if (num/better? minimizing? (:score b) (:score a)) b a))
                           valid-runs))]
    [label {:best-score (:score best-run)
            :mean-score (when (seq scores) (safe-mean scores))
            :best-solution (:solution best-run)
            :runs results}]))

(defn compare-strategies
  "Benchmarks multiple strategies/neighborhoods on problem. opts supports
   :strategies (required map of label -> strategy opts), :runs (positive
   integer, default 1), plus shared defaults merged into each strategy's opts."
  [problem {:keys [strategies runs] :or {runs 1} :as opts}]
  (when-not (and (map? strategies) (seq strategies))
    (throw (ex-info "compare-strategies requires a non-empty :strategies map" {:opts opts})))
  (when-not (and (integer? runs) (pos? runs))
    (throw (ex-info "compare-strategies :runs must be a positive integer" {:runs runs})))
  (let [ctx {:problem problem
             :shared (dissoc opts :strategies :runs)
             :runs runs
             :minimizing? (= (:goal problem) :minimize)}]
    (into {} (map #(compare-strategy ctx %)) strategies)))
