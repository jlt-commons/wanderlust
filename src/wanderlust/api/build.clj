(ns wanderlust.api.build
  "Stop-criterion attachment and search construction for API strategies."
  (:require [wanderlust.search.core :as sc]
            [wanderlust.search.algo.descent :as descent]
            [wanderlust.search.algo.baselines :as baselines]
            [wanderlust.search.algo.tabu :as core-tabu]
            [wanderlust.search.algo.vns :as core-vns]
            [wanderlust.search.algo.piped :as core-piped]
            [wanderlust.search.algo.parallel :as core-parallel]
            [wanderlust.util :as util]
            [wanderlust.evaluation :as ev]
            [wanderlust.validation :as v]
            [wanderlust.numeric :as num]
            [wanderlust.api.tabu :as api-tabu]
            [wanderlust.api.calibration :as cal]
            [wanderlust.api.options :as opt]
            [wanderlust.api.wiring :as wiring]))

;; ---------------------------------------------------------------------------
;; Target listener and stop criteria attachment
;; ---------------------------------------------------------------------------

(defn- hit-target? [minimizing? target value]
  (if minimizing?
    (num/compare-nonfinite? <= value target)
    (num/compare-nonfinite? >= value target)))

(defn- target-met-eval? [minimizing? target eval validation]
  (and (some? eval)
       (or (nil? validation) (v/passed? validation))
       (let [score (ev/value eval)]
         (and (number? score) (hit-target? minimizing? target score)))))

(defn- target-met? [minimizing? target search]
  (boolean (target-met-eval? minimizing? target
                             (sc/best-solution-evaluation search)
                             (sc/best-solution-validation search))))

(defn make-target-listener [minimizing? target]
  {:search-started
   (fn [s]
     (when (target-met? minimizing? target s) (sc/stop! s)))
   :new-best-solution
   (fn [s _sol eval validation]
     (when (target-met-eval? minimizing? target eval validation) (sc/stop! s)))
   :target-met?
   (fn [s] (target-met? minimizing? target s))})

(defn- target-stop-criterion [minimizing? target]
  (let [listener (make-target-listener minimizing? target)]
    (reify sc/StopCriterion
      (search-should-stop? [_ s]
        ((:target-met? listener) s)))))

(defn- add-duration-stop! [search stop-map k ctor]
  (when-let [v (get stop-map k)]
    (sc/add-stop-criterion search (ctor (opt/parse-duration-ms v) :ms))))

(defn- add-step-stop! [search stop-map k ctor]
  (when-let [v (get stop-map k)]
    (sc/add-stop-criterion search (ctor (long v)))))

(defn- add-target-stop! [search minimizing? target-score]
  (when (some? target-score)
    (sc/add-stop-criterion search (target-stop-criterion minimizing? target-score))
    (sc/add-search-listener search
                            (select-keys (make-target-listener minimizing? target-score)
                                         [:search-started :new-best-solution]))))

(defn attach-stop-criteria! [search stop-map problem-bundle]
  (when (opt/validate-stop-map! stop-map)
    (let [{:keys [max-runtime max-time-without-improvement max-steps
                  max-steps-without-improvement min-delta target-score]} stop-map
          minimizing? (:minimizing? problem-bundle)]
      (add-duration-stop! search stop-map :max-runtime sc/max-runtime)
      (add-duration-stop! search stop-map :max-time-without-improvement sc/max-time-without-improvement)
      (add-step-stop! search stop-map :max-steps sc/max-steps)
      (add-step-stop! search stop-map :max-steps-without-improvement sc/max-steps-without-improvement)
      (when min-delta
        (sc/add-stop-criterion search (sc/min-delta-criterion (double min-delta))))
      (add-target-stop! search minimizing? target-score)
      (when (or max-runtime max-time-without-improvement max-steps
                max-steps-without-improvement min-delta target-score)
        search))))

;; ---------------------------------------------------------------------------
;; Simulated annealing search constructor
;; ---------------------------------------------------------------------------

(defn- interpolate-temp [{:keys [log-max log-min min-temp max-temp]} progress]
  (cond
    (<= progress 0.0) max-temp
    (>= progress 1.0) min-temp
    :else
    (let [t (Math/exp (+ log-max (* progress (- log-min log-max))))]
      (if (or (not (Double/isFinite t)) (<= t 0.0))
        min-temp
        (max min-temp (min max-temp t))))))

(defn- sa-context [opts]
  (let [min-temp (double (:min-temp opts))
        max-temp (double (:max-temp opts))
        stop-map (:stop opts)]
    {:max-steps (long (or (:max-steps stop-map) 0))
     :max-rt (long (if-let [rt (:max-runtime stop-map)] (opt/parse-duration-ms rt) 0))
     :cooling (double (or (:cooling opts) 0.0))
     :min-t (double min-temp)
     :max-t (double max-temp)
     :log-max (Math/log (double max-temp))
     :log-min (Math/log (double min-temp))
     :min-temp min-temp
     :max-temp max-temp}))

(defn- sa-progress-temp [{:keys [max-steps max-rt max-t] :as ctx} s]
  (cond
    (> max-steps 0)
    (let [steps (max 0 (long (sc/steps s)))
          progress (if (= max-steps 1)
                     0.0
                     (min 1.0 (/ (double steps) (double (dec max-steps)))))]
      (interpolate-temp ctx progress))
    (> max-rt 0)
    (let [rt (max 0 (long (sc/runtime s)))
          progress (min 1.0 (/ (double rt) (double max-rt)))]
      (interpolate-temp ctx progress))
    :else (get-in @(:state s) [:algo-state :current-temp] max-t)))

(defn- sa-cool! [{:keys [cooling min-t max-steps max-rt]} s cur-temp]
  (let [next-temp (cond
                    (> cooling 0.0) (max min-t (* cur-temp cooling))
                    (and (<= max-steps 0) (<= max-rt 0)) (max min-t (* cur-temp 0.9999))
                    :else nil)]
    (when next-temp
      (swap! (:state s) assoc-in [:algo-state :current-temp] next-temp))))

(defn- make-simulated-annealing [problem neigh opts]
  (let [ctx (sa-context opts)
        max-t (:max-t ctx)]
    (sc/make-search
     problem (:name opts)
     {:kind :neighbourhood
      :neighbourhood neigh
      :temperature max-t
      :init-fn (fn [s]
                 (swap! (:state s) assoc-in [:algo-state :current-temp] max-t)
                 (sc/local-init! s))
      :step-fn (fn [s]
                 (let [cur-temp (double (get-in @(:state s) [:algo-state :current-temp] max-t))
                       temp (double (if (> (:cooling ctx) 0.0)
                                      cur-temp
                                      (sa-progress-temp ctx s)))]
                   (descent/propose-step! s (constantly temp))
                   (sa-cool! ctx s cur-temp)))}
     )))

;; ---------------------------------------------------------------------------
;; Temperature pre-calibration for nested local searches
;; ---------------------------------------------------------------------------

(defn- temp-strategy? [strat]
  (#{:metropolis :simulated-annealing :parallel-tempering} strat))

(defn- needs-calibration? [st strat]
  (and (temp-strategy? strat)
       (or (and (= strat :metropolis) (nil? (:temp st)))
           (and (#{:simulated-annealing :parallel-tempering} strat)
                (or (nil? (:min-temp st)) (nil? (:max-temp st)))))))

(defn- calibration-for [problem-bundle fixed-init? st strat]
  (let [jnb (wiring/wrap-neighborhood (:neighborhood st))
        ctx {:problem (:problem problem-bundle) :neigh jnb
             :minimizing? (:minimizing? problem-bundle) :fixed-init? fixed-init?}]
    (if (= strat :metropolis)
      {:temp (:temp (cal/calibrate-temps (:problem ctx) (:neigh ctx)
                                         (:minimizing? ctx) (:fixed-init? ctx)))}
      (select-keys (cal/resolve-temp-bounds ctx st (= strat :parallel-tempering))
                   [:min-temp :max-temp]))))

(defn- calibrate-option-map [problem-bundle fixed-init? st strat]
  (if (needs-calibration? st strat)
    (let [c (calibration-for problem-bundle fixed-init? st strat)]
      {:opts (merge st c) :cal c})
    {:opts st :cal nil}))

(defn- calibrate-stage [problem-bundle fixed-init? st]
  (let [{:keys [opts cal]} (calibrate-option-map problem-bundle fixed-init? st (or (:strategy st) :random-descent))]
    [opts cal]))

(defn- pre-calibrate-piped [problem-bundle fixed-init? ls-map]
  (let [flat (opt/flatten-piped-stages (:stages ls-map) (:neighborhood ls-map))
        resolved (mapv #(calibrate-stage problem-bundle fixed-init? %) flat)
        cals (keep second resolved)]
    {:opts (assoc ls-map :stages (mapv first resolved))
     :cal (when (seq cals) (vec cals))}))

(defn pre-calibrate-local-search
  "Pre-calibrates temperature-based nested local searches once before VNS runs."
  [problem-bundle fixed-init? ls-map]
  (let [ls-strat (or (:strategy ls-map) :random-descent)]
    (if (= ls-strat :piped)
      (pre-calibrate-piped problem-bundle fixed-init? ls-map)
      (calibrate-option-map problem-bundle fixed-init? ls-map ls-strat))))

;; ---------------------------------------------------------------------------
;; Building searches per strategy
;; ---------------------------------------------------------------------------

(declare build-search)

(defn- build-plain-descent [ctx opts ctor]
  {:search (ctor (:sname ctx) (:problem ctx) (wiring/wrap-neighborhood (:neighborhood opts)))})

(defn- build-metropolis [ctx opts]
  (let [jnb (wiring/wrap-neighborhood (:neighborhood opts))
        explicit-temp (:temp opts)
        cal-map (when (nil? explicit-temp)
                  (cal/calibrate-temps (:problem ctx) jnb (:minimizing? ctx) (:fixed-init? ctx)))
        temp (double (or explicit-temp (:temp cal-map)))]
    (cond-> {:search (descent/metropolis-search (:sname ctx) (:problem ctx) jnb temp)}
      cal-map (assoc :calibrated-temps {:temp temp}))))

(defn- temp-cal-ctx [ctx opts]
  {:problem (:problem ctx)
   :neigh (wiring/wrap-neighborhood (:neighborhood opts))
   :minimizing? (:minimizing? ctx)
   :fixed-init? (:fixed-init? ctx)})

(defn- build-simulated-annealing [ctx opts]
  (let [cal-ctx (temp-cal-ctx ctx opts)
        {:keys [min-temp max-temp calibrated?]}
        (cal/resolve-temp-bounds cal-ctx opts false)
        search-opts (assoc opts :name (:sname ctx) :min-temp min-temp :max-temp max-temp)]
    (cond-> {:search (make-simulated-annealing (:problem ctx) (:neigh cal-ctx) search-opts)}
      calibrated? (assoc :calibrated-temps {:min-temp min-temp :max-temp max-temp}))))

(defn- build-parallel-tempering [ctx opts]
  (let [cal-ctx (temp-cal-ctx ctx opts)
        replicas (int (or (:replicas opts) 8))
        {:keys [min-temp max-temp calibrated?]}
        (cal/resolve-temp-bounds cal-ctx opts true)
        pt (core-parallel/parallel-tempering
            (:sname ctx) (:problem ctx) (:neigh cal-ctx) replicas min-temp max-temp
            (fn [p n t] (descent/metropolis-search "Replica" p n t)))]
    (when-let [rs (:replica-steps opts)]
      (core-parallel/set-replica-steps! pt (long rs)))
    (cond-> {:search pt}
      calibrated? (assoc :calibrated-temps {:min-temp min-temp :max-temp max-temp}))))

(defn- build-tabu [ctx opts]
  (let [jnb (wiring/wrap-neighborhood (:neighborhood opts))
        tmem (api-tabu/build-tabu-memory opts)
        s (if (:first-improvement? opts)
            (core-tabu/first-best-admissible-tabu-search (:sname ctx) (:problem ctx) jnb tmem)
            (core-tabu/tabu-search (:sname ctx) (:problem ctx) jnb tmem))]
    {:search s}))

(defn- build-vnd [ctx opts]
  (let [jneighs (mapv wiring/wrap-neighborhood (:neighborhoods opts))]
    {:search (core-vns/variable-neighbourhood-descent (:problem ctx) jneighs {:name (:sname ctx)})}))

(defn- vns-child-factory [ctx eff-ls-opts]
  (fn [_p]
    (let [{:keys [search built-stages]}
          (build-search (:problem-bundle ctx) (:fixed-init? ctx) eff-ls-opts (:attach-stages-fn ctx))]
      (attach-stop-criteria! search (:stop eff-ls-opts) (:problem-bundle ctx))
      (when-let [attach (:attach-stages-fn ctx)]
        (if built-stages
          (attach search built-stages)
          (attach nil [{:search search :opts eff-ls-opts}])))
      search)))

(defn- build-vns [ctx opts]
  (let [j-shaking (mapv wiring/wrap-neighborhood (:shaking opts))
        raw-ls (merge (when (:neighborhood opts) {:neighborhood (:neighborhood opts)})
                      (or (:local-search opts) {:strategy :steepest-descent}))
        {:keys [opts cal]} (pre-calibrate-local-search (:problem-bundle ctx) (:fixed-init? ctx) raw-ls)
        eff-ls-opts opts]
    (cond-> {:search (core-vns/variable-neighbourhood-search
                      (:sname ctx) (:problem ctx) j-shaking
                      (vns-child-factory ctx eff-ls-opts))}
      cal (assoc :calibrated-temps cal))))

(defn- build-piped-stage [ctx eff]
  (let [res (build-search (:problem-bundle ctx) (:fixed-init? ctx) eff (:attach-stages-fn ctx))
        s (:search res)]
    (attach-stop-criteria! s (:stop eff) (:problem-bundle ctx))
    (assoc res :opts eff)))

(defn- build-piped [ctx opts]
  (let [flat-stages (opt/flatten-piped-stages (:stages opts) (:neighborhood opts))
        built-stages (mapv #(build-piped-stage ctx %) flat-stages)
        searches (mapv :search built-stages)
        cals (keep :calibrated-temps built-stages)]
    (cond-> {:search (core-piped/piped-local-search (:sname ctx) (:problem ctx) searches)
             :built-stages built-stages}
      (seq cals) (assoc :calibrated-temps (vec cals)))))

(defn- exhaustive-iterator [solutions-seq]
  (let [pending (atom solutions-seq)]
    (reify util/SolutionIterator
      (has-next? [_] (boolean (seq @pending)))
      (next-solution [_]
        (util/next-from-cursor! pending "No more solutions in :solutions-seq" identity)))))

(defn- build-exhaustive [ctx opts]
  {:search (baselines/exhaustive-search (:sname ctx) (:problem ctx)
                                        (exhaustive-iterator (:solutions-seq opts)))})

(def ^:private search-builders
  {:random-descent (fn [ctx opts] (build-plain-descent ctx opts descent/random-descent))
   :steepest-descent (fn [ctx opts] (build-plain-descent ctx opts descent/steepest-descent))
   :metropolis build-metropolis
   :simulated-annealing build-simulated-annealing
   :parallel-tempering build-parallel-tempering
   :tabu build-tabu
   :vnd build-vnd
   :vns build-vns
   :piped build-piped
   :random-search (fn [ctx _opts] {:search (baselines/random-search (:sname ctx) (:problem ctx))})
   :exhaustive build-exhaustive})

(defn build-search
  "Builds a core search for strategy opts. Returns
   {:search ... :calibrated-temps ... :built-stages ...}."
  [problem-bundle fixed-init? opts attach-stages-fn]
  (let [strategy (or (:strategy opts) :random-descent)
        builder (get search-builders strategy)
        ctx {:problem-bundle problem-bundle
             :fixed-init? fixed-init?
             :sname (or (:name opts) (name strategy))
             :problem (:problem problem-bundle)
             :minimizing? (:minimizing? problem-bundle)
             :attach-stages-fn attach-stages-fn}]
    (if builder
      (builder ctx opts)
      (throw (ex-info (str "Unknown :strategy " strategy) {:strategy strategy})))))
