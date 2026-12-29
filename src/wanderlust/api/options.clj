(ns wanderlust.api.options
  "Option validation for the declarative API: durations, stop maps, and
   per-strategy settings."
  (:require [wanderlust.neighborhood :as n]
            [wanderlust.api.tabu :as api-tabu]))

(def ^:private unit->nanos
  {:nanosecond 1.0 :nanoseconds 1.0 :ns 1.0
   :microsecond 1e3 :microseconds 1e3 :us 1e3
   :millisecond 1e6 :milliseconds 1e6 :ms 1e6
   :second 1e9 :seconds 1e9 :s 1e9
   :minute 6e10 :minutes 6e10 :m 6e10
   :hour 3.6e12 :hours 3.6e12 :h 3.6e12
   :day 8.64e13 :days 8.64e13 :d 8.64e13})

(defn- finite-number! [x message data]
  (when-not (and (number? x) (Double/isFinite (double x)))
    (throw (ex-info message data))))

(defn- duration-number-ms [spec]
  (finite-number! spec "Duration must be a finite number" {:spec spec})
  (* (double spec) 1000.0))

(defn- duration-pair-ms [spec]
  (let [[nv unit] spec
        factor (get unit->nanos unit)]
    (finite-number! nv "Duration value must be a finite number" {:spec spec})
    (when-not factor
      (throw (ex-info (str "Unknown time unit: " unit) {:spec spec :unit unit})))
    (/ (* (double nv) (double factor)) 1e6)))

(defn parse-duration-ms [spec]
  (let [ms (cond
             (number? spec) (duration-number-ms spec)
             (and (vector? spec) (= 2 (count spec))) (duration-pair-ms spec)
             :else (throw (ex-info "Duration must be a number (seconds) or [number unit-kw]"
                                   {:spec spec})))]
    (when (<= ms 0.0)
      (throw (ex-info "Duration must be > 0" {:spec spec})))
    (max 1 (Math/round (double ms)))))

(def ^:private valid-stop-keys
  #{:max-runtime :max-time-without-improvement
    :max-steps :max-steps-without-improvement
    :min-delta :target-score})

(defn- validate-stop-steps! [k vv]
  (when-not (and (integer? vv) (pos? vv))
    (throw (ex-info (str k " must be a positive integer") {:key k :value vv}))))

(defn- validate-stop-min-delta! [vv]
  (when-not (and (number? vv) (Double/isFinite (double vv)) (> (double vv) 0.0))
    (throw (ex-info ":min-delta must be a finite number > 0" {:value vv}))))

(defn- validate-stop-target! [vv]
  (when-not (and (number? vv) (Double/isFinite (double vv)))
    (throw (ex-info ":target-score must be a finite number" {:value vv}))))

(defn- validate-stop-value! [k vv]
  (cond
    (#{:max-runtime :max-time-without-improvement} k) (parse-duration-ms vv)
    (#{:max-steps :max-steps-without-improvement} k) (validate-stop-steps! k vv)
    (= k :min-delta) (validate-stop-min-delta! vv)
    :else (validate-stop-target! vv)))

(defn- validate-stop-entry! [stop-map k vv]
  (when-not (valid-stop-keys k)
    (throw (ex-info (str "Unknown :stop criterion key: " k) {:key k :stop stop-map})))
  (when (or (nil? vv) (false? vv))
    (throw (ex-info (str "Stop criterion " k " must have a valid value, got " (pr-str vv))
                    {:key k :value vv})))
  (validate-stop-value! k vv))

(defn validate-stop-map! [stop-map]
  (when (some? stop-map)
    (when-not (map? stop-map)
      (throw (ex-info ":stop must be a map" {:stop stop-map})))
    (doseq [[k vv] stop-map]
      (validate-stop-entry! stop-map k vv)))
  (boolean (seq stop-map)))

(def ^:private non-terminating-strategies
  #{:random-descent :parallel-tempering :simulated-annealing
    :metropolis :tabu :vns :random-search})

(def ^:private supported-strategies
  #{:random-descent :steepest-descent :parallel-tempering
    :simulated-annealing :metropolis :tabu :vnd :vns
    :piped :random-search :exhaustive})

(defn- require-move! [strategy neigh capability]
  (when-not neigh
    (throw (ex-info (str "Strategy " strategy " requires :neighborhood") {:strategy strategy})))
  (let [norm (n/normalize-neighborhood neigh)
        ok? (if (= capability :random)
              (n/has-random-move? norm)
              (n/has-all-moves? norm))]
    (when-not ok?
      (throw (ex-info (str "Strategy " strategy " requires a neighborhood supporting "
                           (if (= capability :random)
                             ":random-move (or :random-neighbor)"
                             ":all-moves (or :all-neighbors)"))
                      {:strategy strategy})))))

(def ^:private unsupported-nested-piped-keys
  [:stop :on-start :on-best :on-step :on-stop :progress?])

(defn flatten-piped-stages [stages parent-neigh]
  (vec (mapcat (fn [st]
                 (let [eff (merge (when parent-neigh {:neighborhood parent-neigh}) st)]
                   (if (= :piped (:strategy eff))
                     (do
                       (when-not (seq (:stages eff))
                         (throw (ex-info "Nested :piped stage requires non-empty :stages" {:stage eff})))
                       (when-let [bad-ks (seq (filter #(contains? st %) unsupported-nested-piped-keys))]
                         (throw (ex-info (str "Nested :piped stages do not support group-level "
                                              (vec bad-ks)
                                              "; place :stop and callbacks on leaf stages or the top-level :piped")
                                         {:unsupported-keys (vec bad-ks) :stage st})))
                       (flatten-piped-stages (:stages eff) (:neighborhood eff)))
                     [eff])))
               stages)))

(defn validate-positive-option!
  "Validates an optional positive finite numeric option (no-op when absent)."
  [opts k]
  (when (some? (get opts k))
    (let [v (get opts k)]
      (when-not (and (number? v) (Double/isFinite (double v)) (> (double v) 0.0))
        (throw (ex-info (str k " must be a finite number > 0") {k v}))))))

(defn- positive-number! [opts k]
  (validate-positive-option! opts k))

(defn- check-temp-range! [opts strict-lt?]
  (positive-number! opts :min-temp)
  (positive-number! opts :max-temp)
  (when (and (some? (:min-temp opts)) (some? (:max-temp opts)))
    (let [lo (double (:min-temp opts))
          hi (double (:max-temp opts))]
      (when (if strict-lt? (>= lo hi) (> lo hi))
        (throw (ex-info (if strict-lt?
                          ":min-temp must be strictly less than :max-temp for :parallel-tempering"
                          ":min-temp must be <= :max-temp")
                        {:min-temp (:min-temp opts) :max-temp (:max-temp opts)}))))))

(defn- validate-metropolis! [opts]
  (require-move! :metropolis (:neighborhood opts) :random)
  (positive-number! opts :temp))

(defn- validate-sa! [opts]
  (require-move! :simulated-annealing (:neighborhood opts) :random)
  (when (contains? opts :cooling)
    (let [c (:cooling opts)]
      (when-not (and (number? c) (Double/isFinite (double c)) (< 0.0 (double c) 1.0))
        (throw (ex-info ":cooling must be a finite number strictly in (0, 1)" {:cooling c})))))
  (check-temp-range! opts false))

(defn- validate-pt! [opts]
  (require-move! :parallel-tempering (:neighborhood opts) :random)
  (when (contains? opts :replicas)
    (let [r (:replicas opts)]
      (when-not (and (integer? r) (>= r 2))
        (throw (ex-info ":replicas must be an integer >= 2" {:replicas r})))))
  (when (contains? opts :replica-steps)
    (let [rs (:replica-steps opts)]
      (when-not (and (integer? rs) (pos? rs))
        (throw (ex-info ":replica-steps must be a positive integer" {:replica-steps rs})))))
  (check-temp-range! opts true))

(defn- validate-tabu! [opts]
  (require-move! :tabu (:neighborhood opts) :all)
  (api-tabu/make-tenure-fn (:tabu-size opts))
  (when (fn? (:tabu opts))
    (api-tabu/classify-tabu-fn (:tabu opts))))

(defn- validate-vnd! [opts]
  (let [neighs (:neighborhoods opts)]
    (when-not (seq neighs)
      (throw (ex-info "Strategy :vnd requires a non-empty :neighborhoods vector" {:opts opts})))
    (doseq [nb neighs] (require-move! :vnd nb :all))))

(declare validate-opts!)

(defn- validate-vns! [opts blocking? has-runtime-stop?]
  (let [neigh (:neighborhood opts)
        shaking (:shaking opts)
        ls-opts (merge (when neigh {:neighborhood neigh})
                       (or (:local-search opts) {:strategy :steepest-descent}))
        ls-strat (or (:strategy ls-opts) :random-descent)]
    (when-not (seq shaking)
      (throw (ex-info "Strategy :vns requires a non-empty :shaking vector of neighborhoods" {:opts opts})))
    (doseq [nb shaking] (require-move! :vns nb :random))
    (validate-opts! ls-opts (and blocking? (not has-runtime-stop?)))
    (when (#{:random-search :exhaustive} ls-strat)
      (throw (ex-info ":vns :local-search must be a local search strategy" {:local-search ls-opts})))))

(defn- validate-piped-stage! [blocking? has-runtime-stop? st]
  (let [st-strat (or (:strategy st) :random-descent)]
    (when (#{:random-search :exhaustive} st-strat)
      (throw (ex-info "Each stage in :piped must be a local search strategy" {:stage st})))
    (validate-opts! st (and blocking? (not has-runtime-stop?)))))

(defn- validate-piped! [opts blocking? has-runtime-stop?]
  (let [stages (:stages opts)]
    (when-not (seq stages)
      (throw (ex-info "Strategy :piped requires a non-empty :stages vector" {:opts opts})))
    (doseq [st (flatten-piped-stages stages (:neighborhood opts))]
      (validate-piped-stage! blocking? has-runtime-stop? st))))

(def ^:private strategy-validators
  {:random-descent (fn [opts _blocking? _has-rt?]
                     (require-move! :random-descent (:neighborhood opts) :random))
   :steepest-descent (fn [opts _blocking? _has-rt?]
                       (require-move! :steepest-descent (:neighborhood opts) :all))
   :metropolis (fn [opts _blocking? _has-rt?] (validate-metropolis! opts))
   :simulated-annealing (fn [opts _blocking? _has-rt?] (validate-sa! opts))
   :parallel-tempering (fn [opts _blocking? _has-rt?] (validate-pt! opts))
   :tabu (fn [opts _blocking? _has-rt?] (validate-tabu! opts))
   :vnd (fn [opts _blocking? _has-rt?] (validate-vnd! opts))
   :vns (fn [opts blocking? has-rt?] (validate-vns! opts blocking? has-rt?))
   :piped (fn [opts blocking? has-rt?] (validate-piped! opts blocking? has-rt?))
   :random-search (fn [_opts _blocking? _has-rt?] nil)
   :exhaustive (fn [opts _blocking? _has-rt?]
                 (when-not (contains? opts :solutions-seq)
                   (throw (ex-info "Strategy :exhaustive requires :solutions-seq" {:opts opts}))))})

(defn- validate-strategy-opts! [strategy opts blocking? has-runtime-stop?]
  ((get strategy-validators strategy) opts blocking? has-runtime-stop?))

(defn validate-opts!
  [opts blocking?]
  (when-not (map? opts)
    (throw (ex-info "Search options must be a map" {:opts opts})))
  (let [strategy (or (:strategy opts) :random-descent)
        stop-map (:stop opts)
        has-stop? (validate-stop-map! stop-map)
        has-runtime-stop? (boolean (:max-runtime stop-map))]
    (when-not (supported-strategies strategy)
      (throw (ex-info (str "Unknown :strategy " strategy)
                      {:strategy strategy :supported (vec supported-strategies)})))
    (when (and blocking?
               (contains? non-terminating-strategies strategy)
               (not has-stop?))
      (throw (ex-info (str "Blocking optimize requires :stop for non-terminating strategy " strategy
                           " (or use optimize-async to stop manually with stop!)")
                      {:strategy strategy})))
    (validate-strategy-opts! strategy opts blocking? has-runtime-stop?)
    true))
