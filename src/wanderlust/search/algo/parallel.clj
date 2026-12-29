(ns wanderlust.search.algo.parallel
  "Parallel searches: ParallelTempering and BasicParallelSearch."
  (:require [wanderlust.search.core :as sc]
            [wanderlust.search.algo.descent :as descent]
            [wanderlust.numeric :as num]
            [wanderlust.random :as rng]
            [jolt.fibers :as fibers]))

(defn- valid-temp? [t]
  (and (number? t) (> (double t) 0.0) (not (Double/isNaN (double t)))))

(defn- init-searches! [searches]
  (let [futs (mapv (fn [r]
                     (fibers/spawn
                      (fn []
                        (when-let [f (:init-fn (sc/search-config r))]
                          (f r)))))
                   searches)]
    (doseq [f futs] (fibers/join f))))

(defn- stop-live-searches! [searches]
  (doseq [s searches]
    (when-not (= :disposed (sc/status s))
      (try (sc/stop! s) (catch Throwable _ nil)))))

(defn- request-stop-searches! [searches]
  (doseq [s searches]
    (when-not (= :disposed (sc/status s))
      (sc/stop! s))))

(defn- dispose-live-searches! [searches]
  (doseq [s searches]
    (when-not (= :disposed (sc/status s))
      (sc/dispose! s))))

(defn- new-best-listener [parent update-fn]
  {:new-best-solution
   (fn [_child sol eval val]
     (locking (:lock @(:state parent))
       (update-fn parent sol eval val)))})

;; ---------------------------------------------------------------------------
;; ParallelTempering helpers
;; ---------------------------------------------------------------------------

(defn- replica-listener [parent]
  (new-best-listener
   parent
   (fn [p sol eval val]
     (sc/update-current-and-best-solution! p sol eval val)
     (when (sc/stop-criteria-satisfied? p)
       (sc/stop! p)))))

(defn- prepare-replica-round! [parent replicas replica-steps]
  (mapv (fn [r]
          (let [crit (sc/max-steps replica-steps)]
            (swap! (:state r) update :config assoc :parent-search parent)
            (sc/add-stop-criterion r crit)
            crit))
        replicas))

(defn- cleanup-replica-round! [replicas criteria]
  (doseq [[r crit] (map vector replicas criteria)]
    (when (= :idle (sc/status r))
      (sc/remove-stop-criterion r crit))))

(defn- run-replica-fiber! [replicas replica]
  (try
    (sc/start! replica)
    nil
    (catch Throwable t
      (stop-live-searches! replicas)
      t)))

(defn- accumulate-replica-moves! [parent replicas]
  (doseq [r replicas]
    (sc/inc-accepted! parent (max 0 (sc/num-accepted-moves r)))
    (sc/inc-rejected! parent (max 0 (sc/num-rejected-moves r)))))

(defn- run-replica-round! [parent replicas replica-steps]
  (let [criteria (prepare-replica-round! parent replicas replica-steps)
        futs (mapv (fn [r]
                     (fibers/spawn (fn [] (run-replica-fiber! replicas r))))
                   replicas)
        err (first (remove nil? (mapv fibers/join futs)))]
    (cleanup-replica-round! replicas criteria)
    (if err
      (throw err)
      (accumulate-replica-moves! parent replicas))))

(defn- swap-two-replicas! [r1 r2]
  (let [s1 (sc/current-solution r1)
        ev1 (sc/current-solution-evaluation r1)
        v1 (sc/current-solution-validation r1)
        s2 (sc/current-solution r2)
        ev2 (sc/current-solution-evaluation r2)
        v2 (sc/current-solution-validation r2)]
    (sc/set-current-solution! r1 s2 ev2 v2)
    (sc/set-current-solution! r2 s1 ev1 v1)))

(defn- accept-swap? [parent r1 r2]
  (let [e1 (sc/current-solution-evaluation r1)
        e2 (sc/current-solution-evaluation r2)
        delta (sc/compute-delta parent e2 e1)]
    (cond
      (and (some? delta) (num/compare-nonfinite? >= delta 0)) true
      (or (nil? e1) (nil? e2)) false
      :else
      (let [b1 (/ 1.0 (double (descent/temperature r1)))
            b2 (/ 1.0 (double (descent/temperature r2)))
            p (Math/exp (* (- b1 b2) (double delta)))]
        (< (rng/rand-double) p)))))

(defn- maybe-swap-replicas! [parent replicas i]
  (let [r1 (nth replicas i)
        r2 (nth replicas (inc i))]
    (when (accept-swap? parent r1 r2)
      (swap-two-replicas! r1 r2))))

(defn- swap-replicas! [parent replicas]
  (when (not= :terminating (sc/status parent))
    (let [swap-base (get-in @(:state parent) [:algo-state :swap-base] 0)]
      (loop [i swap-base]
        (when (< i (dec (count replicas)))
          (maybe-swap-replicas! parent replicas i)
          (recur (+ i 2))))
      (swap! (:state parent) assoc-in [:algo-state :swap-base] (- 1 swap-base)))))

(defn- pt-init! [replicas s]
  (sc/local-init! s)
  (init-searches! replicas))

(defn- pt-set-neighbourhood! [replicas _s n]
  (doseq [r replicas]
    (when-not (= :disposed (sc/status r))
      (descent/set-neighbourhood! r n))))

(defn- pt-set-current! [replicas _s sol]
  (doseq [r replicas]
    (when-not (= :disposed (sc/status r))
      (sc/set-current-solution! r (identity sol)))))

(defn- pt-step! [s]
  (let [cfg (sc/search-config s)]
    (run-replica-round! s (:replicas cfg) (:replica-steps cfg))
    (swap-replicas! s (:replicas cfg))
    (when (sc/stop-criteria-satisfied? s)
      (sc/stop! s))))

(defn- validate-pt-args!
  [{:keys [neighbourhood num-replicas min-temp max-temp metropolis-factory]}]
  (when (nil? neighbourhood)
    (throw (ex-info "Neighbourhood can not be null." {})))
  (when (or (nil? num-replicas) (<= num-replicas 0))
    (throw (ex-info "Error while creating parallel tempering algorithm: number of replicas should be > 0."
                    {:num-replicas num-replicas})))
  (when-not (valid-temp? min-temp)
    (throw (ex-info "Error while creating parallel tempering algorithm: minimum temperature should be > 0.0."
                    {:min-temp min-temp})))
  (when-not (valid-temp? max-temp)
    (throw (ex-info "Error while creating parallel tempering algorithm: maximum temperature should be > 0.0."
                    {:max-temp max-temp})))
  (when (>= (double min-temp) (double max-temp))
    (throw (ex-info "Error while creating parallel tempering algorithm: minimum temperature should be smaller than maximum temperature."
                    {:min-temp min-temp :max-temp max-temp})))
  (when (nil? metropolis-factory)
    (throw (ex-info "Error while creating parallel tempering algorithm: metropolis search factory cannot be null." {}))))

(defn- replica-temperatures [n min-temp max-temp]
  (vec (for [i (range n)]
         (if (= n 1)
           (double min-temp)
           (+ (double min-temp)
              (/ (* (double i) (- (double max-temp) (double min-temp)))
                 (double (dec n))))))))

(defn- make-replicas [problem neighbourhood temps metropolis-factory]
  (let [replicas (vec (map-indexed (fn [i t] (metropolis-factory problem neighbourhood t)) temps))]
    (when (some nil? replicas)
      (throw (ex-info "Metropolis search factory returned null." {})))
    replicas))

(defn- build-parallel-tempering
  [{:keys [name problem neighbourhood num-replicas min-temp max-temp metropolis-factory] :as cfg}]
  (validate-pt-args! cfg)
  (let [temps (replica-temperatures num-replicas min-temp max-temp)
        replicas (make-replicas problem neighbourhood temps metropolis-factory)
        parent (sc/make-search
                problem name
                {:kind :neighbourhood
                 :neighbourhood neighbourhood
                 :replicas replicas
                 :temperatures temps
                 :replica-steps 500
                 :init-fn (fn [s] (pt-init! replicas s))
                 :set-neighbourhood-hook (fn [s n] (pt-set-neighbourhood! replicas s n))
                 :set-current-hook (fn [s sol] (pt-set-current! replicas s sol))
                 :dispose-fn (fn [_s] (dispose-live-searches! replicas))
                 :step-fn pt-step!})]
    (doseq [r replicas]
      (sc/add-search-listener r (replica-listener parent)))
    parent))

;; Seven-argument arity is the public constructor API.
#_{:jolt-metrics/ignore [:params]}
(defn parallel-tempering
  ([problem neighbourhood num-replicas min-temp max-temp]
   (parallel-tempering "ParallelTempering" problem neighbourhood num-replicas
                       min-temp max-temp (fn [p n t] (descent/metropolis-search p n t))))
  ([problem neighbourhood num-replicas min-temp max-temp metropolis-factory]
   (parallel-tempering "ParallelTempering" problem neighbourhood num-replicas
                       min-temp max-temp metropolis-factory))
  ([name problem neighbourhood num-replicas min-temp max-temp metropolis-factory]
   (build-parallel-tempering
    {:name name :problem problem :neighbourhood neighbourhood
     :num-replicas num-replicas :min-temp min-temp :max-temp max-temp
     :metropolis-factory metropolis-factory})))

(defn set-replica-steps! [search steps]
  (sc/assert-idle search "Cannot set replica steps.")
  (when-not (and (integer? steps) (> steps 0))
    (throw (ex-info "Number of replica steps in parallel tempering should be strictly positive."
                    {:steps steps})))
  (sc/set-search-config! search :replica-steps steps "Cannot set replica steps."))

(defn replica-steps [search] (:replica-steps (sc/search-config search)))
(defn replicas [search] (:replicas (sc/search-config search)))

;; ---------------------------------------------------------------------------
;; BasicParallelSearch
;; ---------------------------------------------------------------------------

(defn- basic-sub-listener [parent]
  (assoc (new-best-listener parent (fn [p sol eval val] (sc/update-best-solution! p sol eval val)))
         :search-started
         (fn [sub]
           (when (= :terminating (sc/status parent))
             (sc/stop! sub)))))

(defn- run-subsearch-fiber! [subs sub]
  (try
    (sc/start! sub)
    nil
    (catch Throwable t
      (stop-live-searches! subs)
      t)))

(defn- run-subsearches! [subs]
  (let [futs (mapv (fn [sub]
                     (fibers/spawn (fn [] (run-subsearch-fiber! subs sub))))
                   subs)
        results (mapv fibers/join futs)]
    (first (remove nil? results))))

(defn- basic-parallel-init! [s]
  (let [subs (:searches (sc/search-config s))]
    (when (empty? subs)
      (throw (ex-info "Cannot initialize basic parallel search: no subsearches added for concurrent execution." {})))
    (init-searches! subs)))

(defn- basic-parallel-step! [s]
  (let [subs (:searches (sc/search-config s))]
    (when (empty? subs)
      (throw (ex-info "Cannot run basic parallel search: no subsearches added." {})))
    (doseq [sub subs]
      (swap! (:state sub) update :config assoc :parent-search s))
    (if-let [err (run-subsearches! subs)]
      (throw err)
      (sc/stop! s))))

(defn basic-parallel-search
  ([problem] (basic-parallel-search "BasicParallelSearch" problem))
  ([name problem]
   (sc/make-search
    problem name
    {:kind :plain
     :searches []
     :sub-listeners []
     :init-fn basic-parallel-init!
     :on-stop-fn (fn [s] (request-stop-searches! (:searches (sc/search-config s))))
     :dispose-fn (fn [s] (dispose-live-searches! (:searches (sc/search-config s))))
     :step-fn basic-parallel-step!})))

(defn add-search!
  "Adds a subsearch for parallel execution. Both searches must be idle and
   solve the same problem."
  [parallel-search sub]
  (sc/assert-idle parallel-search "Cannot add search to basic parallel search algorithm.")
  (when-not (= (sc/search-problem sub) (sc/search-problem parallel-search))
    (throw (ex-info "Cannot add search to basic parallel search algorithm (does not solve the same problem)." {})))
  (let [listener (basic-sub-listener parallel-search)]
    (sc/add-search-listener sub listener)
    (swap! (:state parallel-search)
           (fn [st]
             (update-in st [:config]
                        (fn [cfg]
                          (-> cfg
                              (update :searches conj sub)
                              (update :sub-listeners conj listener))))))
    parallel-search))

(defn- remove-at [coll idx]
  (into (subvec coll 0 idx) (subvec coll (inc idx))))

(defn- remove-search-state [parallel-search sub removed?]
  (let [subs (get-in @(:state parallel-search) [:config :searches])
        listeners (get-in @(:state parallel-search) [:config :sub-listeners])
        idx (first (keep-indexed (fn [i x] (when (= x sub) i)) subs))]
    (when (some? idx)
      (reset! removed? true)
      (let [listener (nth listeners idx)]
        (when (and listener (not= :disposed (sc/status sub)))
          (sc/remove-search-listener sub listener)))
      (swap! (:state parallel-search)
             update :config
             (fn [cfg]
               (assoc cfg
                      :searches (remove-at subs idx)
                      :sub-listeners (remove-at listeners idx)))))))

(defn remove-search!
  [parallel-search sub]
  (sc/assert-idle parallel-search "Cannot remove search from basic parallel search algorithm.")
  (let [removed? (atom false)]
    (remove-search-state parallel-search sub removed?)
    @removed?))

(defn searches [parallel-search]
  (:searches (sc/search-config parallel-search)))
