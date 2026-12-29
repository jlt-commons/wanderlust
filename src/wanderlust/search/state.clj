(ns wanderlust.search.state
  "Search construction, state accessors, listeners, stop-criterion registration,
   solution updates, and neighbourhood move helpers."
  (:require [wanderlust.protocols :as p]
            [wanderlust.problem :as pr]
            [wanderlust.evaluation :as ev]
            [wanderlust.validation :as v]
            [wanderlust.numeric :as num]
            [wanderlust.search.cache :as cache]
            [wanderlust.search.metrics :as m]
            [wanderlust.search.stop :as stop]
            [wanderlust.util :as util]))

;; ---------------------------------------------------------------------------
;; Search construction
;; ---------------------------------------------------------------------------

(def ^:private next-search-id (atom 0))

(defn- fresh-id []
  (swap! next-search-id inc))

(def ^:private initial-search-state
  {:status :idle
   :config {}
   :listeners []
   :stop-criteria []
   :stop-criterion-check-period 1000
   :best-solution nil :best-evaluation nil :best-validation nil
   :current-solution nil :current-evaluation nil :current-validation nil
   :num-accepted-moves 0 :num-rejected-moves 0
   :start-time -1 :stop-time -1 :steps -1
   :last-improvement-time -1 :steps-without-improvement -1
   :min-delta util/invalid-delta
   :improvement-during-current-step? false
   :algo-state {}
   :run-count 0})

(defn- initial-state [problem name kind config]
  (assoc initial-search-state
         :problem problem :name name :kind kind
         :config (merge {:kind kind} config)
         :lock (Object.)))

(defrecord Search [state id name])

(defn make-search
  "Creates a generic Search record. config supports:
   :step-fn (fn [search]), :init-fn (fn [search]), :stopped-fn (fn [search]),
   :dispose-fn (fn [search]), :on-stop-fn (fn [search]), :cache,
   :after-accept-fn (fn [search new-solution move]), :set-current-hook,
   :parent-search."
  ([problem] (make-search problem "Search" {}))
  ([problem name] (make-search problem name {}))
  ([problem name config]
   (when (nil? problem)
     (throw (ex-info "Error while creating search: problem can not be null." {})))
   (let [id (fresh-id)]
     (->Search (atom (initial-state problem name (:kind config) config)) id name))))

(declare assert-idle search-config)

(defn set-search-config! [search k v msg]
  (assert-idle search msg)
  (swap! (:state search) update :config assoc k v)
  search)

(defn update-search-config! [search {:keys [k v msg hook-key]}]
  (assert-idle search msg)
  (swap! (:state search) update :config assoc k v)
  (when-let [hook (get (search-config search) hook-key)]
    (hook search v))
  search)

(defn search-problem [search] (:problem @(:state search)))
(defn search-kind [search] (:kind @(:state search)))
(defn search-config [search] (:config @(:state search)))
(defn search-name [search] (:name search))
(defn search-id [search] (:id search))
(defn status [search] (:status @(:state search)))

(defn assert-idle
  ([search msg]
   (when-not (= :idle (status search))
     (throw (ex-info (or msg "Search is not idle.") {:status (status search)})))))
(defn search-status [search] (status search))

(defn listener-fn [search key]
  (get (search-config search) key))

(defn split-ms [ms]
  (let [ms (long ms)
        days (quot ms 86400000)
        rem1 (mod ms 86400000)
        hours (quot rem1 3600000)
        rem2 (mod rem1 3600000)
        minutes (quot rem2 60000)
        rem3 (mod rem2 60000)
        seconds (quot rem3 1000)
        millis (mod rem3 1000)]
    {:days days :hours hours :minutes minutes :seconds seconds :millis millis}))

(defn best-solution [search] (:best-solution @(:state search)))
(defn best-solution-evaluation [search] (:best-evaluation @(:state search)))
(defn best-solution-validation [search] (:best-validation @(:state search)))
(defn current-solution [search] (:current-solution @(:state search)))
(defn current-solution-evaluation [search] (:current-evaluation @(:state search)))
(defn current-solution-validation [search] (:current-validation @(:state search)))

(defn num-accepted-moves [search]
  (let [st @(:state search)]
    (if (= :initializing (:status st))
      util/invalid-move-count
      (:num-accepted-moves st))))

(defn num-rejected-moves [search]
  (let [st @(:state search)]
    (if (= :initializing (:status st))
      util/invalid-move-count
      (:num-rejected-moves st))))

;; ---------------------------------------------------------------------------
;; Listener notification and registration
;; ---------------------------------------------------------------------------

(defn fire!
  [search key & args]
  (doseq [l (:listeners @(:state search))]
    (when-let [f (get l key)]
      (apply f (concat [search] args)))))

(defn add-search-listener [search listener]
  (assert-idle search "Cannot add search listener.")
  (swap! (:state search) update :listeners conj listener)
  search)

(defn- remove-equal! [search key item]
  (let [removed? (atom false)]
    (swap! (:state search)
           (fn [st]
             (let [items (get st key)
                   items' (vec (remove #(= % item) items))]
               (reset! removed? (not= (count items) (count items')))
               (assoc st key items'))))
    @removed?))

(defn remove-search-listener [search listener]
  (assert-idle search "Cannot remove search listener.")
  (remove-equal! search :listeners listener))

(defn clear-search-listeners [search]
  (assert-idle search "Cannot clear search listeners.")
  (swap! (:state search) assoc :listeners [])
  search)

(defn add-stop-criterion [search criterion]
  (assert-idle search "Cannot add stop criterion.")
  ;; verify compatibility by calling on idle search (safe)
  (stop/search-should-stop? criterion search)
  (swap! (:state search) update :stop-criteria conj criterion)
  search)

(defn remove-stop-criterion [search criterion]
  (assert-idle search "Cannot remove stop criterion.")
  (remove-equal! search :stop-criteria criterion))

(defn clear-stop-criteria [search]
  (assert-idle search "Cannot clear stop criteria.")
  (swap! (:state search) assoc :stop-criteria [])
  search)

(defn set-stop-criterion-check-period
  ([search period] (set-stop-criterion-check-period search period :ms))
  ([search period unit]
   (assert-idle search "Cannot modify stop criterion check period.")
   (let [ms (m/time-unit->ms period unit)]
     (when (<= ms 0)
       (throw (ex-info "Stop criterion check period must be strictly positive." {:period period :unit unit})))
     (swap! (:state search) assoc :stop-criterion-check-period ms))
   search))

(defn stop-criteria-satisfied? [search]
  (let [cs (:stop-criteria @(:state search))]
    (boolean (some #(stop/search-should-stop? % search) cs))))

;; ---------------------------------------------------------------------------
;; Best/current solution updates
;; ---------------------------------------------------------------------------

(defn compute-delta
  "Amount of improvement of current-evaluation over previous-evaluation."
  [search cur-eval prev-eval]
  (let [minimizing? (pr/problem-minimizing? (:problem @(:state search)))
        cur (ev/evaluation-value cur-eval)
        prev (ev/evaluation-value prev-eval)]
    (num/improvement minimizing? cur prev)))

(defn- positive-delta? [d]
  (and (some? d) (num/compare-nonfinite? > d 0)))

(defn- record-best!
  [search {:keys [sol evaluation validation delta]}]
  (let [now (m/now-ms)]
    (swap! (:state search)
           (fn [s]
             (cond-> (assoc s
                            :best-solution sol
                            :best-evaluation evaluation
                            :best-validation validation
                            :improvement-during-current-step? true
                            :last-improvement-time now)
               (and delta (or (= (:min-delta s) util/invalid-delta)
                              (num/compare-nonfinite? < delta (:min-delta s))))
               (assoc :min-delta delta))))
    (fire! search :new-best-solution sol evaluation validation)
    true))

(defn update-best-solution!
  "Updates best solution if valid and better. Three-arity validates/evaluates."
  ([search sol]
   (let [val (pr/problem-validate (:problem @(:state search)) sol)]
     (if (v/passed? val)
       (let [evaluation (pr/problem-evaluate (:problem @(:state search)) sol)]
         (update-best-solution! search sol evaluation val))
       false)))
  ([search sol evaluation validation]
   (if-not (v/passed? validation)
     false
     (let [st @(:state search)
           has-best? (some? (:best-solution st))
           delta (when has-best?
                   (compute-delta search evaluation (:best-evaluation st)))
           better? (or (not has-best?) (positive-delta? delta))]
       (if better?
         (record-best! search {:sol sol :evaluation evaluation
                               :validation validation :delta delta})
         false)))))

(defn update-current-solution!
  "Stores current solution with provided evaluation/validation and fires
   new-current-solution listeners."
  ([search sol]
   (let [problem (:problem @(:state search))]
     (update-current-solution! search sol
                               (pr/problem-evaluate problem sol)
                               (pr/problem-validate problem sol))))
  ([search sol evaluation validation]
   (swap! (:state search)
          (fn [st]
            (cond-> (assoc st
                           :current-solution sol
                           :current-evaluation evaluation
                           :current-validation validation)
              (:cache (:config st)) (assoc :cache-cleared true))))
   (let [c (:cache (search-config search))]
     (when c (cache/clear-cache! c)))
   (fire! search :new-current-solution sol evaluation validation)
   search))

(defn update-current-and-best-solution!
  "Updates current always and best when valid/better. Returns whether best updated."
  ([search sol]
   (let [problem (:problem @(:state search))
         evaluation (pr/problem-evaluate problem sol)
         validation (pr/problem-validate problem sol)]
     (update-current-and-best-solution! search sol evaluation validation)))
  ([search sol evaluation validation]
   ;; match source order: update current first, then try best
   (update-current-solution! search sol evaluation validation)
   (update-best-solution! search sol evaluation validation)))

(defn generate-random-initial-solution!
  [search]
  (when (some? (current-solution search))
    (throw (ex-info "Cannot set random initial solution in local search: current solution is already set." {})))
  (update-current-and-best-solution! search
                                     (pr/problem-random-solution (:problem @(:state search)))))

(defn local-init!
  "Initializes a local search, generating a random initial solution when none
   is set, and resets neighbour counters."
  [search]
  (let [st @(:state search)]
    (when (nil? (:current-solution st))
      (generate-random-initial-solution! search)))
  (when (= :neighbourhood (:kind (search-config search)))
    (swap! (:state search) assoc :num-accepted-moves 0 :num-rejected-moves 0))
  (when-let [f (:after-init-fn (search-config search))]
    (f search)))

(defn set-current-solution!
  "Public setter for a local search's current solution; only allowed while idle.
   One arity evaluates and validates; three arity takes precomputed values."
  ([search sol]
   (assert-idle search "Cannot set current solution.")
   (when (nil? sol)
     (throw (ex-info "Cannot set current solution: received null." {})))
   (let [problem (:problem @(:state search))]
     (update-current-and-best-solution! search sol
                                        (pr/problem-evaluate problem sol)
                                        (pr/problem-validate problem sol)))
   (when-let [hook (:set-current-hook (search-config search))]
     (hook search sol))
   search)
  ([search sol evaluation validation]
   (assert-idle search "Cannot set current solution.")
   (when (or (nil? sol) (nil? evaluation) (nil? validation))
     (throw (ex-info "Cannot set current solution: solution, evaluation and validation can not be null." {})))
   (update-current-and-best-solution! search sol evaluation validation)
   (when-let [hook (:set-current-hook (search-config search))]
     (hook search sol))
   search))

;; ---------------------------------------------------------------------------
;; Move evaluation/validation with optional cache
;; ---------------------------------------------------------------------------

(defn- with-move-cache [search move {:keys [get-fn put-fn compute-fn]}]
  (let [c (:cache (search-config search))
        cached (when c (get-fn c move))]
    (if (some? cached)
      cached
      (let [v (compute-fn @(:state search))]
        (when c (put-fn c move v))
        v))))

(defn evaluate-move
  [search move]
  (with-move-cache
   search move
   {:get-fn cache/get-cached-move-evaluation
    :put-fn cache/cache-move-evaluation!
    :compute-fn (fn [st]
                  (pr/evaluate-move (:problem st) move
                                    (:current-solution st) (:current-evaluation st)))}))

(defn validate-move
  [search move]
  (with-move-cache
   search move
   {:get-fn cache/get-cached-move-validation
    :put-fn cache/cache-move-validation!
    :compute-fn (fn [st]
                  (pr/validate-move (:problem st) move
                                    (:current-solution st) (:current-validation st)))}))

(defn improving-evaluation?
  "True when evaluation would improve on the current solution, or when the
   current solution is invalid."
  [search evaluation]
  (or (not (v/passed? (current-solution-validation search)))
      (positive-delta? (compute-delta search evaluation
                                      (current-solution-evaluation search)))))

(defn is-improvement?
  [search move]
  (and (some? move)
       (v/passed? (validate-move search move))
       (improving-evaluation? search (evaluate-move search move))))

;; ---------------------------------------------------------------------------
;; Neighbourhood search helpers
;; ---------------------------------------------------------------------------

(defn- candidate-for [search move cur-eval cur-valid?]
  (let [val (validate-move search move)]
    (when (v/passed? val)
      (let [e (evaluate-move search move)
            d (compute-delta search e cur-eval)]
        {:move move :delta d :eval e :val val
         :improving? (or (not cur-valid?) (positive-delta? d))}))))

(defn- better-candidate? [candidate chosen require-improvement?]
  (and (some? candidate)
       (or (nil? chosen)
           (num/compare-nonfinite? > (:delta candidate) (:delta chosen)))
       (or (not require-improvement?) (:improving? candidate))))

(defn- scan-best-move [ctx moves]
  (let [{:keys [search require-improvement? first-improvement? filters cur-eval cur-valid?]} ctx]
    (loop [ms (seq moves)
           chosen nil]
      (if (or (nil? ms)
              (and first-improvement? chosen (:improving? chosen)))
        chosen
        (let [m (first ms)
              candidate (when (every? #(% m) filters)
                          (candidate-for search m cur-eval cur-valid?))]
          (recur (next ms)
                 (if (better-candidate? candidate chosen require-improvement?)
                   candidate
                   chosen)))))))

(defn- cache-chosen-move! [search chosen]
  (when (and chosen (:cache (search-config search)))
    (cache/cache-move-evaluation! (:cache (search-config search)) (:move chosen) (:eval chosen))
    (cache/cache-move-validation! (:cache (search-config search)) (:move chosen) (:val chosen)))
  chosen)

#_{:jolt-metrics/ignore [:params]}
(defn get-best-move
  "Returns the best valid move among moves. require-improvement? restricts to
   improving moves; accept-first-improvement? returns the first improving
   admissible move if any (else the best admissible move). filters are predicates
   applied before validation."
  ([search moves require-improvement?]
   (get-best-move search moves require-improvement? false []))
  ([search moves require-improvement? first-improvement?]
   (get-best-move search moves require-improvement? first-improvement? []))
  ([search moves require-improvement? first-improvement? filters]
   (let [ctx {:search search
              :require-improvement? require-improvement?
              :first-improvement? first-improvement?
              :filters filters
              :cur-eval (current-solution-evaluation search)
              :cur-valid? (v/passed? (current-solution-validation search))}
         chosen (scan-best-move ctx moves)]
     (cache-chosen-move! search chosen)
     (:move chosen))))

(defn inc-accepted! [search n]
  (swap! (:state search) update :num-accepted-moves + n))
(defn inc-rejected! [search n]
  (swap! (:state search) update :num-rejected-moves + n))

(defn accept-move!
  "Validates and applies move to current solution; on valid move updates current
   and best solutions, increments accepted counter, clears cache and fires
   listeners. Returns true if accepted."
  [search move]
  (let [val (validate-move search move)]
    (if (v/passed? val)
      (let [e (evaluate-move search move)
            prev-sol (current-solution search)
            new-sol (p/apply-move move prev-sol)]
        (update-current-and-best-solution! search new-sol e val)
        (inc-accepted! search 1)
        (when-let [hook (:after-accept-fn (search-config search))]
          (hook search new-sol move prev-sol))
        true)
      false)))

(defn reject-move!
  [search move]
  (inc-rejected! search 1))

(defn random-search-step! [search]
  (let [problem (:problem @(:state search))
        sol (pr/problem-random-solution problem)]
    (update-best-solution! search sol)))
