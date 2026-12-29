(ns wanderlust.search.algo.vns
  "Variable neighbourhood descent, reduced variable neighbourhood search,
   and variable neighbourhood search."
  (:require [wanderlust.search.core :as sc]
            [wanderlust.protocols :as p]
            [wanderlust.validation :as v]))

(defn- validate-neighbourhoods [neighs label]
  (when (nil? neighs)
    (throw (ex-info (str label " can not be null.") {})))
  (let [v (vec neighs)]
    (when (empty? v)
      (throw (ex-info (str label " can not be empty.") {})))
    (when (some nil? v)
      (throw (ex-info (str label " can not contain any null elements.") {})))
    v))

(defn- set-algo [search key val]
  (swap! (:state search) assoc-in [:algo-state key] val))

(defn- get-algo [search key default]
  (get-in @(:state search) [:algo-state key] default))

(defn set-neighbourhoods!
  [search neighs]
  (sc/assert-idle search "Cannot set list of neighbourhoods.")
  (let [v (validate-neighbourhoods neighs "Can not set neighbourhoods: neighbourhood list")]
    (sc/update-search-config! search {:k :neighbourhoods
                                      :v v
                                      :msg "Cannot set list of neighbourhoods."
                                      :hook-key :set-neighbourhoods-hook})))

(defn neighbourhoods [search] (:neighbourhoods (sc/search-config search)))

;; ---------------------------------------------------------------------------
;; Variable neighbourhood descent
;; ---------------------------------------------------------------------------

(defn- vnd-step! [s]
  (let [neighs (:neighbourhoods (sc/search-config s))
        k (get-algo s :k 0)]
    (if (>= k (count neighs))
      (sc/stop! s)
      (let [neigh (nth neighs k)
            moves (p/all-moves neigh (sc/current-solution s))
            m (sc/get-best-move s moves true)]
        (if (some? m)
          (do (sc/accept-move! s m)
              (set-algo s :k 0))
          (set-algo s :k (inc k)))))))

(defn variable-neighbourhood-descent
  ([problem neighs]
   (variable-neighbourhood-descent problem neighs {}))
  ([problem neighs opts]
   (let [v (validate-neighbourhoods neighs "Error while creating VND: list of neighbourhoods")]
     (sc/make-search problem (or (:name opts) "VariableNeighbourhoodDescent")
                     {:kind :neighbourhood
                      :neighbourhoods v
                      :init-fn (fn [s] (set-algo s :k 0) (sc/local-init! s))
                      :step-fn vnd-step!}))))

;; ---------------------------------------------------------------------------
;; Reduced variable neighbourhood search
;; ---------------------------------------------------------------------------

(defn- rvns-next-neighbour! [s cfg n k]
  (if (or (:cycle-neighbourhoods cfg) (< k (dec n)))
    (set-algo s :k (mod (inc k) n))
    (sc/stop! s)))

(defn- rvns-step! [s]
  (let [cfg (sc/search-config s)
        neighs (:neighbourhoods cfg)
        n (count neighs)
        k (get-algo s :k 0)
        neigh (nth neighs k)
        move (p/random-move neigh (sc/current-solution s))]
    (if (some? move)
      (if (sc/is-improvement? s move)
        (do (sc/accept-move! s move) (set-algo s :k 0))
        (do (sc/reject-move! s move) (rvns-next-neighbour! s cfg n k)))
      (rvns-next-neighbour! s cfg n k))))

(defn reduced-variable-neighbourhood-search
  ([problem neighs]
   (reduced-variable-neighbourhood-search problem neighs {}))
  ([problem neighs opts]
   (let [opts (if (boolean? opts) {:cycle-neighbourhoods opts} (or opts {}))
         v (validate-neighbourhoods neighs "Error while creating RVNS: list of neighbourhoods")]
     (sc/make-search problem (or (:name opts) "ReducedVariableNeighbourhoodSearch")
                     {:kind :neighbourhood
                      :neighbourhoods v
                      :cycle-neighbourhoods (if (contains? opts :cycle-neighbourhoods)
                                              (boolean (:cycle-neighbourhoods opts))
                                              true)
                      :init-fn (fn [s] (set-algo s :k 0) (sc/local-init! s))
                      :step-fn rvns-step!}))))

(defn set-cycle-neighbourhoods! [search cycle?]
  (sc/assert-idle search "Cannot modify cycling behaviour while running.")
  (sc/set-search-config! search :cycle-neighbourhoods (boolean cycle?)
                         "Cannot modify cycling behaviour while running."))

;; ---------------------------------------------------------------------------
;; Variable neighbourhood search
;; ---------------------------------------------------------------------------

(defn get-local-search-factory [search]
  (:local-search-factory (sc/search-config search)))

(defn set-local-search-factory! [search factory]
  (when (nil? factory)
    (throw (ex-info "Cannot set local search factory in VNS: received null." {})))
  (swap! (:state search) update :config assoc :local-search-factory factory)
  search)

(defn- run-child-local-search [parent ls shaked]
  ;; configure parent link so child stops when parent terminates or satisfies stop criteria
  (swap! (:state ls) update :config assoc :parent-search parent)
  (sc/set-current-solution! ls (:sol shaked) (:eval shaked) (:val shaked))
  (try
    (sc/start! ls)
    (finally
      (when (not= :disposed (sc/status ls))
        (sc/dispose! ls))))
  {:solution (sc/best-solution ls)
   :evaluation (sc/best-solution-evaluation ls)
   :validation (sc/best-solution-validation ls)})

(defn- shake-state [search shake-move {:keys [sol eval val]}]
  (if (some? shake-move)
    {:sol (p/apply-move shake-move sol)
     :eval (sc/evaluate-move search shake-move)
     :val (sc/validate-move search shake-move)}
    {:sol sol :eval eval :val val}))

(defn- vns-improved? [search {:keys [solution evaluation validation]}]
  (and (some? solution)
       (v/passed? validation)
       (sc/improving-evaluation? search evaluation)))

(defn- record-vns-result! [search s {:keys [solution evaluation validation] :as result}]
  (if (vns-improved? search result)
    (do (sc/inc-accepted! search 1)
        (sc/update-current-and-best-solution! search solution evaluation validation)
        (set-algo search :s 0))
    (do (sc/inc-rejected! search 1)
        (set-algo search :s (inc s)))))

(defn- vns-step! [search]
  (let [cfg (sc/search-config search)
        neighs (:neighbourhoods cfg)
        n (count neighs)
        s (let [cur (get-algo search :s 0)] (if (>= cur n) 0 cur))
        factory (:local-search-factory cfg)
        problem (:problem @(:state search))
        cur-sol (sc/current-solution search)
        cur-eval (sc/current-solution-evaluation search)
        cur-val (sc/current-solution-validation search)
        neigh (nth neighs s)
        shake-move (p/random-move neigh cur-sol)]
    (if (and (some? shake-move)
             (not (v/passed? (sc/validate-move search shake-move))))
      (do (sc/inc-rejected! search 1)
          (set-algo search :s (inc s)))
      (let [shaked (shake-state search shake-move
                                {:sol cur-sol :eval cur-eval :val cur-val})
            result (run-child-local-search search (factory problem) shaked)]
        (record-vns-result! search s result)))))

(defn- resolve-ls-factory [local-search]
  (cond
    (fn? local-search) local-search
    (and (map? local-search) (:factory local-search)) (:factory local-search)
    (and (map? local-search) (contains? local-search :neighborhoods))
    (fn [p] (variable-neighbourhood-descent p (:neighborhoods local-search)))
    (sequential? local-search)
    (fn [p] (variable-neighbourhood-descent p local-search))
    :else (throw (ex-info "Error while creating VNS: invalid local search definition"
                          {:local-search local-search}))))

(defn variable-neighbourhood-search
  ([problem shaking-neighs local-search]
   (variable-neighbourhood-search "VariableNeighbourhoodSearch" problem shaking-neighs local-search))
  ([name problem shaking-neighs local-search]
   (let [shaking (validate-neighbourhoods shaking-neighs "Error while creating VNS: shaking neighbourhoods")
         factory (resolve-ls-factory local-search)]
     (when (nil? factory)
       (throw (ex-info "Can not create variable neighbourhood search: local search factory can not be null." {})))
     (sc/make-search problem name
                     {:kind :neighbourhood
                      :neighbourhoods shaking
                      :local-search-factory factory
                      :init-fn (fn [s] (set-algo s :s 0) (sc/local-init! s))
                      :step-fn (fn [s] (vns-step! s))}))))
