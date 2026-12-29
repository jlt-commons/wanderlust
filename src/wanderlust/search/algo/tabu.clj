(ns wanderlust.search.algo.tabu
  "Tabu search, first-best-admissible tabu search, and full-solution tabu memory."
  (:require [wanderlust.search.core :as sc]
            [wanderlust.protocols :as p]
            [wanderlust.validation :as v]
            [wanderlust.util :as util]
            [wanderlust.random :as rng]
            [wanderlust.evaluation :as ev]
            [wanderlust.numeric :as num]))

(defprotocol TabuMemory
  (is-tabu? [memory move solution] "True if move is forbidden for the current solution.")
  (register-visited! [memory visited-solution applied-move] "Registers a newly visited solution.")
  (clear-tabu-memory! [memory] "Clears the memory."))

(defprotocol TransitionTabuMemory
  "Optional extension receiving both previous and new solutions on an accepted move."
  (register-transition! [memory new-solution applied-move prev-solution]))

(defrecord FullTabuMemory [q]
  TabuMemory
  (is-tabu? [_ move solution]
    (let [new-sol (p/apply-move move solution)]
      (util/flq-contains? q new-sol)))
  (register-visited! [_ visited-solution _applied-move]
    (util/flq-add q visited-solution))
  (clear-tabu-memory! [_]
    (util/flq-clear! q)))

(defn full-tabu-memory
  "Creates a full-solution tabu memory of the given strictly positive size."
  [size]
  (when-not (and (integer? size) (> size 0))
    (throw (ex-info "Tabu memory size should be > 0." {:size size})))
  (->FullTabuMemory (util/fast-limited-queue size)))

(defn- aspirates-move? [search move val]
  (and (v/passed? val)
       (or (nil? (sc/best-solution-evaluation search))
           (let [e (sc/evaluate-move search move)
                 best-e (sc/best-solution-evaluation search)]
             (and (number? (ev/evaluation-value e))
                  (num/compare-nonfinite? > (sc/compute-delta search e best-e) 0))))))

(defn tabu-aspirated?
  "Aspiration criterion: valid move that would improve the best known solution.
   When no valid best solution exists yet, any valid move is aspirated."
  [search move]
  (aspirates-move? search move (sc/validate-move search move)))

(defn- tabu-filter [search memory]
  (fn [move]
    (let [sol (sc/current-solution search)]
      (or (not (is-tabu? memory move sol))
          (tabu-aspirated? search move)))))

(defn- register-solution-visited! [s sol]
  (when-let [mem (:tabu-memory (sc/search-config s))]
    (register-visited! mem sol nil)))

(defn- register-tabu-transition! [s new-sol move prev-sol]
  (when-let [mem (:tabu-memory (sc/search-config s))]
    (if (satisfies? TransitionTabuMemory mem)
      (register-transition! mem new-sol move prev-sol)
      (register-visited! mem new-sol move))))

(defn- tabu-step! [s]
  (let [cfg (sc/search-config s)
        mem (:tabu-memory cfg)
        n (:neighbourhood cfg)
        moves (p/all-moves n (sc/current-solution s))
        filter-fn (tabu-filter s mem)
        first-imp? (:first-improvement? cfg)
        m (if first-imp?
            (sc/get-best-move s (rng/shuffle (vec moves)) false true [filter-fn])
            (sc/get-best-move s moves false false [filter-fn]))]
    (if (some? m)
      (sc/accept-move! s m)
      (sc/stop! s))))

(defn- build-tabu-search
  [{:keys [name problem neighbourhood memory first-improvement?]}]
  (when (nil? neighbourhood)
    (throw (ex-info "Neighbourhood can not be null." {})))
  (when (nil? memory)
    (throw (ex-info "Error while creating tabu search: tabu memory can not be null." {})))
  (sc/make-search
   problem name
   {:kind :neighbourhood
    :neighbourhood neighbourhood
    :tabu-memory memory
    :first-improvement? first-improvement?
    :init-fn (fn [s] (sc/local-init! s))
    :after-init-fn (fn [s]
                     (when (sc/current-solution s)
                       (register-solution-visited! s (sc/current-solution s))))
    :set-current-hook register-solution-visited!
    :after-accept-fn register-tabu-transition!
    :step-fn tabu-step!}))

(defn tabu-search
  ([problem neighbourhood memory]
   (tabu-search "TabuSearch" problem neighbourhood memory))
  ([name problem neighbourhood memory]
   (build-tabu-search {:name name :problem problem :neighbourhood neighbourhood
                       :memory memory :first-improvement? false})))

(defn first-best-admissible-tabu-search
  ([problem neighbourhood memory]
   (first-best-admissible-tabu-search "FirstBestAdmissibleTabuSearch" problem neighbourhood memory))
  ([name problem neighbourhood memory]
   (build-tabu-search {:name name :problem problem :neighbourhood neighbourhood
                       :memory memory :first-improvement? true})))

(defn clear-search-tabu-memory! [search]
  (when-let [mem (:tabu-memory (sc/search-config search))]
    (clear-tabu-memory! mem))
  search)

(defn search-tabu-memory [search]
  (:tabu-memory (sc/search-config search)))

(defn set-search-tabu-memory! [search memory]
  (when (nil? memory)
    (throw (ex-info "Error while setting tabu memory in tabu search: received null." {})))
  (sc/set-search-config! search :tabu-memory memory "Cannot set tabu memory."))
