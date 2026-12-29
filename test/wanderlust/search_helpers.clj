(ns wanderlust.search-helpers
  "Shared fixtures for search and algorithm tests (ported search test stubs)."
  (:require [wanderlust.subset.problem :as sp]
            [wanderlust.subset.solution :as ss]
            [wanderlust.subset.neighborhood :as sn]
            [wanderlust.objective :as obj]
            [wanderlust.constraint :as c]
            [wanderlust.evaluation :as ev]
            [wanderlust.validation :as v]
            [wanderlust.search.core :as sc]
            [wanderlust.protocols :as p]))

(def ids (set (range 20)))
(def subset-size 5)

(defn sum-ids-objective [minimizing?]
  (obj/objective minimizing?
                  (fn [sol _]
                    (ev/simple-evaluation
                     (double (reduce + 0 (ss/selected-ids sol)))))))

(defn make-subset-problem
  ([] (make-subset-problem false))
  ([minimizing?]
   (sp/subset-problem {:ids ids} (sum-ids-objective minimizing?) subset-size)))

(defn always-satisfied []
  (c/constraint (fn [_ _] true)))

(defn never-satisfied []
  (c/constraint (fn [_ _] false)))

(defn always-penalized-satisfied []
  (c/penalizing-constraint (fn [_ _] 0.0)))

(defn never-penalized [penalty]
  (c/penalizing-constraint (fn [_ _] penalty)))

(defn swap-neigh []
  (sn/single-swap-neighbourhood))

(defn add-neigh []
  (sn/single-addition-neighbourhood))

(defn empty-neigh []
  (reify p/INeighborhood
    (random-move [_ _] nil)
    (all-moves [_ _] [])
    (num-moves [_ _] 0)))

(defn selected-size-neigh
  "Neighbourhood accepting all subsets (returns swap-ish move for any solution),
   used in algorithm tests with objective sum IDs."
  []
  (sn/single-swap-neighbourhood))

(defn valid-best?
  [search]
  (let [sol (sc/best-solution search)]
    (or (nil? sol)
        (and (v/passed? (sc/best-solution-validation search))
             true))))

(defn penalty-difference
  [search]
  (let [e (sc/best-solution-evaluation search)]
    (- (ev/value (ev/unpenalized e)) (ev/value e))))

(defn subset-at-optimum?
  [search]
  (= #{15 16 17 18 19} (ss/selected-ids (sc/best-solution search))))
