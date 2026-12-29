(ns wanderlust.search.algo.baselines
  "Baseline searches: RandomSearch and ExhaustiveSearch."
  (:require [wanderlust.search.core :as sc]
            [wanderlust.problem :as pr]
            [wanderlust.util :as util]))

(defn random-search
  "Creates a RandomSearch that samples random solutions in every step."
  ([problem] (random-search "RandomSearch" problem))
  ([name problem]
   (sc/make-search problem name
                   {:kind :plain
                    :step-fn (fn [s]
                               (let [sol (pr/problem-random-solution (:problem @(:state s)))]
                                 (sc/update-best-solution! s sol)))})))

(defn exhaustive-search
  "Creates an ExhaustiveSearch over solutions produced by solution-iterator.
   The iterator may implement wanderlust.util/SolutionIterator or be a lazy
   sequence of solutions."
  ([problem solution-iterator] (exhaustive-search "ExhaustiveSearch" problem solution-iterator))
  ([name problem solution-iterator]
   (when (nil? solution-iterator)
     (throw (ex-info "Error while creating exhaustive search: solution iterator can not be null." {})))
   (let [it (if (satisfies? util/SolutionIterator solution-iterator)
              solution-iterator
              (util/seq-solution-iterator solution-iterator))]
     (sc/make-search problem name
                     {:kind :plain
                      :solution-iterator it
                      :step-fn (fn [s]
                                 (let [it (:solution-iterator (sc/search-config s))]
                                   (if (util/has-next? it)
                                     (sc/update-best-solution! s (util/next-solution it))
                                     (sc/stop! s))))}))))
