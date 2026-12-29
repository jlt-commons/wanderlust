(ns wanderlust.search.algo.descent
  "Descent and temperature-based single-neighbourhood searches:
   RandomDescent, SteepestDescent, MetropolisSearch."
  (:require [wanderlust.search.core :as sc]
            [wanderlust.protocols :as p]
            [wanderlust.validation :as v]
            [wanderlust.random :as rng]))

(defn set-neighbourhood!
  "Sets the neighbourhood of an idle search (and propagates via hook if any)."
  [search neighbourhood]
  (sc/assert-idle search "Cannot set neighbourhood.")
  (when (nil? neighbourhood)
    (throw (ex-info "Cannot set neighbourhood: received null." {})))
  (sc/update-search-config! search {:k :neighbourhood
                                    :v neighbourhood
                                    :msg "Cannot set neighbourhood."
                                    :hook-key :set-neighbourhood-hook}))

(defn neighbourhood [search] (:neighbourhood (sc/search-config search)))

(defn- finish-descent-step! [s m]
  (if (some? m)
    (if (sc/is-improvement? s m)
      (sc/accept-move! s m)
      (sc/reject-move! s m))
    (sc/stop! s)))

(defn- random-descent-step! [s]
  (let [n (:neighbourhood (sc/search-config s))]
    (finish-descent-step! s (p/random-move n (sc/current-solution s)))))

(defn- steepest-descent-step! [s]
  (let [n (:neighbourhood (sc/search-config s))
        moves (p/all-moves n (sc/current-solution s))
        m (sc/get-best-move s moves true)]
    (finish-descent-step! s m)))

(defn- descent-search [name problem neighbourhood step-fn]
  (when (nil? neighbourhood)
    (throw (ex-info "Neighbourhood can not be null." {})))
  (sc/make-search problem name
                  {:kind :neighbourhood
                   :neighbourhood neighbourhood
                   :init-fn (fn [s] (sc/local-init! s))
                   :step-fn step-fn}))

(defn random-descent
  ([problem neighbourhood] (random-descent "RandomDescent" problem neighbourhood))
  ([name problem neighbourhood]
   (descent-search name problem neighbourhood random-descent-step!)))

(defn steepest-descent
  ([problem neighbourhood] (steepest-descent "SteepestDescent" problem neighbourhood))
  ([name problem neighbourhood]
   (descent-search name problem neighbourhood steepest-descent-step!)))

(defn- valid-temperature? [t]
  (and (number? t) (pos? t) (not (Double/isNaN (double t)))))

(defn accept-proposal?
  "True when move improves the current solution or passes the Metropolis
   criterion at the given temperature."
  [s m temp]
  (if (sc/is-improvement? s m)
    true
    (let [delta (sc/compute-delta s (sc/evaluate-move s m)
                                  (sc/current-solution-evaluation s))]
      (> (Math/exp (/ (double delta) (double temp))) (rng/rand-double)))))

(defn propose-step!
  "Proposes one random move and accepts, rejects, or stops according to the
   Metropolis criterion at the temperature returned by temperature-fn."
  [s temperature-fn]
  (let [cfg (sc/search-config s)
        m (p/random-move (:neighbourhood cfg) (sc/current-solution s))
        temp (temperature-fn s cfg)]
    (cond
      (nil? m) (sc/stop! s)
      (not (v/passed? (sc/validate-move s m))) (sc/reject-move! s m)
      (accept-proposal? s m temp) (sc/accept-move! s m)
      :else (sc/reject-move! s m))))

(defn- metropolis-step! [s]
  (propose-step! s (fn [_ cfg] (:temperature cfg))))

(defn- build-metropolis-search [name problem neighbourhood temperature]
  (sc/make-search problem name
                  {:kind :neighbourhood
                   :neighbourhood neighbourhood
                   :temperature (double temperature)
                   :init-fn (fn [s] (sc/local-init! s))
                   :step-fn metropolis-step!}))

(defn metropolis-search
  ([problem neighbourhood temperature]
   (metropolis-search "MetropolisSearch" problem neighbourhood temperature))
  ([name problem neighbourhood temperature]
   (when (nil? neighbourhood)
     (throw (ex-info "Neighbourhood can not be null." {})))
   (when-not (valid-temperature? temperature)
     (throw (ex-info "Temperature of Metropolis search should be strictly positive."
                     {:temperature temperature})))
   (build-metropolis-search name problem neighbourhood temperature)))

(defn temperature [search]
  (:temperature (sc/search-config search)))

(defn set-temperature! [search temperature]
  (sc/assert-idle search "Cannot set temperature.")
  (when-not (valid-temperature? temperature)
    (throw (ex-info "Temperature of Metropolis search should be strictly positive."
                    {:temperature temperature})))
  (sc/set-search-config! search :temperature (double temperature) "Cannot set temperature."))
