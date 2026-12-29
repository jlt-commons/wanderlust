(ns wanderlust.search.algo.piped
  "Piped local search: runs a sequence of local searches, passing each stage's
   best solution as the next stage's starting solution."
  (:require [wanderlust.search.core :as sc]))

(defn- validate-pipeline [problem pipeline]
  (when (nil? pipeline)
    (throw (ex-info "Error while creating piped local search: pipeline is null." {})))
  (let [v (vec pipeline)]
    (when (empty? v)
      (throw (ex-info "Error while creating piped local search: pipeline is empty." {})))
    (doseq [l v]
      (when (nil? l)
        (throw (ex-info "Error while creating piped local search: pipeline contains null elements." {})))
      (when-not (= (sc/search-problem l) problem)
        (throw (ex-info "Error while creating piped local search: pipeline contains searches that do not solve the given problem."
                        {}))))
    v))

(defn- stop-pipeline! [pipeline]
  (doseq [l pipeline]
    (when-not (= :disposed (sc/status l))
      (sc/stop! l))))

(defn- dispose-pipeline! [pipeline]
  (doseq [l pipeline]
    (sc/dispose! l)))

(defn- interrupted-stage? [s]
  (or (= :terminating (sc/status s))
      (and (= :running (sc/status s))
           (sc/stop-criteria-satisfied? s))))

(defn- run-pipeline-stage! [s l]
  (swap! (:state l) update :config assoc :parent-search s)
  (sc/set-current-solution! l (identity (sc/current-solution s)))
  (sc/start! l)
  (let [best-sol (sc/best-solution l)
        best-eval (sc/best-solution-evaluation l)
        best-val (sc/best-solution-validation l)]
    (when (and (some? best-sol)
               (not= best-sol (sc/current-solution s)))
      (sc/update-current-and-best-solution! s best-sol best-eval best-val))))

(defn- run-pipeline-stages! [s pipeline]
  (loop [stages pipeline]
    (if (empty? stages)
      (sc/stop! s)
      (if (interrupted-stage? s)
        (sc/stop! s)
        (do
          (run-pipeline-stage! s (first stages))
          (recur (rest stages)))))))

(defn piped-local-search
  ([problem pipeline]
   (piped-local-search "PipedLocalSearch" problem pipeline))
  ([name problem pipeline]
   (let [v (validate-pipeline problem pipeline)]
     (sc/make-search
      problem name
      {:kind :local
       :pipeline v
       :init-fn (fn [s] (sc/local-init! s))
       :on-stop-fn (fn [s] (stop-pipeline! (:pipeline (sc/search-config s))))
       :dispose-fn (fn [s] (dispose-pipeline! (:pipeline (sc/search-config s))))
       :step-fn (fn [s] (run-pipeline-stages! s (:pipeline (sc/search-config s))))}))))

(defn pipeline [search] (:pipeline (sc/search-config search)))
