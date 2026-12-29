(ns wanderlust.search.core
  "Search lifecycle, stop-criterion scheduling, and the public search API.
   State, stop criteria, and progress accessors live in dedicated namespaces
   and are re-exported here for callers."
  (:require [wanderlust.search.metrics :as m]
            [wanderlust.search.stop :as stop]
            [wanderlust.search.state :as state]
            [jolt.fibers :as fibers]))

;; ---------------------------------------------------------------------------
;; Re-exported status constants, stop criteria, and state API
;; ---------------------------------------------------------------------------

(def idle m/idle)
(def initializing m/initializing)
(def running m/running)
(def terminating m/terminating)
(def disposed m/disposed)

(def now-ms m/now-ms)
(def time-unit->ms m/time-unit->ms)
(def runtime m/runtime)
(def steps m/steps)
(def time-without-improvement m/time-without-improvement)
(def steps-without-improvement m/steps-without-improvement)
(def min-delta m/min-delta)

(def StopCriterion stop/StopCriterion)
(def search-should-stop? stop/search-should-stop?)
(def ->MaxRuntime stop/->MaxRuntime)
(def ->MaxSteps stop/->MaxSteps)
(def ->MaxStepsWithoutImprovement stop/->MaxStepsWithoutImprovement)
(def ->MaxTimeWithoutImprovement stop/->MaxTimeWithoutImprovement)
(def ->MinDelta stop/->MinDelta)
(def max-runtime stop/max-runtime)
(def max-steps stop/max-steps)
(def max-steps-without-improvement stop/max-steps-without-improvement)
(def max-time-without-improvement stop/max-time-without-improvement)
(def min-delta-criterion stop/min-delta-criterion)

(def make-search state/make-search)
(def set-search-config! state/set-search-config!)
(def update-search-config! state/update-search-config!)
(def search-problem state/search-problem)
(def search-kind state/search-kind)
(def search-config state/search-config)
(def search-name state/search-name)
(def search-id state/search-id)
(def status state/status)
(def assert-idle state/assert-idle)
(def search-status state/search-status)
(def listener-fn state/listener-fn)
(def split-ms state/split-ms)
(def best-solution state/best-solution)
(def best-solution-evaluation state/best-solution-evaluation)
(def best-solution-validation state/best-solution-validation)
(def current-solution state/current-solution)
(def current-solution-evaluation state/current-solution-evaluation)
(def current-solution-validation state/current-solution-validation)
(def num-accepted-moves state/num-accepted-moves)
(def num-rejected-moves state/num-rejected-moves)
(def fire! state/fire!)
(def add-search-listener state/add-search-listener)
(def remove-search-listener state/remove-search-listener)
(def clear-search-listeners state/clear-search-listeners)
(def add-stop-criterion state/add-stop-criterion)
(def remove-stop-criterion state/remove-stop-criterion)
(def clear-stop-criteria state/clear-stop-criteria)
(def set-stop-criterion-check-period state/set-stop-criterion-check-period)
(def stop-criteria-satisfied? state/stop-criteria-satisfied?)
(def compute-delta state/compute-delta)
(def update-best-solution! state/update-best-solution!)
(def update-current-solution! state/update-current-solution!)
(def update-current-and-best-solution! state/update-current-and-best-solution!)
(def generate-random-initial-solution! state/generate-random-initial-solution!)
(def local-init! state/local-init!)
(def set-current-solution! state/set-current-solution!)
(def evaluate-move state/evaluate-move)
(def validate-move state/validate-move)
(def improving-evaluation? state/improving-evaluation?)
(def is-improvement? state/is-improvement?)
(def get-best-move state/get-best-move)
(def inc-accepted! state/inc-accepted!)
(def inc-rejected! state/inc-rejected!)
(def accept-move! state/accept-move!)
(def reject-move! state/reject-move!)
(def random-search-step! state/random-search-step!)

;; ---------------------------------------------------------------------------
;; Search lifecycle
;; ---------------------------------------------------------------------------

(defn stop!
  "Requests a running/initializing search to stop. Outside calls set status to
   terminating; internal step calls do same."
  [search]
  (let [changed? (atom false)]
    (swap! (:state search)
           (fn [st]
             (if (or (= :initializing (:status st))
                     (= :running (:status st)))
               (do (reset! changed? true) (assoc st :status :terminating))
               st)))
    (when @changed?
      (when-let [hook (:on-stop-fn (state/search-config search))]
        (hook search))
      (state/fire! search :status-changed :terminating)))
  search)

(defn dispose!
  "Disposes an idle search; releases resources via :dispose-fn. Never restarts."
  [search]
  (let [st @(:state search)]
    (cond
      (= :disposed (:status st)) search
      (not= :idle (:status st))
      (throw (ex-info "Cannot dispose search." {:status (:status st)}))
      :else
      (do
        (when-let [f (:dispose-fn (state/search-config search))]
          (f search))
        (swap! (:state search) assoc :status :disposed)
        (state/fire! search :status-changed :disposed)
        search))))

(defn- begin-start! [search]
  (let [ok? (atom false)]
    (swap! (:state search)
           (fn [st]
             (if (= :idle (:status st))
               (do (reset! ok? true) (assoc st :status :initializing))
               st)))
    (when-not @ok?
      (throw (ex-info "Cannot start search." {:status (:status @(:state search))})))))

(defn- reset-run-meta! [search]
  (let [start-now (m/now-ms)]
    (swap! (:state search)
           (fn [st]
             (assoc st
                    :start-time start-now
                    :stop-time -1
                    :steps 0
                    :last-improvement-time -1
                    :steps-without-improvement -1
                    :min-delta -1.0
                    :improvement-during-current-step? false
                    :run-count (inc (:run-count st)))))))

(defn- checker-active? [checker search]
  (and @(:active? checker) (= m/running (state/status search))))

(defn- checker-tick! [checker search]
  (when (checker-active? checker search)
    (when (state/stop-criteria-satisfied? search)
      (stop! search))))

(defn- checker-loop! [checker search]
  (loop []
    (when @(:active? checker)
      (Thread/sleep (:period-ms checker))
      (checker-tick! checker search)
      (when (checker-active? checker search)
        (recur)))))

(defn- start-stop-checker! [search]
  (when (seq (:stop-criteria @(:state search)))
    (let [period-ms (max 1 (long (Math/ceil (double (:stop-criterion-check-period @(:state search))))))
          checker {:active? (atom true) :period-ms period-ms}
          check (fn []
                  (try
                    (checker-loop! checker search)
                    (catch Throwable _ nil)))]
      (assoc checker :fiber (fibers/spawn check)))))

(defn- stop-stop-checker! [checker]
  (when-let [fiber (:fiber checker)]
    (reset! (:active? checker) false)
    (try
      (fibers/interrupt! fiber (ex-info "Stop criterion checker stopped." {}))
      (catch Throwable _ nil)))
  nil)

(defn- parent-running? [search]
  (when-let [parent (:parent-search (state/search-config search))]
    (let [pst @(:state parent)]
      (or (= m/terminating (:status pst))
          (and (= m/running (:status pst))
               (state/stop-criteria-satisfied? parent)
               (do (stop! parent) true))))))

(defn- record-step! [search]
  (let [improved? (:improvement-during-current-step? @(:state search))]
    (swap! (:state search)
           (fn [s]
             (let [swi (:steps-without-improvement s)
                   swi' (cond improved? 0 (= -1 swi) swi :else (inc swi))]
               (assoc s :steps (inc (:steps s)) :steps-without-improvement swi'))))))

(defn- run-one-step! [search]
  (when (state/stop-criteria-satisfied? search)
    (stop! search))
  (when-not (= m/terminating (state/status search))
    (swap! (:state search) assoc :improvement-during-current-step? false)
    (when-let [step-fn (state/listener-fn search :step-fn)]
      (step-fn search))
    (record-step! search)
    (state/fire! search :step-completed (m/steps search))
    (when (and (not= m/terminating (state/status search))
               (state/stop-criteria-satisfied? search))
      (stop! search)))
  nil)

(defn- run-loop! [search]
  (loop []
    (let [st @(:state search)]
      (cond
        (= m/terminating (:status st)) nil
        (parent-running? search) nil
        :else (do (run-one-step! search)
                  (when (not= m/terminating (state/status search))
                    (recur)))))))

(defn- finish-run! [search checker]
  (stop-stop-checker! @checker)
  (reset! checker nil)
  (when-let [stopped-fn (state/listener-fn search :stopped-fn)]
    (stopped-fn search))
  (swap! (:state search) assoc :stop-time (m/now-ms))
  (state/fire! search :search-stopped))

(defn- run-search! [search checker]
  (when-let [init-fn (state/listener-fn search :init-fn)]
    (init-fn search))
  (reset-run-meta! search)
  (when (not= m/terminating (state/status search))
    (swap! (:state search) assoc :status :running)
    (state/fire! search :status-changed :running)
    (reset! checker (start-stop-checker! search))
    (run-loop! search))
  (finish-run! search checker))

(defn start!
  "Runs the search synchronously from idle to idle (or disposed if stopped
   internally). Returns the search."
  [search]
  (begin-start! search)
  (state/fire! search :status-changed :initializing)
  (state/fire! search :search-started)
  (let [failure (atom nil)
        checker (atom nil)]
    (try
      (run-search! search checker)
      (catch Throwable t
        (reset! failure t)
        (swap! (:state search) assoc :stop-time (m/now-ms)))
      (finally
        (stop-stop-checker! @checker)
        (swap! (:state search) assoc :status :idle)
        (state/fire! search :status-changed :idle)))
    (when @failure
      (throw @failure)))
  search)
