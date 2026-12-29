(ns wanderlust.api.events
  "Snapshots, listener wiring, callbacks, and finalization for API searches."
  (:require [wanderlust.search.core :as sc]
            [wanderlust.validation :as v]
            [wanderlust.api.problem :as ap]
            [wanderlust.api.wiring :as wiring])
  (:import [java.util Date]))

;; ---------------------------------------------------------------------------
;; Live stats and snapshots
;; ---------------------------------------------------------------------------

(def ^:private max-plausible-runtime-ms 86400000000)

(defn live-stats [search]
  (if (nil? search)
    {:runtime-ms 0 :time-since-improvement-ms 0 :steps 0}
    (let [raw-rt (sc/runtime search)
          rt (if (or (< raw-rt 0) (> raw-rt max-plausible-runtime-ms)) 0 raw-rt)
          raw-twi (sc/time-without-improvement search)
          twi (if (or (< raw-twi 0) (> raw-twi max-plausible-runtime-ms)) 0 raw-twi)
          steps (max 0 (long (sc/steps search)))
          base {:runtime-ms rt
                :time-since-improvement-ms twi
                :steps steps}]
      (if (= :neighbourhood (sc/search-kind search))
        (assoc base
               :accepted-moves (max 0 (long (sc/num-accepted-moves search)))
               :rejected-moves (max 0 (long (sc/num-rejected-moves search))))
        base))))

(defn build-snapshot [base-state search]
  (let [live (if (and search (= (:status base-state) :running))
               (live-stats search)
               {})
        merged (merge base-state live)]
    (cond-> merged
      (and (some? (:steps base-state)) (some? (:steps live)))
      (assoc :steps (max (long (:steps base-state)) (long (:steps live)))))))

(defn initial-state-map [calibrated-temps history?]
  (cond-> {:status :running
           :solution nil
           :score nil
           :runtime-ms 0
           :time-since-improvement-ms 0
           :steps 0}
    history? (assoc :history [])
    (some? calibrated-temps) (assoc :calibrated-temps calibrated-temps)))

;; ---------------------------------------------------------------------------
;; Listener context and handlers
;; ---------------------------------------------------------------------------

(defn- listener-context [search state-atom problem-bundle cfg]
  (let [{:keys [history? progress? on-start on-best on-step on-stop]
         :or {history? true}} (:opts cfg)
        {:keys [error-ctx v-cancelled parent-search stage?]} cfg]
    {:search search
     :state-atom state-atom
     :history? history?
     :progress? progress?
     :on-start on-start :on-best on-best :on-step on-step :on-stop on-stop
     :error-ctx error-ctx
     :v-cancelled v-cancelled
     :parent-search parent-search
     :stage? stage?
     :v-last-imp-ms (atom 0)
     :v-running-entered (atom false)
     :v-started-fired (atom false)
     :minimizing? (:minimizing? problem-bundle)
     :soft-entries (:soft-entries problem-bundle)}))

(defn- cancelled? [ctx]
  (boolean (and (:v-cancelled ctx) @(:v-cancelled ctx))))

(defn- parent-terminated? [ctx]
  (and (:parent-search ctx)
       (let [pst (sc/status (:parent-search ctx))]
         (or (= pst :terminating) (= pst :idle) (= pst :disposed)))))

(defn- failed-now? [ctx]
  (wiring/failed? (:error-ctx ctx)))

(defn- best-suppressed? [ctx]
  (or (failed-now? ctx)
      (and (:stage? ctx) (not @(:v-started-fired ctx)))
      (and (:stage? ctx) (parent-terminated? ctx))))

(defn- safe-extract [ctx eval]
  (try
    (ap/extract-evaluation eval (:minimizing? ctx) (:soft-entries ctx))
    (catch Throwable t
      (when-let [ec (:error-ctx ctx)]
        (wiring/record-error! ec t))
      {:score nil :evaluation nil})))

(defn- record-stage-solution! [ctx s inc-sol inc-ev]
  (let [inc-val (sc/best-solution-validation s)]
    (when (or (nil? inc-val) (v/passed? inc-val))
      (let [{:keys [score evaluation penalties]} (safe-extract ctx inc-ev)]
        (swap! (:state-atom ctx)
               (fn [st]
                 (cond-> (assoc st
                                :solution inc-sol
                                :score score
                                :evaluation evaluation)
                   (some? penalties) (assoc :penalties penalties))))))))

(defn- record-stage-incumbent! [ctx s]
  (when-let [inc-sol (sc/best-solution s)]
    (when-let [inc-ev (sc/best-solution-evaluation s)]
      (record-stage-solution! ctx s inc-sol inc-ev))))

(defn- handle-search-started! [ctx s]
  (reset! (:v-last-imp-ms ctx) 0)
  (reset! (:v-running-entered ctx) false)
  (cond
    (cancelled? ctx) (sc/stop! s)
    (and (:stage? ctx) (parent-terminated? ctx)) (sc/stop! s)
    :else
    (do
      (reset! (:v-started-fired ctx) true)
      (when (:stage? ctx)
        (record-stage-incumbent! ctx s))
      (wiring/safe-invoke-callback!
       (:error-ctx ctx) (:on-start ctx)
       (merge @(:state-atom ctx) (live-stats s))))))

(defn- best-metrics [ctx s eval]
  (let [in-step? (boolean @(:v-running-entered ctx))
        stats (live-stats s)
        now-ms (if in-step? (long (:runtime-ms stats)) 0)
        delta-ms (if in-step? (max 0 (- now-ms (long @(:v-last-imp-ms ctx)))) 0)
        _ (reset! (:v-last-imp-ms ctx) now-ms)
        step (if in-step? (inc (long (:steps stats))) 0)
        extracted (safe-extract ctx eval)]
    (merge extracted {:stats stats :now-ms now-ms :delta-ms delta-ms :step step})))

(defn- update-best-state!
  [ctx sol {:keys [stats now-ms delta-ms step score evaluation penalties]}]
  (let [entry (cond-> {:solution sol
                       :score score
                       :runtime-ms now-ms
                       :delta-ms delta-ms
                       :step step
                       :timestamp (Date.)}
                (some? penalties) (assoc :penalties penalties))]
    (wiring/safe-swap!
     (:state-atom ctx) (:error-ctx ctx)
     (fn [st]
       (cond-> (-> st
                   (merge (assoc stats :runtime-ms now-ms :steps step))
                   (assoc :solution sol
                          :score score
                          :evaluation evaluation))
         (some? penalties) (assoc :penalties penalties)
         (:history? ctx) (update :history conj entry))))
    entry))

(defn- print-progress! [{:keys [runtime-ms step score]}]
  (println (format "[t=%6.2fs | step=%d] new best score: %s"
                   (/ (double runtime-ms) 1000.0) step (pr-str score)))
  (flush))

(defn- handle-new-best! [ctx s sol eval]
  (when-not (best-suppressed? ctx)
    (let [metrics (best-metrics ctx s eval)
          entry (update-best-state! ctx sol metrics)]
      (when (and (:progress? ctx) (not (failed-now? ctx)))
        (wiring/safe-invoke-callback!
         (:error-ctx ctx)
         (fn [_] (print-progress! entry))
         nil))
      (when-not (failed-now? ctx)
        (wiring/safe-invoke-callback! (:error-ctx ctx) (:on-best ctx) entry)))))

(defn- handle-step-completed! [ctx s _num-steps]
  (when (and (:on-step ctx) (not (failed-now? ctx)))
    (wiring/safe-invoke-callback!
     (:error-ctx ctx) (:on-step ctx)
     (merge @(:state-atom ctx) (live-stats s)))))

(defn- error-value [ctx]
  (when-let [ec (:error-ctx ctx)]
    @(:v-error ec)))

(defn- finalize-stop-state! [ctx final-stats stopped?]
  (let [post-err (error-value ctx)
        final-status (cond
                       post-err :error
                       stopped? :stopped
                       :else :done)]
    (try
      (wiring/with-callback-flag
        (fn []
          (swap! (:state-atom ctx)
                 (fn [st]
                   (cond-> (-> st
                               (merge final-stats)
                               (assoc :status final-status))
                     post-err (assoc :error post-err))))))
      (catch Throwable _ nil))))

(defn- handle-search-stopped! [ctx s]
  (when-not (and (:stage? ctx) (not @(:v-started-fired ctx)))
    (let [pre-err (error-value ctx)
          stopped? (cancelled? ctx)
          final-stats (live-stats s)
          pre-status (cond
                       pre-err :error
                       stopped? :stopped
                       :else :done)
          candidate (cond-> (-> @(:state-atom ctx)
                                (merge final-stats)
                                (assoc :status pre-status))
                      pre-err (assoc :error pre-err))]
      (when (and (:on-stop ctx) (nil? pre-err))
        (wiring/safe-invoke-callback! (:error-ctx ctx) (:on-stop ctx) candidate))
      (finalize-stop-state! ctx final-stats stopped?))))

(defn attach-listeners!
  [search state-atom problem-bundle cfg]
  (let [ctx (listener-context search state-atom problem-bundle cfg)]
    (sc/add-search-listener
     search
     {:status-changed
      (fn [_ new-status]
        (when (= new-status :running)
          (reset! (:v-running-entered ctx) true)))
      :search-started (fn [s] (handle-search-started! ctx s))
      :new-best-solution (fn [s sol eval _val] (handle-new-best! ctx s sol eval))
      :step-completed (fn [s num] (handle-step-completed! ctx s num))
      :search-stopped (fn [s] (handle-search-stopped! ctx s))})))

(defn- finalized-state [st final-stats final-status err]
  (cond
    (= (:status st) :running)
    (cond-> (-> st
                (merge final-stats)
                (assoc :status final-status))
      err (assoc :error err))
    (and err (nil? (:error st))) (assoc st :status :error :error err)
    :else st))

(defn ensure-finalized!
  [state-atom v-search stopped-manually? err]
  (let [cur @state-atom]
    (when (or (= (:status cur) :running)
              (and err (nil? (:error cur))))
      (let [final-status (cond
                           err :error
                           stopped-manually? :stopped
                           :else :done)
            s (when v-search @v-search)
            final-stats (live-stats s)]
        (try
          (wiring/with-callback-flag
            (fn []
              (swap! state-atom
                     #(finalized-state % final-stats final-status err))))
          (catch Throwable _ nil))))))

(defn make-stage-attacher [problem-bundle error-ctx v-cancelled]
  (fn [parent-search built-stages]
    (doseq [{:keys [search opts]} built-stages]
      (let [{:keys [progress? on-start on-best on-step on-stop]} opts]
        (when (or progress? on-start on-best on-step on-stop)
          (let [stage-atom (atom {:status :running :solution nil :score nil})]
            (attach-listeners! search stage-atom problem-bundle
                               {:opts (assoc opts :history? false)
                                :error-ctx error-ctx
                                :v-cancelled v-cancelled
                                :parent-search parent-search
                                :stage? true})))))))
