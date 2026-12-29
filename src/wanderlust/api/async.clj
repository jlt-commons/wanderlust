(ns wanderlust.api.async
  "Asynchronous optimize handle (SearchRun), worker startup, stop!, and await."
  (:refer-clojure :exclude [await])
  (:require [wanderlust.search.core :as sc]
            [wanderlust.api.problem :as ap]
            [wanderlust.api.options :as opt]
            [wanderlust.api.wiring :as wiring]
            [wanderlust.api.build :as build]
            [wanderlust.api.events :as events]
            [wanderlust.api.runtime :as rt]
            [jolt.fibers :as fibers]))

;; ---------------------------------------------------------------------------
;; SearchRun handle
;; ---------------------------------------------------------------------------

(declare stop!)

(deftype SearchRun [v-search state-atom done-promise lifecycle-lock
                    v-cancelled v-started v-worker-thread]
  clojure.lang.IDeref
  (deref [_]
    (events/build-snapshot @state-atom @v-search))

  clojure.lang.IRef
  (setValidator [_ _vf]
    (throw (UnsupportedOperationException.
            "SearchRun is a read-only handle and does not support set-validator!")))
  (getValidator [_] nil)
  (getWatches [_]
    (.getWatches ^clojure.lang.IRef state-atom))
  (addWatch [this k f]
    (.addWatch ^clojure.lang.IRef state-atom k
               (fn [wk _ old-v new-v]
                 (wiring/with-callback-flag (fn [] (f wk this old-v new-v)))))
    this)
  (removeWatch [this k]
    (.removeWatch ^clojure.lang.IRef state-atom k)
    this)

  java.io.Closeable
  (close [this]
    (stop! this)))

;; ---------------------------------------------------------------------------
;; Worker startup and shutdown
;; ---------------------------------------------------------------------------

(defn- finish-worker! [{:keys [v-search state-atom v-cancelled error-ctx done-promise]}]
  (try
    (when-let [s @v-search]
      (try
        (when-not (= :disposed (sc/status s))
          (sc/dispose! s))
        (catch Throwable _ nil)))
    (finally
      (events/ensure-finalized! state-atom v-search
                                (boolean @v-cancelled)
                                @(:v-error error-ctx))
      (deliver done-promise @state-atom))))

(defn- attach-and-start! [{:keys [opts error-ctx v-cancelled v-started lifecycle-lock
                                  state-atom]} problem-bundle search built-stages]
  (locking lifecycle-lock
    (when-not @v-cancelled (reset! v-started true)))
  (when @v-started
    (build/attach-stop-criteria! search (:stop opts) problem-bundle)
    (events/attach-listeners! search state-atom problem-bundle
                              {:opts opts :error-ctx error-ctx :v-cancelled v-cancelled})
    (when built-stages
      ((events/make-stage-attacher problem-bundle error-ctx v-cancelled) search built-stages))
    (sc/start! search)))

(defn- start-async-search!
  [{:keys [problem opts fixed-init? error-ctx v-search state-atom v-cancelled] :as worker}]
  (let [problem-bundle (wiring/build-problem-bundle problem)
        attach-stages (events/make-stage-attacher problem-bundle error-ctx v-cancelled)
        {:keys [search calibrated-temps built-stages]}
        (build/build-search problem-bundle fixed-init? opts attach-stages)]
    (reset! v-search search)
    (when (and calibrated-temps (not @v-cancelled))
      (wiring/safe-swap! state-atom error-ctx #(assoc % :calibrated-temps calibrated-temps)))
    (when (and (not @v-cancelled) (nil? @(:v-error error-ctx)))
      (attach-and-start! worker problem-bundle search built-stages))))

(defn- run-worker! [worker]
  (try
    (reset! (:v-worker-thread worker) (Thread/currentThread))
    (try
      (when-not @(:v-cancelled worker)
        (start-async-search! worker))
      (catch Throwable t
        (wiring/record-error! (:error-ctx worker) t))
      (finally
        (finish-worker! worker)))
    (finally nil)))

(defn- make-worker [problem opts]
  (let [components
        {:problem problem
         :opts opts
         :fixed-init? (not (fn? (:init problem)))
         :error-ctx (wiring/make-error-ctx)
         :v-search (atom nil)
         :state-atom (atom (events/initial-state-map nil (get opts :history? true)))
         :done-promise (promise)
         :lifecycle-lock (Object.)
         :v-cancelled (atom false)
         :v-started (atom false)
         :v-worker-thread (atom nil)}
        {:keys [v-search state-atom done-promise lifecycle-lock
                v-cancelled v-started v-worker-thread]} components
        run (->SearchRun v-search state-atom done-promise lifecycle-lock
                         v-cancelled v-started v-worker-thread)]
    {:worker components :run run}))

(defn optimize-async
  "Starts a search on a background thread and immediately returns a
   non-blocking SearchRun handle implementing IDeref, IRef (watches), and
   Closeable. Validation happens synchronously; calibration and execution run
   on the worker thread. Omitting :stop is allowed."
  [problem opts]
  (ap/validate-problem! problem)
  (opt/validate-opts! opts false)
  (let [{:keys [worker run]} (make-worker problem opts)]
    (fibers/spawn
     (fn []
       (rt/with-search-flag (fn [] (run-worker! worker)))))
    run))

(defn stop!
  "Cooperatively stops an async SearchRun, waits for clean disposal, and
   returns the final result map. If called from inside the worker thread or
   any search callback/evaluation, signals stop non-blockingly and returns the
   current snapshot."
  [^SearchRun run]
  (let [lock (.-lifecycle-lock run)
        v-search (.-v-search run)]
    (locking lock
      (reset! (.-v-cancelled run) true)
      (when-let [s @v-search]
        (when @(.-v-started run)
          (sc/stop! s))))
    (if (or (identical? (Thread/currentThread) @(.-v-worker-thread run))
            (rt/in-search-thread?))
      @run
      @(.-done-promise run))))

(defn await
  "Blocks until an async SearchRun finishes (via stop criteria or stop!) and
   returns the final state. Optionally accepts timeout-ms and timeout-val."
  ([^SearchRun run]
   @(.-done-promise run))
  ([^SearchRun run timeout-ms timeout-val]
   (deref (.-done-promise run) timeout-ms timeout-val)))
