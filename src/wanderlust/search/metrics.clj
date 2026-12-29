(ns wanderlust.search.metrics
  "Search status constants, time helpers, and progress accessors."
  (:require [wanderlust.util :as util]))

(def idle :idle)
(def initializing :initializing)
(def running :running)
(def terminating :terminating)
(def disposed :disposed)

(defn now-ms [] (System/currentTimeMillis))

(defn time-unit->ms
  "Converts a count with a time unit keyword to milliseconds."
  [n unit]
  (case unit
    (:nanosecond :nanoseconds) (/ n 1000000.0)
    (:microsecond :microseconds) (/ n 1000.0)
    (:millisecond :milliseconds :ms) n
    (:second :seconds :s) (* n 1000)
    (:minute :minutes :m) (* n 60000)
    (:hour :hours :h) (* n 3600000)
    (:day :days :d) (* n 86400000)
    (throw (ex-info (str "Unknown time unit: " unit) {:unit unit}))))

(defn runtime
  "Runtime of the current/last run in milliseconds, or -1 before first run
   and while initializing."
  [search]
  (let [st @(:state search)]
    (case (:status st)
      :initializing util/invalid-time-span
      (:idle :disposed) (if (= -1 (:stop-time st))
                          util/invalid-time-span
                          (- (:stop-time st) (:start-time st)))
      (- (now-ms) (:start-time st)))))

(defn steps
  [search]
  (let [st @(:state search)]
    (if (= :initializing (:status st))
      util/invalid-step-count
      (:steps st))))

(defn time-without-improvement
  [search]
  (let [st @(:state search)]
    (cond
      (= :initializing (:status st)) util/invalid-time-span
      (or (= :idle (:status st)) (= :disposed (:status st)))
      (cond
        (= -1 (:stop-time st)) util/invalid-time-span
        (= -1 (:last-improvement-time st)) (runtime search)
        :else (- (:stop-time st) (:last-improvement-time st)))
      :else
      (if (= -1 (:last-improvement-time st))
        (runtime search)
        (- (now-ms) (:last-improvement-time st))))))

(defn steps-without-improvement
  [search]
  (let [st @(:state search)]
    (cond
      (= :initializing (:status st)) util/invalid-step-count
      (= -1 (:steps-without-improvement st)) (steps search)
      :else (:steps-without-improvement st))))

(defn min-delta
  [search]
  (let [st @(:state search)]
    (if (= :initializing (:status st))
      util/invalid-delta
      (:min-delta st))))
