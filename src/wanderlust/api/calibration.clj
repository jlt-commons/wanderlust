(ns wanderlust.api.calibration
  "Automatic temperature calibration and bound resolution for temperature-based
   API strategies."
  (:require [wanderlust.protocols :as p]
            [wanderlust.problem :as pr]
            [wanderlust.evaluation :as ev]
            [wanderlust.validation :as v]
            [wanderlust.numeric :as num]
            [wanderlust.api.options :as opt]))

(defn- safe-geo-mean [a b]
  (let [gm (Math/exp (* 0.5 (+ (Math/log (double a)) (Math/log (double b)))))]
    (if (and (Double/isFinite gm) (> gm 0.0))
      gm
      a)))

(defn- worsening-delta
  [{:keys [problem neigh minimizing? cur cur-val cur-eval]}]
  (when-let [mv (p/random-move neigh cur)]
    (let [nv (pr/validate-move problem mv cur cur-val)]
      (when (v/passed? nv)
        (let [ne (pr/evaluate-move problem mv cur cur-eval)
              cur-v (ev/value cur-eval)
              nv-score (ev/value ne)
              worsening (if minimizing?
                          (num/sub nv-score cur-v)
                          (num/sub cur-v nv-score))]
          (when (and (number? worsening)
                     (Double/isFinite (double worsening))
                     (> (double worsening) 0.0))
            (double worsening)))))))

(defn- sample-start-deltas [ctx]
  (let [{:keys [problem samples]} ctx
        cur (pr/problem-random-solution problem)
        cur-val (pr/problem-validate problem cur)]
    (if-not (v/passed? cur-val)
      []
      (let [cur-eval (pr/problem-evaluate problem cur)
            delta-ctx (assoc ctx :cur cur :cur-val cur-val :cur-eval cur-eval)]
        (vec (keep (fn [_] (worsening-delta delta-ctx)) (range samples)))))))

(defn- sample-deltas [problem neigh minimizing? fixed-init?]
  (let [starts (if fixed-init? 1 5)
        samples (if fixed-init? 400 100)
        ctx {:problem problem :neigh neigh :minimizing? minimizing? :samples samples}]
    (mapcat (fn [_] (sample-start-deltas ctx)) (range starts))))

(defn- percentile [arr p]
  (nth arr (min (dec (count arr)) (int (* p (count arr))))))

(defn- temp-bounds [ds]
  (if (empty? ds)
    {:min-temp 1e-4 :max-temp 1.0 :temp 0.01}
    (let [arr (vec (sort ds))
          p75 (percentile arr 0.75)
          p5 (percentile arr 0.05)
          raw-max (/ (- p75) (Math/log 0.8))
          max-temp (if (Double/isFinite raw-max) (max 1e-6 raw-max) 1e300)
          raw-min (/ (- p5) (Math/log 0.01))
          min-temp (min (* 1e-3 max-temp)
                        (max 1e-9 (if (Double/isFinite raw-min) raw-min (* 1e-3 max-temp))))]
      {:min-temp min-temp
       :max-temp max-temp
       :temp (safe-geo-mean min-temp max-temp)})))

(defn calibrate-temps
  "Samples random valid moves across initial solutions to estimate sensible
   {:min-temp ... :max-temp ... :temp} bounds. Validates each initial
   solution before evaluating it."
  [problem neigh minimizing? fixed-init?]
  (temp-bounds (sample-deltas problem neigh minimizing? fixed-init?)))

(defn- checked-bounds [lo hi strict-lt?]
  (when (if strict-lt? (>= lo hi) (> lo hi))
    (throw (ex-info (if strict-lt?
                      ":min-temp must be strictly less than :max-temp"
                      ":min-temp must be <= :max-temp")
                    {:min-temp lo :max-temp hi})))
  {:min-temp lo :max-temp hi :calibrated? false})

(defn- calibrate-ctx [{:keys [problem neigh minimizing? fixed-init?]}]
  (calibrate-temps problem neigh minimizing? fixed-init?))

(defn- min-only-bounds [ctx lo]
  (let [hi (max (double (:max-temp (calibrate-ctx ctx)))
                (let [scaled (* 10.0 lo)]
                  (if (Double/isFinite scaled) scaled Double/MAX_VALUE)))]
    {:min-temp lo :max-temp hi :calibrated? true}))

(defn- max-only-bounds [ctx hi]
  (let [cal (calibrate-ctx ctx)]
    {:min-temp (min (double (:min-temp cal)) (* 1e-3 hi))
     :max-temp hi
     :calibrated? true}))

(defn- calibrated-bounds [ctx strict-lt?]
  (let [cal (calibrate-ctx ctx)
        lo (double (:min-temp cal))
        hi (double (:max-temp cal))]
    {:min-temp (if (and strict-lt? (>= lo hi)) (* 0.1 hi) lo)
     :max-temp hi
     :calibrated? true}))

(defn resolve-temp-bounds
  "Resolves {:min-temp :max-temp :calibrated?} from ctx
   ({:problem :neigh :minimizing? :fixed-init?}) and opts, preserving explicit
   bounds and rejecting invalid/reversed explicit ranges."
  [ctx opts strict-lt?]
  (opt/validate-positive-option! opts :min-temp)
  (opt/validate-positive-option! opts :max-temp)
  (let [exp-min (:min-temp opts)
        exp-max (:max-temp opts)]
    (cond
      (and (some? exp-min) (some? exp-max)) (checked-bounds (double exp-min) (double exp-max) strict-lt?)
      (some? exp-min) (min-only-bounds ctx (double exp-min))
      (some? exp-max) (max-only-bounds ctx (double exp-max))
      :else (calibrated-bounds ctx strict-lt?))))
