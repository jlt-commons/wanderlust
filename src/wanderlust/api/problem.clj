(ns wanderlust.api.problem
  "Problem adapter for the declarative API: exact scores and penalties,
   stateful evaluation maps, hard and soft constraints, and delta evaluation."
  (:require [wanderlust.protocols :as p]
            [wanderlust.evaluation :as ev]
            [wanderlust.validation :as v]
            [wanderlust.numeric :as num]
            [wanderlust.problem :as pr]))

;; ---------------------------------------------------------------------------
;; Evaluation and validation records
;; ---------------------------------------------------------------------------

(defrecord WrapEvaluation [raw value]
  ev/IEvaluation
  (value [_] value))

(extend-protocol p/IValued
  WrapEvaluation
  (eval-value [this] (:value this)))

(defn wrap-evaluation
  "Wraps a raw score (number or {:value ...}) after validating that its value
   is a finite number."
  [raw]
  (let [v (try (p/eval-value raw)
               (catch Throwable t
                 (throw t)))]
    (when-not (number? v)
      (throw (ex-info "Objective :score must return a number or {:value number}"
                      {:returned raw})))
    (when-not (num/finite? v)
      (throw (ex-info "Objective :score must return a finite number (got NaN or Infinity)"
                      {:score v :evaluation raw})))
    (->WrapEvaluation raw v)))

(defrecord WrapPenalizingValidation [raw-penalty dval]
  v/IValidation
  (passed? [_] (<= (double dval) 0.0))
  v/IPenalizingValidation
  (penalty [_] (if (> (double dval) 0.0) (double dval) 0.0)))

(extend-protocol p/IValued
  WrapPenalizingValidation
  (eval-value [_] (:raw-penalty _)))

(defn wrap-penalizing-validation
  "Wraps a soft constraint penalty return value. Validates finite number,
   normalizes negative values to zero, and preserves exact raw numbers."
  [raw]
  (when-not (number? raw)
    (throw (ex-info "Soft constraint :penalty must return a number" {:returned raw})))
  (let [d (double raw)]
    (when-not (Double/isFinite d)
      (throw (ex-info "Soft constraint :penalty must return a finite number (got NaN or Infinity)"
                      {:returned raw})))
    (if (< d 0.0)
      (->WrapPenalizingValidation (if (integer? raw) 0 0.0) 0.0)
      (->WrapPenalizingValidation raw d))))

(defrecord HardValidation [passed-map overall-passed]
  v/IValidation
  (passed? [_] (boolean overall-passed)))

(defrecord ApiPenalizedEvaluation [raw-evaluation base-value score
                                   soft-vals penalties-map soft-names]
  ev/IEvaluation
  (value [_] score))

(extend-protocol p/IValued
  ApiPenalizedEvaluation
  (eval-value [this] (:score this)))

;; ---------------------------------------------------------------------------
;; Problem description preparation
;; ---------------------------------------------------------------------------

(defn soft-name [idx sc] (or (:name sc) (keyword (str "soft-" idx))))

(defn- validate-soft-constraints! [soft-constraints]
  (let [seen (atom #{})]
    (doseq [[idx sc] (map-indexed vector soft-constraints)]
      (when-not (fn? (:penalty sc))
        (throw (ex-info "Soft constraint must define a :penalty function" {:constraint sc})))
      (let [cname (soft-name idx sc)]
        (when (contains? @seen cname)
          (throw (ex-info (str "Duplicate soft constraint :name " cname
                               " (names must be unique across all soft constraints)")
                          {:name cname :index idx})))
        (swap! seen conj cname)))))

(defn validate-problem!
  [{:keys [goal score hard-constraints soft-constraints] :as prob}]
  (when-not (map? prob)
    (throw (ex-info "Problem must be a map" {:problem prob})))
  (when-not (#{:minimize :maximize} goal)
    (throw (ex-info "Problem :goal must be :minimize or :maximize" {:goal goal})))
  (when-not (contains? prob :init)
    (throw (ex-info "Problem must specify :init (a 0-arity fn or fixed starting solution)" {})))
  (when-not (fn? score)
    (throw (ex-info "Problem must specify a :score function" {:score score})))
  (doseq [hc hard-constraints]
    (when-not (fn? (:check hc))
      (throw (ex-info "Hard constraint must define a :check function" {:constraint hc}))))
  (validate-soft-constraints! soft-constraints)
  true)

;; ---------------------------------------------------------------------------
;; API Problem record helpers
;; ---------------------------------------------------------------------------

(defn- eval-raw [e]
  (cond
    (instance? WrapEvaluation e) (:raw e)
    (instance? ApiPenalizedEvaluation e) (eval-raw (:raw-evaluation e))
    :else e))

(defn- combine-penalties [base-value minimizing? {:keys [soft-vals soft-objs soft-names]}]
  (let [total-pen (reduce (fn [tot sobj]
                            (num/add tot (:raw-penalty (get soft-vals sobj))))
                          0
                          soft-objs)
        score (if minimizing?
                (num/add base-value total-pen)
                (num/sub base-value total-pen))]
    (when-not (Double/isFinite (double score))
      (throw (ex-info "Combined objective + soft-constraint penalties overflowed to non-finite double"
                      {:value score})))
    (let [penalties-map (reduce (fn [m sobj]
                                  (let [pv (get soft-vals sobj)
                                        cname (get soft-names sobj)]
                                    (assoc m cname (:raw-penalty pv))))
                                {}
                                soft-objs)]
      {:score score :penalties penalties-map})))

(defn- make-penalized-evaluation [raw-base minimizing? soft-info]
  (let [base-value (p/eval-value raw-base)
        {:keys [score penalties]} (combine-penalties base-value minimizing? soft-info)]
    (->ApiPenalizedEvaluation raw-base base-value score
                              (:soft-vals soft-info) penalties (:soft-names soft-info))))

(defn- soft-info [desc soft-vals]
  {:soft-vals soft-vals :soft-objs (:soft-objs desc) :soft-names (:soft-names desc)})

(defn- wrap-hard-validations [hard-constraints solution]
  (let [pmap (reduce (fn [m [idx hc]]
                       (let [ok (boolean ((:check hc) solution))]
                         (assoc m idx (v/simple-validation ok))))
                     {}
                     (map-indexed vector hard-constraints))]
    (->HardValidation pmap (every? v/passed? (vals pmap)))))

(defn- evaluate-soft-full [soft-constraints solution]
  (reduce (fn [m [idx sc]]
            (assoc m idx (wrap-penalizing-validation ((:penalty sc) solution))))
          {}
          (map-indexed vector soft-constraints)))

(defn- eval-full [desc solution]
  (let [raw-base (wrap-evaluation ((:score desc) solution))
        soft (:soft desc)]
    (if (empty? soft)
      raw-base
      (make-penalized-evaluation raw-base (:minimizing? desc)
                                 (soft-info desc (evaluate-soft-full soft solution))))))

(defn- delta-raw-base [desc {:keys [user-move cur-solution cur-evaluation applied]}]
  (let [res (when-let [score-delta (:score-delta desc)]
              (score-delta user-move cur-solution (eval-raw cur-evaluation)))]
    (wrap-evaluation (if (some? res) res ((:score desc) @applied)))))

(defn- delta-soft-vals [desc {:keys [user-move cur-solution cur-evaluation applied]}]
  (let [cur-vals (if (instance? ApiPenalizedEvaluation cur-evaluation)
                   (:soft-vals cur-evaluation)
                   {})
        soft (:soft desc)]
    (reduce (fn [m idx]
              (let [sc (nth soft idx)
                    pd (:penalty-delta sc)
                    cur-val (get cur-vals idx)
                    raw-pen (if pd
                              (let [cur-pen (if cur-val (:raw-penalty cur-val) 0)]
                                (pd user-move cur-solution cur-pen))
                              ((:penalty sc) @applied))]
                (assoc m idx (wrap-penalizing-validation raw-pen))))
            {}
            (range (count soft)))))

(defn- delta-hard-validations [desc move cur-solution cur-validation]
  (let [hard (:hard desc)
        user-move (p/unwrap-move move)
        applied (delay (p/apply-move move cur-solution))
        cur-map (when (instance? HardValidation cur-validation)
                  (:passed-map cur-validation))
        pmap (reduce (fn [m idx]
                       (let [hc (nth hard idx)
                             cd (:check-delta hc)
                             cur-passed (if cur-map
                                          (v/passed? (get cur-map idx))
                                          (boolean ((:check hc) cur-solution)))
                             ok (if cd
                                  (boolean (cd user-move cur-solution cur-passed))
                                  (boolean ((:check hc) @applied)))]
                         (assoc m idx (v/simple-validation ok))))
                     {}
                     (range (count hard)))]
    (->HardValidation pmap (every? v/passed? (vals pmap)))))

(defn- prepare
  "Normalizes problem map into an internal descriptor."
  [prob]
  (validate-problem! prob)
  (let [minimizing? (= (:goal prob) :minimize)
        hard (vec (:hard-constraints prob))
        soft (vec (:soft-constraints prob))
        soft-objs (vec (range (count soft)))
        soft-names (into {} (map-indexed (fn [idx sc] [idx (soft-name idx sc)]) soft))]
    {:raw-problem prob
     :minimizing? minimizing?
     :score (:score prob)
     :score-delta (:score-delta prob)
     :init (:init prob)
     :hard hard
     :soft soft
     :soft-objs soft-objs
     :soft-names soft-names}))

(defrecord ApiProblem [desc]
  pr/Problem
  (problem-evaluate [_ solution] (eval-full desc solution))
  (problem-validate [_ solution]
    (let [hard (:hard desc)]
      (if (empty? hard) v/passed (wrap-hard-validations hard solution))))
  (problem-minimizing? [_] (:minimizing? desc))
  (problem-random-solution [_]
    (let [init (:init desc)]
      (if (fn? init) (init) init)))

  pr/DeltaProblem
  (problem-evaluate-move [_ move cur-solution cur-evaluation]
    (let [user-move (p/unwrap-move move)
          applied (delay (p/apply-move move cur-solution))
          ctx {:user-move user-move :cur-solution cur-solution
               :cur-evaluation cur-evaluation :applied applied}
          raw-base (delta-raw-base desc ctx)
          soft (:soft desc)]
      (if (empty? soft)
        raw-base
        (make-penalized-evaluation raw-base (:minimizing? desc)
                                   (soft-info desc (delta-soft-vals desc ctx))))))
  (problem-validate-move [_ move cur-solution cur-validation]
    (let [hard (:hard desc)]
      (if (empty? hard) v/passed (delta-hard-validations desc move cur-solution cur-validation)))))

(extend-protocol p/IValued
  HardValidation
  (eval-value [_] 0))

(defn build-problem
  "Builds {:problem ApiProblem :desc desc :minimizing? bool :soft-entries ...}
   from a problem map."
  [prob]
  (let [desc (prepare prob)
        problem (->ApiProblem desc)
        soft-entries (mapv (fn [idx]
                             [(soft-name idx (nth (:soft prob) idx)) idx])
                           (range (count (:soft prob))))]
    {:problem problem
     :desc desc
     :minimizing? (:minimizing? desc)
     :soft-entries soft-entries
     :fixed-init? (not (fn? (:init prob)))}))

;; ---------------------------------------------------------------------------
;; Evaluation extraction for results/history
;; ---------------------------------------------------------------------------

(defn extract-evaluation
  "Returns {:score exact :evaluation raw-base-or-value :penalties map?}."
  [evaluation minimizing? soft-entries]
  (cond
    (nil? evaluation) {:score nil :evaluation nil}
    (instance? WrapEvaluation evaluation)
    {:score (:value evaluation) :evaluation (:raw evaluation)}
    (instance? ApiPenalizedEvaluation evaluation)
    {:score (:score evaluation)
     :evaluation (eval-raw (:raw-evaluation evaluation))
     :penalties (:penalties-map evaluation)}
    :else
    (let [v (ev/value evaluation)]
      {:score v :evaluation v})))

(defn evaluation-score [evaluation]
  (when evaluation (ev/value evaluation)))
