(ns wanderlust.api.tabu
  "Tabu memory constructors for the declarative API: full-solution, move-only,
   move+solution, record/check, and custom state-machine forms."
  (:require [wanderlust.protocols :as p]
            [wanderlust.random :as rng]
            [wanderlust.search.algo.tabu :as st]
            [jolt.scheme :as scheme]))

(defn- fn-arities
  "Returns the set of fixed arities of f, or :variadic if f accepts all arities.
   Uses Jolt's Scheme procedure-arity-mask for exact introspection."
  [f]
  (let [mask (scheme/call "procedure-arity-mask" f)]
    (if (neg? mask)
      :variadic
      (set (for [n (range 0 16)
                 :when (bit-test mask n)]
             n)))))

(defn classify-tabu-fn
  [f]
  (let [arities (fn-arities f)]
    (cond
      (= arities #{1}) :unary
      (= arities #{2}) :binary
      :else
      (throw (ex-info (str "Ambiguous :tabu function arity (e.g. variadic/composed functions like "
                           "comp, partial, or juxt). Wrap explicitly in (fn [move] ...) for move-only "
                           "or (fn [move sol] ...) for move+solution, or use {:record ... :check ...}.")
                      {:arities arities})))))

(defn- integer-tenure [tabu-size]
  (when (<= tabu-size 0)
    (throw (ex-info ":tabu-size must be > 0" {:tabu-size tabu-size})))
  {:tenure-fn (constantly (long tabu-size)) :max-tenure (long tabu-size)})

(defn- range-tenure [lo hi]
  (when-not (and (integer? lo) (integer? hi))
    (throw (ex-info ":tabu-size [min max] bounds must be integers" {:tabu-size [lo hi]})))
  (let [lo (long lo) hi (long hi)]
    (when (or (<= lo 0) (> lo hi))
      (throw (ex-info ":tabu-size [min max] must satisfy 0 < min <= max" {:tabu-size [lo hi]})))
    {:tenure-fn (fn [] (+ lo (rng/uniform (inc (- hi lo)))))
     :max-tenure hi}))

(defn make-tenure-fn
  "Returns {:tenure-fn f :max-tenure n} for a positive integer or [min max]."
  [tabu-size]
  (cond
    (nil? tabu-size) {:tenure-fn (constantly 10) :max-tenure 10}
    (integer? tabu-size) (integer-tenure tabu-size)
    (and (vector? tabu-size) (= 2 (count tabu-size)))
    (range-tenure (first tabu-size) (second tabu-size))
    :else (throw (ex-info ":tabu-size must be a positive integer or [min max] vector"
                          {:tabu-size tabu-size}))))

(defn- attribute-tabu? [step expires attrs]
  (boolean
   (some (fn [a]
           (when-let [exp (get expires a)]
             (> (long exp) step)))
         attrs)))

(defn- prune-expires [expires step prune-threshold]
  (if (> (count expires) prune-threshold)
    (into {} (filter (fn [[_ e]] (> (long e) step))) expires)
    expires))

(defn- register-attribute! [{:keys [v-step v-expires tenure-fn record-fn prune-threshold]}
                            applied-move prev-sol new-sol]
  (let [step (long (swap! v-step inc))
        exp (+ step (long (tenure-fn)))
        attrs (record-fn applied-move prev-sol new-sol)
        updated (reduce (fn [m a] (assoc m a exp)) @v-expires attrs)]
    (reset! v-expires (prune-expires updated step prune-threshold))))

(defn- make-attribute-memory [tenure-fn max-tenure record-fn check-fn]
  (let [ctx {:v-step (atom 0)
             :v-expires (atom {})
             :tenure-fn tenure-fn
             :record-fn record-fn
             :prune-threshold (max 64 (* 4 (long max-tenure)))}]
    (reify
      st/TabuMemory
      (is-tabu? [_ move cur-sol]
        (attribute-tabu? (long @(:v-step ctx)) @(:v-expires ctx) (check-fn move cur-sol)))
      (register-visited! [_ _ _] nil)
      (clear-tabu-memory! [_]
        (reset! (:v-step ctx) 0)
        (reset! (:v-expires ctx) {}))
      st/TransitionTabuMemory
      (register-transition! [_ new-sol applied-move prev-sol]
        (when (some? applied-move)
          (register-attribute! ctx applied-move prev-sol new-sol))))))

(defn- make-state-machine-memory [init-spec tabu?-fn reg-fn]
  (let [init-val (fn [] (if (fn? init-spec) (init-spec) init-spec))
        v-mem (atom (init-val))]
    (reify
      st/TabuMemory
      (is-tabu? [_ move cur-sol]
        (boolean (tabu?-fn @v-mem (p/unwrap-move move) cur-sol)))
      (register-visited! [_ _ _] nil)
      (clear-tabu-memory! [_] (reset! v-mem (init-val)))
      st/TransitionTabuMemory
      (register-transition! [_ new-sol applied-move prev-sol]
        (when (some? applied-move)
          (reset! v-mem
                  (reg-fn @v-mem (p/unwrap-move applied-move) prev-sol new-sol)))))))

(defn- full-solution-memory [tenure-fn max-tenure]
  (make-attribute-memory
   tenure-fn max-tenure
   (fn [_applied-move prev-sol _new-sol] [prev-sol])
   (fn [cand-move cur-sol] [(p/apply-move cand-move cur-sol)])))

(defn- unary-tabu-memory [tenure-fn max-tenure tabu]
  (make-attribute-memory
   tenure-fn max-tenure
   (fn [applied-move _prev _new] (tabu (p/unwrap-move applied-move)))
   (fn [cand-move _cur] (tabu (p/unwrap-move cand-move)))))

(defn- binary-tabu-memory [tenure-fn max-tenure tabu]
  (make-attribute-memory
   tenure-fn max-tenure
   (fn [applied-move prev _new] (tabu (p/unwrap-move applied-move) prev))
   (fn [cand-move cur]
     (tabu (p/unwrap-move cand-move) (p/apply-move cand-move cur)))))

(defn- fn-tabu-memory [tenure-fn max-tenure tabu]
  (case (classify-tabu-fn tabu)
    :unary (unary-tabu-memory tenure-fn max-tenure tabu)
    :binary (binary-tabu-memory tenure-fn max-tenure tabu)))

(defn- record-tabu-memory [tenure-fn max-tenure tabu]
  (let [rec-fn (:record tabu)
        chk-fn (or (:check tabu) rec-fn)]
    (when-not (fn? rec-fn)
      (throw (ex-info ":tabu :record must be a function [move prev-sol]" {:tabu tabu})))
    (when-not (fn? chk-fn)
      (throw (ex-info ":tabu :check must be a function [move cur-sol]" {:tabu tabu})))
    (make-attribute-memory
     tenure-fn max-tenure
     (fn [applied-move prev _new] (rec-fn (p/unwrap-move applied-move) prev))
     (fn [cand-move cur] (chk-fn (p/unwrap-move cand-move) cur)))))

(defn- state-machine-tabu-memory [tabu]
  (when-not (fn? (:tabu? tabu))
    (throw (ex-info ":tabu :tabu? must be a function" {:tabu tabu})))
  (when-not (fn? (:register tabu))
    (throw (ex-info ":tabu :register must be a function" {:tabu tabu})))
  (make-state-machine-memory (:init tabu) (:tabu? tabu) (:register tabu)))

(defn- map-tabu-memory [tenure-fn max-tenure tabu]
  (cond
    (contains? tabu :record) (record-tabu-memory tenure-fn max-tenure tabu)
    (and (contains? tabu :tabu?) (contains? tabu :register)) (state-machine-tabu-memory tabu)
    :else (throw (ex-info "Invalid :tabu map: expected {:record ... :check ...} or {:init ... :tabu? ... :register ...}"
                          {:keys (keys tabu)}))))

(defn build-tabu-memory
  "Constructs a tabu memory from {:tabu-size ... :tabu ...}."
  [{:keys [tabu-size tabu]}]
  (let [{:keys [tenure-fn max-tenure]} (make-tenure-fn tabu-size)]
    (cond
      (satisfies? st/TabuMemory tabu) tabu
      (nil? tabu) (full-solution-memory tenure-fn max-tenure)
      (fn? tabu) (fn-tabu-memory tenure-fn max-tenure tabu)
      (map? tabu) (map-tabu-memory tenure-fn max-tenure tabu)
      :else (throw (ex-info "Invalid :tabu option: expected fn, map, or TabuMemory"
                            {:tabu tabu})))))
