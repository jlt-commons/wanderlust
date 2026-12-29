(ns wanderlust.util
  "Utility data structures and selectors used across the library."
  (:require [wanderlust.random :as rng]))

;; ---------------------------------------------------------------------------
;; Constants
;; ---------------------------------------------------------------------------

(def invalid-timestamp -1)
(def invalid-time-span -1)
(def invalid-step-count -1)
(def invalid-move-count -1)
(def invalid-delta -1.0)

;; ---------------------------------------------------------------------------
;; FastLimitedQueue
;; ---------------------------------------------------------------------------

(defrecord FastLimitedQueue [limit state]
  ;; state is an atom {:queue PersistentQueue :set #{}}
  )

(defn fast-limited-queue
  "Creates a limited-size queue that rejects duplicates and evicts the oldest
   item when full."
  [size-limit]
  (when (or (nil? size-limit) (not (integer? size-limit)) (<= size-limit 0))
    (throw (ex-info "Queue size should be > 0." {:size size-limit})))
  (->FastLimitedQueue size-limit (atom {:queue clojure.lang.PersistentQueue/EMPTY :set #{}})))

(defn flq-add
  "Adds e at the tail if not already present, evicting oldest when full.
   Returns true if e was added."
  [^FastLimitedQueue q e]
  (let [{:keys [limit state]} q
        result (atom false)]
    (swap! state
           (fn [{:keys [queue set]}]
             (if (contains? set e)
               {:queue queue :set set}
               (let [queue' (conj queue e)
                     set' (conj set e)]
                 (reset! result true)
                 (if (> (count queue') limit)
                   (let [head (peek queue')
                         queue'' (pop queue')
                         set'' (disj set' head)]
                     {:queue queue'' :set set''})
                   {:queue queue' :set set'})))))
    @result))

(defn flq-add-all [q items]
  (reduce (fn [modified e] (or (flq-add q e) modified)) false items))

(defn flq-remove
  "Removes and returns the oldest item, or nil if empty."
  [^FastLimitedQueue q]
  (let [{:keys [state]} q
        head (atom nil)]
    (swap! state
           (fn [{:keys [queue set] :as st}]
             (if (empty? queue)
               st
               (let [h (peek queue)]
                 (reset! head h)
                 {:queue (pop queue) :set (disj set h)}))))
    @head))

(defn flq-contains? [^FastLimitedQueue q e]
  (contains? (:set @(:state q)) e))

(defn flq-size [^FastLimitedQueue q]
  (count (:set @(:state q))))

(defn flq-size-limit [^FastLimitedQueue q] (:limit q))

(defn flq-clear! [^FastLimitedQueue q]
  (reset! (:state q) {:queue clojure.lang.PersistentQueue/EMPTY :set #{}}))

;; ---------------------------------------------------------------------------
;; Roulette selection
;; ---------------------------------------------------------------------------

(defn- validate-roulette-args! [items weights]
  (when (nil? items)
    (throw (ex-info "List of items can not be null." {})))
  (when (nil? weights)
    (throw (ex-info "List of weights can not be null." {})))
  (when (not= (count items) (count weights))
    (throw (ex-info "Item and weight lists should be of the same size."
                    {:items (count items) :weights (count weights)}))))

(defn- roulette-total [weights]
  (reduce (fn [acc w]
            (when (nil? w)
              (throw (ex-info "Null elements not allowed in weights list." {})))
            (when (< w 0)
              (throw (ex-info "Negative weights not allowed." {:weight w})))
            (+ acc (double w)))
          0.0
          weights))

(defn- roulette-pick [items weights r]
  (loop [i 0 remaining r]
    (let [w (double (nth weights i))]
      (if (or (and (> w 0.0) (< remaining w))
              (= i (dec (count items))))
        (nth items i)
        (recur (inc i) (- remaining w))))))

(defn roulette-select
  "Selects an item proportionally to non-negative weights. Returns nil when
   items is empty or all weights are zero."
  ([items weights]
   (roulette-select items weights nil))
  ([items weights random-double-fn]
   (validate-roulette-args! items weights)
   (when (seq items)
     (let [total (roulette-total weights)]
       (when (> total 0.0)
         (let [rnd (if random-double-fn (random-double-fn) (rng/rand-double))]
           (roulette-pick items weights (double (* rnd total)))))))))

;; ---------------------------------------------------------------------------
;; Set utilities
;; ---------------------------------------------------------------------------

(defn random-element
  "Selects a uniformly random element from a non-empty set."
  ([set] (random-element set nil))
  ([set rnd-int-fn]
   (when (empty? set)
     (throw (ex-info "Cannot select a random element from an empty set." {})))
   (let [n (count set)
         idx (if rnd-int-fn (rnd-int-fn n) (rng/uniform n))]
     (nth (seq set) idx))))

(defn- scan-subset [items size rnd-double-fn]
  (let [n (count items)]
    (loop [remaining-to-select size
           remaining-to-scan n
           idx 0
           acc (transient #{})]
      (if (or (zero? remaining-to-select) (>= idx n))
        (persistent! acc)
        (let [item (nth items idx)
              p (/ (double remaining-to-select) (double remaining-to-scan))
              rnd (if rnd-double-fn (rnd-double-fn) (rng/rand-double))
              choose? (or (= remaining-to-select remaining-to-scan)
                          (< (double rnd) p))]
          (if choose?
            (recur (dec remaining-to-select) (dec remaining-to-scan) (inc idx) (conj! acc item))
            (recur remaining-to-select (dec remaining-to-scan) (inc idx) acc)))))))

(defn random-subset
  "Selects a uniformly random subset of the given size from set. Returns a set."
  ([set size] (random-subset set size nil))
  ([set size rnd-double-fn]
   (when (or (< size 0) (> size (count set)))
     (throw (ex-info "Desired subset size should be a number in [0,|set|]."
                     {:size size :set-size (count set)})))
   (scan-subset (vec set) size rnd-double-fn)))

;; ---------------------------------------------------------------------------
;; SubsetIterator and solution iterator protocol
;; ---------------------------------------------------------------------------

(defprotocol SolutionIterator
  (has-next? [it] "Returns true if more solutions remain.")
  (next-solution [it] "Returns the next solution; throws when exhausted."))

(defn combinations
  "Lazy sequence of all k-element subsets (as vectors) of items in order."
  [items k]
  (cond
    (zero? k) (list [])
    (< (count items) k) ()
    :else
    (let [x (first items)
          more (rest items)]
      (lazy-cat
       (map #(into [x] %) (combinations more (dec k)))
       (combinations more k)))))

(defn subset-seq
  "Lazy sequence of all subsets as vectors within the inclusive size range."
  [items min-size max-size]
  (let [v (vec items)
        n (count v)
        sizes (range min-size (inc (min max-size n)))]
    (mapcat (fn [k] (combinations v k)) sizes)))

(defn next-from-cursor!
  "Advances cursor atom current to the next seq item and returns (transform item)."
  [current empty-message transform]
  (let [s (seq @current)]
    (when-not s
      (throw (ex-info empty-message {:type :no-such-element})))
    (let [item (first s)]
      (reset! current (rest s))
      (transform item))))

(defrecord LazySubsetIterator [current]
  SolutionIterator
  (has-next? [_] (boolean (seq @current)))
  (next-solution [_]
    (next-from-cursor! current "No more subsets to be generated." #(into #{} %))))

(defn subset-iterator
  "Creates a SolutionIterator over all subsets of items within the size bounds."
  ([items fixed-size] (subset-iterator items fixed-size fixed-size))
  ([items min-size max-size]
   (when (nil? items)
     (throw (ex-info "Items can not be null." {})))
   (when (empty? items)
     (throw (ex-info "Error while creating subset iterator: no items to select from." {})))
   (let [n (count items)]
     (when (< min-size 0)
       (throw (ex-info "Error while creating subset iterator: minimum subset size should not be negative." {:min min-size})))
     (when (> min-size n)
       (throw (ex-info "Error while creating subset iterator: minimum subset size can not be larger than number of items." {:min min-size :n n})))
     (when (> min-size max-size)
       (throw (ex-info "Error while creating subset iterator: minimum subset size can not be larger than maximum subset size." {:min min-size :max max-size})))
     (->LazySubsetIterator (atom (seq (subset-seq (vec items) min-size max-size)))))))

(defrecord SeqSolutionIterator [current]
  SolutionIterator
  (has-next? [_] (boolean (seq @current)))
  (next-solution [_]
    (next-from-cursor! current "No more solutions." identity)))

(defn seq-solution-iterator
  "Creates a SolutionIterator over a lazy sequence of solutions."
  [xs]
  (->SeqSolutionIterator (atom (seq xs))))
