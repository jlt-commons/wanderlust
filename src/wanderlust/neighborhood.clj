(ns wanderlust.neighborhood
  "Built-in neighborhoods, typed move records, and neighborhood combinators
   for the declarative API."
  (:require [wanderlust.protocols :as p]
            [wanderlust.random :as rng]
            [wanderlust.neighborhood.combinators :as comb])
  (:import [clojure.lang IEditableCollection]))

;; ---------------------------------------------------------------------------
;; Public helpers
;; ---------------------------------------------------------------------------

(defn apply-move
  "Applies a move (built-in record, BoundMove, ReplaceMove, or custom IMove)
   to solution, returning the resulting neighbor solution."
  [move solution]
  (p/apply-move move solution))

(defn move-type
  "Returns the move-type keyword for a move, or nil. Explicit metadata on the
   move takes precedence over its IMoveType implementation."
  [move]
  (or (:wanderlust.neighborhood/move-type (meta move))
      (p/move-type move)))

(defn- as-vector [v]
  (if (vector? v) v (vec v)))

(defn- vec-swap [v i j]
  (let [v (as-vector v)
        vi (nth v i)
        vj (nth v j)]
    (assoc v i vj j vi)))

(defn- editable-transient [v]
  (if (instance? IEditableCollection v)
    (transient v)
    (transient (into [] v))))

(defn- vec-reverse-range [v i j]
  (let [t (editable-transient v)]
    (loop [lo i hi j]
      (if (< lo hi)
        (let [a (nth t lo)
              b (nth t hi)]
          (assoc! t lo b)
          (assoc! t hi a)
          (recur (inc lo) (dec hi)))
        (persistent! t)))))

(defn- vec-reverse-circular [v i j]
  (let [v (as-vector v)]
    (if (<= i j)
      (vec-reverse-range v i j)
      (let [n (long (count v))
            positions (vec (concat (range i n) (range 0 (inc j))))
            m (count positions)
            t (editable-transient v)]
        (loop [k 0]
          (if (< k m)
            (let [pos (nth positions k)
                  val (nth v (nth positions (- (dec m) k)))]
              (assoc! t pos val)
              (recur (inc k)))
            (persistent! t)))))))

(defn- vec-insert [v from to]
  (let [v (as-vector v)]
    (if (== from to)
      v
      (let [elem (nth v from)]
        (if (< from to)
          (into (subvec v 0 from)
                (concat (subvec v (inc from) (inc to)) [elem] (subvec v (inc to))))
          (into (conj (subvec v 0 to) elem)
                (concat (subvec v to from) (subvec v (inc from)))))))))

;; ---------------------------------------------------------------------------
;; Built-in Move records
;; ---------------------------------------------------------------------------

(defrecord Swap [i j]
  p/IMove
  (apply-move [_ sol] (vec-swap sol i j))
  p/IMoveType
  (move-type [_] :swap))

(defrecord TwoOpt [i j]
  p/IMove
  (apply-move [_ sol] (vec-reverse-range sol i j))
  p/IMoveType
  (move-type [_] :two-opt))

(defrecord TwoOptCircular [i j]
  p/IMove
  (apply-move [_ sol] (vec-reverse-circular sol i j))
  p/IMoveType
  (move-type [_] :two-opt-circular))

(defrecord Insert [from to]
  p/IMove
  (apply-move [_ sol] (vec-insert sol from to))
  p/IMoveType
  (move-type [_] :insert))

(defrecord SubsetSwap [add remove]
  p/IMove
  (apply-move [_ sol] (-> sol (disj remove) (conj add)))
  p/IMoveType
  (move-type [_] :subset-swap))

(defrecord SubsetAdd [add]
  p/IMove
  (apply-move [_ sol] (conj sol add))
  p/IMoveType
  (move-type [_] :subset-add))

(defrecord SubsetRemove [remove]
  p/IMove
  (apply-move [_ sol] (disj sol remove))
  p/IMoveType
  (move-type [_] :subset-remove))

(defrecord Assign [k val]
  p/IMove
  (apply-move [_ sol] (assoc sol k val))
  p/IMoveType
  (move-type [_] :assign))

(defrecord PairSwap [k1 k2]
  p/IMove
  (apply-move [_ sol]
    (let [v1 (get sol k1)
          v2 (get sol k2)]
      (assoc sol k1 v2 k2 v1)))
  p/IMoveType
  (move-type [_] :pair-swap))

(def ->ReplaceMove comb/->ReplaceMove)
(def ->BoundMove comb/->BoundMove)

;; ---------------------------------------------------------------------------
;; Permutation / Vector Neighborhoods
;; ---------------------------------------------------------------------------

(defn- two-distinct-indices [n]
  (let [i (rng/uniform n)
        j (rng/uniform (dec n))
        j (if (>= j i) (inc j) j)]
    (if (< i j) [i j] [j i])))

(defn- two-ordered-distinct-indices
  "Two distinct indices with the draw order preserved, so both i < j and i > j
   occur (needed for wrapping circular moves)."
  [n]
  (let [i (rng/uniform n)
        j (rng/uniform (dec n))
        j (if (>= j i) (inc j) j)]
    [i j]))

(def swap
  "Swaps two distinct indices i < j in a vector solution. Move: #Swap, move-type :swap."
  (reify p/INeighborhood
    (random-move [_ sol]
      (let [n (long (count sol))]
        (when (>= n 2)
          (let [[i j] (two-distinct-indices n)]
            (Swap. i j)))))
    (all-moves [_ sol]
      (let [n (long (count sol))]
        (vec (for [i (range n) j (range (inc i) n)]
               (Swap. i j)))))
    (num-moves [_ sol]
      (let [n (long (count sol))]
        (quot (* n (dec n)) 2)))))

(def two-opt
  "Reverses contiguous subsequence i..j (inclusive, i < j). Move: #TwoOpt."
  (reify p/INeighborhood
    (random-move [_ sol]
      (let [n (long (count sol))]
        (when (>= n 2)
          (let [[i j] (two-distinct-indices n)]
            (TwoOpt. i j)))))
    (all-moves [_ sol]
      (let [n (long (count sol))]
        (vec (for [i (range n) j (range (inc i) n)]
               (TwoOpt. i j)))))
    (num-moves [_ sol]
      (let [n (long (count sol))]
        (quot (* n (dec n)) 2)))))

(def two-opt-circular
  "Reverses subsequence i..j in a cyclic vector, wrapping when i > j."
  (reify p/INeighborhood
    (random-move [_ sol]
      (let [n (long (count sol))]
        (when (>= n 2)
          (let [[i j] (two-ordered-distinct-indices n)]
            (TwoOptCircular. i j)))))
    (all-moves [_ sol]
      (let [n (long (count sol))]
        (vec (for [i (range n) j (range n) :when (not= i j)]
               (TwoOptCircular. i j)))))
    (num-moves [_ sol]
      (let [n (long (count sol))]
        (* n (dec n))))))

(def insert
  "Removes element at index from and inserts it at index to (from != to)."
  (reify p/INeighborhood
    (random-move [_ sol]
      (let [n (long (count sol))]
        (when (>= n 2)
          (let [from (rng/uniform n)
                to (rng/uniform (dec n))
                to (if (>= to from) (inc to) to)]
            (Insert. from to)))))
    (all-moves [_ sol]
      (let [n (long (count sol))]
        (vec (for [from (range n) to (range n) :when (not= from to)]
               (Insert. from to)))))
    (num-moves [_ sol]
      (let [n (long (count sol))]
        (* n (dec n))))))

;; ---------------------------------------------------------------------------
;; Subset Neighborhoods
;; ---------------------------------------------------------------------------

(defn- pick-random-from-set [s]
  (let [n (count s)
        idx (rng/uniform n)]
    (nth (seq s) idx)))

(defn- count-unselected [domain-vec domain-set sol]
  (let [d (long (count domain-vec))
        s (long (count sol))]
    (if (< s d)
      (- d (count (filter #(contains? domain-set %) sol)))
      (count (remove #(contains? sol %) domain-vec)))))

(defn- pick-random-unselected [domain-vec sol u]
  (let [d (long (count domain-vec))]
    (if (>= (* 2 u) d)
      (loop []
        (let [cand (nth domain-vec (rng/uniform d))]
          (if (contains? sol cand)
            (recur)
            cand)))
      (let [unselected (filterv #(not (contains? sol %)) domain-vec)]
        (nth unselected (rng/uniform (count unselected)))))))

(defn- distinct-vec [coll]
  (if (set? coll)
    (vec coll)
    (vec (distinct (seq coll)))))

(defn subset-swap
  "Fixed-size subset neighborhood: removes one selected item and adds one
   unselected item from domain. Move #SubsetSwap, move-type :subset-swap."
  [domain]
  (let [domain-vec (distinct-vec domain)
        domain-set (set domain-vec)]
    (reify p/INeighborhood
      (random-move [_ sol]
        (let [s (long (count sol))
              u (count-unselected domain-vec domain-set sol)]
          (when (and (> s 0) (> u 0))
            (SubsetSwap. (pick-random-unselected domain-vec sol u)
                         (pick-random-from-set sol)))))
      (all-moves [_ sol]
        (let [unselected (remove #(contains? sol %) domain-vec)]
          (vec (for [rem sol
                     add unselected]
                 (SubsetSwap. add rem)))))
      (num-moves [_ sol]
        (let [s (long (count sol))
              u (count-unselected domain-vec domain-set sol)]
          (* s u))))))

(defn- perturbation-bounds [min-size max-size d]
  (when (and (some? min-size) (not (integer? min-size)))
    (throw (ex-info ":min-size must be an integer" {:min-size min-size})))
  (when (and (some? max-size) (not (integer? max-size)))
    (throw (ex-info ":max-size must be an integer" {:max-size max-size})))
  (let [lo (long (or min-size 0))
        hi (long (or max-size d))]
    (when (or (< lo 0) (> hi d) (> lo hi))
      (throw (ex-info "Invalid subset size bounds" {:min-size lo :max-size hi :domain-size d})))
    [lo hi]))

(defn- perturbation-counts [s u lo hi]
  [(if (< s hi) u 0)
   (if (> s lo) s 0)
   (if (and (> s 0) (> u 0)) (* s u) 0)])

(defn- random-perturbation-move [domain-vec sol lo hi]
  (let [s (long (count sol))
        u (count-unselected domain-vec (set domain-vec) sol)
        [n-add n-rem _] (perturbation-counts s u lo hi)
        n-swap (* s u)
        total (+ n-add n-rem n-swap)]
    (when (> total 0)
      (let [r (rng/uniform total)]
        (cond
          (< r n-add) (SubsetAdd. (pick-random-unselected domain-vec sol u))
          (< r (+ n-add n-rem)) (SubsetRemove. (pick-random-from-set sol))
          :else (SubsetSwap. (pick-random-unselected domain-vec sol u)
                             (pick-random-from-set sol)))))))

(defn- all-perturbation-moves [domain-vec sol lo hi]
  (let [s (long (count sol))
        unselected (filterv #(not (contains? sol %)) domain-vec)]
    (vec (concat
          (when (< s hi) (map #(SubsetAdd. %) unselected))
          (when (> s lo) (map #(SubsetRemove. %) sol))
          (when (and (> s 0) (seq unselected))
            (for [rem sol add unselected] (SubsetSwap. add rem)))))))

(defn- perturbation-num-moves [domain-vec sol lo hi]
  (let [s (long (count sol))
        u (count-unselected domain-vec (set domain-vec) sol)]
    (reduce + (perturbation-counts s u lo hi))))

(defn subset-perturbation
  "Variable-size subset neighborhood allowing additions, removals, and single
   swaps within optional {:min-size lo :max-size hi} bounds."
  ([domain] (subset-perturbation domain {}))
  ([domain {:keys [min-size max-size]}]
   (let [domain-vec (distinct-vec domain)
         [lo hi] (perturbation-bounds min-size max-size (count domain-vec))]
     (reify p/INeighborhood
       (random-move [_ sol] (random-perturbation-move domain-vec sol lo hi))
       (all-moves [_ sol] (all-perturbation-moves domain-vec sol lo hi))
       (num-moves [_ sol] (perturbation-num-moves domain-vec sol lo hi))))))

;; ---------------------------------------------------------------------------
;; Discrete Assignment Neighborhoods
;; ---------------------------------------------------------------------------

(defn- sol-keys [sol]
  (if (vector? sol)
    (range (count sol))
    (keys sol)))

(defn- shared-assign-random [vals-vec m sol]
  (let [n (long (count sol))]
    (when (> n 0)
      (let [ks (when-not (vector? sol) (vec (keys sol)))]
        (loop []
          (let [idx (rng/uniform n)
                k (if ks (nth ks idx) idx)
                cand (nth vals-vec (rng/uniform m))]
            (if (= cand (get sol k))
              (recur)
              (Assign. k cand))))))))

(defn- shared-assign-num [vals-vec m vals-set sol]
  (reduce (fn [acc k]
            (let [cur-v (get sol k)]
              (+ acc (if (contains? vals-set cur-v) (dec m) m))))
          0
          (sol-keys sol)))

(defn- shared-single-assign [domain]
  (let [vals-vec (distinct-vec domain)
        m (long (count vals-vec))
        vals-set (set vals-vec)]
    (when (< m 2)
      (throw (ex-info "single-assign domain must contain at least 2 distinct values"
                      {:domain domain})))
    (reify p/INeighborhood
      (random-move [_ sol] (shared-assign-random vals-vec m sol))
      (all-moves [_ sol]
        (vec (for [k (sol-keys sol)
                   :let [cur-v (get sol k)]
                   v vals-vec
                   :when (not= v cur-v)]
               (Assign. k v))))
      (num-moves [_ sol] (shared-assign-num vals-vec m vals-set sol)))))

(defn- key-domain-fn [domain-or-fn]
  (if (map? domain-or-fn)
    (let [pre (into {} (map (fn [[k vs]] [k (distinct-vec vs)]) domain-or-fn))]
      (fn [k] (get pre k [])))
    (fn [k] (distinct-vec (domain-or-fn k)))))

(defn- custom-assign-entries [dom-fn sol]
  (keep (fn [k]
          (let [cur-v (get sol k)
                others (filterv #(not= % cur-v) (dom-fn k))
                cnt (count others)]
            (when (> cnt 0) [k others cnt])))
        (sol-keys sol)))

(defn- pick-custom-entry [entries r]
  (loop [es (seq entries) acc 0]
    (let [[k others c] (first es)
          acc' (+ acc (long c))]
      (if (< r acc')
        (Assign. k (nth others (- r acc)))
        (recur (next es) acc')))))

(defn- custom-assign-random [dom-fn sol]
  (let [entries (custom-assign-entries dom-fn sol)
        total (long (reduce (fn [acc [_ _ c]] (+ acc (long c))) 0 entries))]
    (when (> total 0)
      (pick-custom-entry entries (rng/uniform total)))))

(defn- custom-assign-num [dom-fn sol]
  (reduce (fn [acc k]
            (let [cur-v (get sol k)]
              (+ acc (count (remove #(= % cur-v) (dom-fn k))))))
            0
            (sol-keys sol)))

(defn- custom-single-assign [domain-or-fn]
  (let [dom-fn (key-domain-fn domain-or-fn)]
    (reify p/INeighborhood
      (random-move [_ sol] (custom-assign-random dom-fn sol))
      (all-moves [_ sol]
        (vec (for [k (sol-keys sol)
                   :let [cur-v (get sol k)]
                   v (dom-fn k)
                   :when (not= v cur-v)]
               (Assign. k v))))
      (num-moves [_ sol] (custom-assign-num dom-fn sol)))))

(defn single-assign
  "Changes one key/index to a different valid value.
   domain-or-fn may be a collection/set of values shared by all keys, a map
   {k valid-vals}, or (fn [k] valid-vals)."
  [domain-or-fn]
  (if (or (map? domain-or-fn) (fn? domain-or-fn))
    (custom-single-assign domain-or-fn)
    (shared-single-assign domain-or-fn)))

(def pair-swap
  "Swaps values at two distinct keys (maps) or indices (vectors)."
  (reify p/INeighborhood
    (random-move [_ sol]
      (let [n (long (count sol))]
        (when (>= n 2)
          (let [[i j] (two-distinct-indices n)]
            (if (vector? sol)
              (PairSwap. i j)
              (let [ks (vec (keys sol))]
                (PairSwap. (nth ks i) (nth ks j))))))))
    (all-moves [_ sol]
      (let [ks (if (vector? sol) (vec (range (count sol))) (vec (keys sol)))
            n (count ks)]
        (vec (for [i (range n) j (range (inc i) n)]
               (PairSwap. (nth ks i) (nth ks j))))))
    (num-moves [_ sol]
      (let [n (long (count sol))]
        (quot (* n (dec n)) 2)))))

;; ---------------------------------------------------------------------------
;; Re-exported combinators and normalization
;; ---------------------------------------------------------------------------

(def has-random-move? comb/has-random-move?)
(def has-all-moves? comb/has-all-moves?)
(def has-num-moves? comb/has-num-moves?)
(def normalize-neighborhood comb/normalize-neighborhood)
(def combine comb/combine)
(def combine-uniform comb/combine-uniform)
