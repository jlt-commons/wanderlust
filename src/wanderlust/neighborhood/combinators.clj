(ns wanderlust.neighborhood.combinators
  "Normalization of custom neighborhood maps and neighborhood combinators."
  (:require [wanderlust.protocols :as p]
            [wanderlust.random :as rng])
  (:import [clojure.lang IObj]))

(defrecord ReplaceMove [sol]
  p/IMove
  (apply-move [_ _] sol)
  p/IMoveType
  (move-type [_] :replace))

;; Wrapper for custom {:apply-move ...} neighborhoods. Equality includes the
;; apply function and move type so entries never collide in move caches.
(defrecord BoundMove [move apply-fn mt]
  p/IMove
  (apply-move [_ sol] (apply-fn move sol))
  p/IMoveType
  (move-type [_] (or mt (:wanderlust.neighborhood/move-type (meta move)) (p/move-type move)))
  p/IUnwrapMove
  (unwrap-move [_] move))

(defn- tag-move-type [move mt]
  (cond
    (or (nil? mt) (nil? move)) move
    (instance? IObj move) (vary-meta move assoc :wanderlust.neighborhood/move-type mt)
    :else (throw (ex-info (str ":move-type requires move values that support Clojure metadata "
                               "(vectors, maps, sets, lists, or records), got " (type move))
                          {:move move :move-type mt}))))

(defn- wrap-custom-move [move apply-fn mt]
  (when (some? move)
    (let [tagged (tag-move-type move mt)]
      (if apply-fn
        (->BoundMove tagged apply-fn mt)
        tagged))))

(defn- capability?
  [neigh flag keys]
  (cond
    (nil? neigh) false
    (satisfies? p/INeighborhood neigh) (boolean (get (meta neigh) flag true))
    (map? neigh) (boolean (some neigh keys))
    :else false))

(defn has-random-move? [neigh]
  (capability? neigh ::has-random-move [:random-move :random-neighbor]))

(defn has-all-moves? [neigh]
  (capability? neigh ::has-all-moves [:all-moves :all-neighbors]))

(defn has-num-moves? [neigh]
  (capability? neigh ::has-num-moves [:num-moves :all-moves :all-neighbors]))

(defn- resolve-count [num-moves all-fn sol]
  (or (when num-moves
        (when-let [c (num-moves sol)]
          (long c)))
      (when all-fn
        (long (count (all-fn sol))))))

(defn- require-custom-fn [f k neigh]
  (when-not f
    (throw (ex-info (str "Neighborhood does not define " k) {:neighborhood neigh}))))

(defn- neighbor-random-fn [neigh random-neighbor]
  (fn [sol]
    (require-custom-fn random-neighbor :random-neighbor neigh)
    (let [nb (random-neighbor sol)]
      (when (some? nb) (ReplaceMove. nb)))))

(defn- neighbor-all-fn [neigh all-neighbors]
  (fn [sol]
    (require-custom-fn all-neighbors :all-neighbors neigh)
    (map #(ReplaceMove. %) (all-neighbors sol))))

(defn- move-random-fn [neigh random-move apply-move move-type]
  (fn [sol]
    (require-custom-fn random-move :random-move neigh)
    (wrap-custom-move (random-move sol) apply-move move-type)))

(defn- move-all-fn [neigh all-moves apply-move move-type]
  (fn [sol]
    (require-custom-fn all-moves :all-moves neigh)
    (map #(wrap-custom-move % apply-move move-type) (all-moves sol))))

(defn- custom-flags [neigh neighbor-based?]
  (let [{:keys [random-move all-moves num-moves random-neighbor all-neighbors]} neigh
        random-fn (if neighbor-based? random-neighbor random-move)
        all-fn (if neighbor-based? all-neighbors all-moves)]
    {::has-random-move (boolean random-fn)
     ::has-all-moves (boolean all-fn)
     ::has-num-moves (boolean (or num-moves all-fn))}))

(defn- custom-neighborhood [neigh neighbor-based?]
  (let [{:keys [random-move all-moves apply-move num-moves move-type
                random-neighbor all-neighbors]} neigh
        random-fn (if neighbor-based?
                    (neighbor-random-fn neigh random-neighbor)
                    (move-random-fn neigh random-move apply-move move-type))
        all-fn (if neighbor-based?
                 (neighbor-all-fn neigh all-neighbors)
                 (move-all-fn neigh all-moves apply-move move-type))]
    (with-meta
      (reify p/INeighborhood
        (random-move [_ sol] (random-fn sol))
        (all-moves [_ sol] (all-fn sol))
        (num-moves [_ sol]
          (resolve-count num-moves (if neighbor-based? all-neighbors all-moves) sol)))
      (custom-flags neigh neighbor-based?))))

(defn- neighbor-based-neighborhood? [neigh]
  (let [{:keys [random-move all-moves apply-move random-neighbor all-neighbors]} neigh
        move-based? (or random-move all-moves apply-move)
        neighbor-based? (or random-neighbor all-neighbors)]
    (when (and move-based? neighbor-based?)
      (throw (ex-info (str "Neighborhood map cannot mix move-based (:random-move/:all-moves/:apply-move) "
                           "and neighbor-based (:random-neighbor/:all-neighbors) keys")
                      {:keys (keys neigh)})))
    (when-not (or move-based? neighbor-based?)
      (throw (ex-info "Neighborhood map must provide :random-move/:all-moves or :random-neighbor/:all-neighbors"
                      {:keys (keys neigh)})))
    neighbor-based?))

(defn normalize-neighborhood
  "Normalizes a built-in INeighborhood or custom neighborhood map into an
   INeighborhood whose moves implement IMove."
  [neigh]
  (cond
    (satisfies? p/INeighborhood neigh) neigh
    (not (map? neigh))
    (throw (ex-info "Invalid neighborhood: expected built-in neighborhood or map"
                    {:neighborhood neigh}))
    :else (custom-neighborhood neigh (neighbor-based-neighborhood? neigh))))

;; ---------------------------------------------------------------------------
;; Combinators
;; ---------------------------------------------------------------------------

(defn- validate-combine-weight! [w]
  (when-not (number? w)
    (throw (ex-info "Neighborhood weights in combine must be numbers" {:weight w})))
  (let [dw (double w)]
    (when (or (Double/isNaN dw) (Double/isInfinite dw) (<= dw 0.0))
      (throw (ex-info "Neighborhood weights in combine must be finite and > 0" {:weight w})))
    dw))

(defn- combine-pairs [coll-or-map]
  (if (map? coll-or-map)
    (mapv (fn [[n w]] [(normalize-neighborhood n) (validate-combine-weight! w)]) coll-or-map)
    (mapv (fn [n] [(normalize-neighborhood n) 1.0]) coll-or-map)))

(defn- weighted-index [raw-weights indices]
  (let [max-w (double (reduce (fn [m i] (max m (nth raw-weights i))) 0.0 indices))
        entries (mapv (fn [i] [(/ (nth raw-weights i) max-w) i]) indices)
        total (double (reduce (fn [s [w _]] (+ s w)) 0.0 entries))
        r (* (rng/rand-double) total)]
    (loop [es entries acc 0.0]
      (let [[w i] (first es)
            acc' (+ acc w)]
        (if (or (< r acc') (nil? (next es)))
          i
          (recur (next es) acc'))))))

(defn- random-remaining-move [ctx excluded sol]
  (let [{:keys [neighs weighted? raw-weights]} ctx
        remaining (vec (remove excluded (range (count neighs))))]
    (when (seq remaining)
      (let [chosen (if weighted?
                     (weighted-index raw-weights remaining)
                     (nth remaining (rng/uniform (count remaining))))]
        (if-let [m (p/random-move (nth neighs chosen) sol)]
          m
          (recur ctx (conj excluded chosen) sol))))))

(defn- random-combined-move [neighs weighted? raw-weights sol]
  (let [ctx {:neighs neighs :weighted? weighted? :raw-weights raw-weights}
        k (count neighs)
        first-idx (if weighted?
                    (weighted-index raw-weights (range k))
                    (rng/uniform k))]
    (or (p/random-move (nth neighs first-idx) sol)
        (random-remaining-move ctx #{first-idx} sol))))

(defn- move-count [nb sol]
  (or (p/num-moves nb sol)
      (when (has-all-moves? nb)
        (long (count (p/all-moves nb sol))))))

(defn- combine-features [neighs]
  {::has-random-move (every? has-random-move? neighs)
   ::has-all-moves (every? has-all-moves? neighs)
   ::has-num-moves (every? #(or (has-num-moves? %) (has-all-moves? %)) neighs)})

(defn combine
  "Combines multiple neighborhoods into one. Accepts a sequential collection
   (equal probability per sub-neighborhood) or a map {neighborhood weight}
   (weighted selection). Resamples proportionally when a chosen child has no
   moves."
  [coll-or-map]
  (let [pairs (combine-pairs coll-or-map)]
    (when (empty? pairs)
      (throw (ex-info "combine requires at least one neighborhood" {})))
    (let [neighs (mapv first pairs)
          raw-weights (mapv second pairs)
          weighted? (map? coll-or-map)]
      (with-meta
        (reify p/INeighborhood
          (random-move [_ sol]
            (random-combined-move neighs weighted? raw-weights sol))
          (all-moves [_ sol]
            (mapcat #(p/all-moves % sol) neighs))
          (num-moves [_ sol]
            (let [counts (mapv #(move-count % sol) neighs)]
              (when (every? some? counts)
                (reduce + 0 counts)))))
        (combine-features neighs)))))

(defn- validate-uniform-neighbourhoods! [neighs]
  (when (empty? neighs)
    (throw (ex-info "combine-uniform requires at least one neighborhood" {})))
  (doseq [[idx nb] (map-indexed vector neighs)]
    (when-not (or (has-num-moves? nb) (has-all-moves? nb))
      (throw (ex-info (str "combine-uniform requires each sub-neighborhood to support "
                           ":num-moves, :all-moves, or :all-neighbors")
                      {:index idx})))))

(defn- uniform-count [nb sol idx]
  (or (p/num-moves nb sol)
      (when (has-all-moves? nb)
        (long (count (p/all-moves nb sol))))
      (throw (ex-info "combine-uniform requires each sub-neighborhood to support :num-moves or :all-moves"
                      {:index idx}))))

(defn- uniform-random-move [neighs sol]
  (let [counts (mapv (fn [i] (long (uniform-count (nth neighs i) sol i)))
                     (range (count neighs)))
        total (long (reduce + 0 counts))]
    (when (> total 0)
      (let [r (rng/uniform total)]
        (loop [i 0 acc 0]
          (let [acc' (+ acc (nth counts i))]
            (if (< r acc')
              (p/random-move (nth neighs i) sol)
              (recur (inc i) acc'))))))))

(defn combine-uniform
  "Combines neighborhoods so every individual move across the union is chosen
   uniformly using each neighborhood's move count."
  [neighs-coll]
  (let [neighs (mapv normalize-neighborhood neighs-coll)]
    (validate-uniform-neighbourhoods! neighs)
    (let [k (count neighs)]
      (with-meta
        (reify p/INeighborhood
          (random-move [_ sol] (uniform-random-move neighs sol))
          (all-moves [_ sol] (mapcat #(p/all-moves % sol) neighs))
          (num-moves [_ sol]
            (reduce + 0 (mapv (fn [i nb] (long (uniform-count nb sol i))) (range k) neighs))))
        {::has-random-move (every? has-random-move? neighs)
         ::has-all-moves (every? has-all-moves? neighs)
         ::has-num-moves true}))))
