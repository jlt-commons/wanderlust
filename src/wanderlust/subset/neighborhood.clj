(ns wanderlust.subset.neighborhood
  "Subset neighbourhoods: single addition/deletion/swap/perturbation and
   multi/disjoint multi neighbourhoods."
  (:require [wanderlust.protocols :as p]
            [wanderlust.subset.solution :as ss]
            [wanderlust.subset.moves :as sm]
            [wanderlust.util :as util]
            [wanderlust.random :as rng]))

(def ^:private max-int Integer/MAX_VALUE)

(defn- fixed-set [fixed-ids] (set (or fixed-ids #{})))

(defn- without-fixed [ids fixed]
  (if (empty? fixed)
    ids
    (filterv #(not (contains? fixed %)) ids)))

(defn- add-candidates [sol fixed] (without-fixed (ss/unselected-seq sol) fixed))
(defn- remove-candidates [sol fixed] (without-fixed (ss/selected-seq sol) fixed))

(defn- pick-random [v]
  (when (seq v)
    (nth v (rng/uniform (count v)))))

(defn- random-subset-vec [v k]
  (vec (util/random-subset (set v) k)))

(defn- change-candidates [kind sol fixed]
  (if (= kind :add) (add-candidates sol fixed) (remove-candidates sol fixed)))

(defn- change-move [kind id]
  (if (= kind :add) (sm/addition-move id) (sm/deletion-move id)))

(defn- change-capacity [kind selected bound]
  (if (= kind :add) (- bound selected) (- selected bound)))

(defn- change-allowed? [kind selected bound]
  (if (= kind :add) (< selected bound) (> selected bound)))

;; ---------------------------------------------------------------------------
;; Single neighbourhoods
;; ---------------------------------------------------------------------------

(defn- single-change-neighbourhood [kind bound fixed]
  (reify p/INeighborhood
    (random-move [_ sol]
      (when (change-allowed? kind (ss/num-selected sol) bound)
        (when-let [id (pick-random (change-candidates kind sol fixed))]
          (change-move kind id))))
    (all-moves [_ sol]
      (if (change-allowed? kind (ss/num-selected sol) bound)
        (mapv #(change-move kind %) (change-candidates kind sol fixed))
        []))
    (num-moves [_ sol]
      (if (change-allowed? kind (ss/num-selected sol) bound)
        (count (change-candidates kind sol fixed))
        0))))

(defn- single-change-construct [{:keys [kind validate!]} bound fixed-ids]
  (validate! bound)
  (single-change-neighbourhood kind bound (fixed-set fixed-ids)))

(defn- defaulted-pair-api [construct default-a default-b]
  (fn
    ([] (construct default-a default-b nil))
    ([a] (construct a default-b nil))
    ([a b] (construct a b nil))))

(defn- single-change-api [{:keys [default-bound] :as cfg}]
  (defaulted-pair-api (fn [bound fixed-ids _]
                        (single-change-construct cfg bound fixed-ids))
                      default-bound nil))

(def single-addition-neighbourhood
  "Neighbourhood adding one unselected ID (optional max-subset-size and fixed IDs)."
  (single-change-api
   {:kind :add :default-bound max-int
    :validate! (fn [max-size]
                 (when (or (nil? max-size) (<= max-size 0))
                   (throw (ex-info "Error while creating single addition neighbourhood: maximum subset size should be strictly positive."
                                   {:max-size max-size}))))}))

(def single-deletion-neighbourhood
  "Neighbourhood deleting one selected ID (optional min-subset-size and fixed IDs)."
  (single-change-api
   {:kind :delete :default-bound 0
    :validate! (fn [min-size]
                 (when (or (nil? min-size) (< min-size 0))
                   (throw (ex-info "Error while creating single deletion neighbourhood: minimum subset size should be non-negative."
                                   {:min-size min-size}))))}))

(defn single-swap-neighbourhood
  "Neighbourhood swapping one selected ID with one unselected ID."
  ([] (single-swap-neighbourhood nil))
  ([fixed-ids]
   (let [fixed (fixed-set fixed-ids)]
     (reify p/INeighborhood
       (random-move [_ sol]
         (let [rem (remove-candidates sol fixed)
               add (add-candidates sol fixed)]
           (when (and (seq rem) (seq add))
             (sm/swap-move (pick-random add) (pick-random rem)))))
       (all-moves [_ sol]
         (let [rem (remove-candidates sol fixed)
               add (add-candidates sol fixed)]
           (vec (for [add-id add rem-id rem] (sm/swap-move add-id rem-id)))))
       (num-moves [_ sol]
         (* (count (remove-candidates sol fixed))
            (count (add-candidates sol fixed))))))))

(defn- perturbation-candidates [sol fixed]
  {:rem (remove-candidates sol fixed)
   :add (add-candidates sol fixed)})

(defn- perturbation-counts [sol min-size max-size {:keys [rem add]}]
  (let [selected (ss/num-selected sol)
        valid-size? (fn [n] (and (>= n min-size) (<= n max-size)))
        na (if (and (seq add) (valid-size? (inc selected))) (count add) 0)
        nr (if (and (seq rem) (valid-size? (dec selected))) (count rem) 0)
        ns (if (and (seq add) (seq rem) (valid-size? selected)) (* (count add) (count rem)) 0)]
    [na nr ns]))

(defn- random-perturbation [sol min-size max-size fixed]
  (let [cands (perturbation-candidates sol fixed)
        [na nr ns] (perturbation-counts sol min-size max-size cands)]
    (when-let [kind (util/roulette-select [:add :remove :swap]
                                          [(double na) (double nr) (double ns)])]
      (case kind
        :add (sm/addition-move (pick-random (:add cands)))
        :remove (sm/deletion-move (pick-random (:rem cands)))
        :swap (sm/swap-move (pick-random (:add cands)) (pick-random (:rem cands)))))))

(defn- all-perturbation [sol min-size max-size fixed]
  (let [cands (perturbation-candidates sol fixed)
        [na nr ns] (perturbation-counts sol min-size max-size cands)
        rem (:rem cands)
        add (:add cands)]
    (vec (concat
          (when (pos? na) (map sm/addition-move add))
          (when (pos? nr) (map sm/deletion-move rem))
          (when (pos? ns)
            (for [a add r rem] (sm/swap-move a r)))))))

(defn- num-perturbation [sol min-size max-size fixed]
  (reduce + (perturbation-counts sol min-size max-size (perturbation-candidates sol fixed))))

(defn- validate-perturbation-bounds! [min-size max-size]
  (when (< min-size 0)
    (throw (ex-info "Error while creating single perturbation neighbourhood: minimum subset size should be non-negative."
                    {:min-size min-size})))
  (when (<= max-size 0)
    (throw (ex-info "Error while creating single perturbation neighbourhood: maximum subset size should be strictly positive."
                    {:max-size max-size})))
  (when (> min-size max-size)
    (throw (ex-info (str "Error while creating single perturbation neighbourhood: minimum subset size should be "
                         "smaller than or equal to maximum subset size.")
                    {:min-size min-size :max-size max-size}))))

(defn single-perturbation-neighbourhood
  "Neighbourhood generating single additions, deletions and swaps within size bounds."
  ([] (single-perturbation-neighbourhood 0 max-int nil))
  ([min-size max-size] (single-perturbation-neighbourhood min-size max-size nil))
  ([min-size max-size fixed-ids]
   (validate-perturbation-bounds! min-size max-size)
   (let [fixed (fixed-set fixed-ids)]
     (reify p/INeighborhood
       (random-move [_ sol] (random-perturbation sol min-size max-size fixed))
       (all-moves [_ sol] (all-perturbation sol min-size max-size fixed))
       (num-moves [_ sol] (num-perturbation sol min-size max-size fixed))))))

;; ---------------------------------------------------------------------------
;; Multi neighbourhoods
;; ---------------------------------------------------------------------------

(defn- combinations-count [n k]
  (if (or (< k 0) (> k n))
    0
    (loop [i 0 acc 1]
      (if (< i k)
        (recur (inc i) (quot (* acc (- n i)) (inc i)))
        acc))))

(defn- change-ks [cfg cm]
  (cond
    (<= cm 0) []
    (= (:mode cfg) :disjoint) [cm]
    :else (range 1 (inc cm))))

(defn- change-random-k [cfg cm]
  (cond
    (<= cm 0) nil
    (= (:mode cfg) :disjoint) cm
    :else (inc (rng/uniform cm))))

(defn- change-limit [cfg sol candidates]
  (let [{:keys [kind max-ops bound]} cfg]
    (max 0 (min max-ops (count candidates) (change-capacity kind (ss/num-selected sol) bound)))))

(defn- change-context [cfg sol]
  (let [kind (:kind cfg)
        cands (change-candidates kind sol (:fixed cfg))]
    {:kind kind :cands cands :cm (change-limit cfg sol cands)}))

(defn- change-random [cfg sol]
  (let [{:keys [kind cands cm]} (change-context cfg sol)
        k (change-random-k cfg cm)]
    (when k
      (let [ids (random-subset-vec cands k)]
        (if (= kind :add)
          (sm/general-subset-move ids #{})
          (sm/general-subset-move #{} ids))))))

(defn- change-all [cfg sol]
  (let [{:keys [kind cands cm]} (change-context cfg sol)]
    (vec (mapcat (fn [k]
                   (map (fn [ids]
                          (if (= kind :add)
                            (sm/general-subset-move (set ids) #{})
                            (sm/general-subset-move #{} (set ids))))
                        (util/subset-seq cands k k)))
                 (change-ks cfg cm)))))

(defn- change-num [cfg sol]
  (let [{:keys [cands cm]} (change-context cfg sol)
        n (count cands)]
    (reduce + 0 (map #(combinations-count n %) (change-ks cfg cm)))))

(defn- change-neighbourhood [cfg]
  (reify p/INeighborhood
    (random-move [_ sol] (change-random cfg sol))
    (all-moves [_ sol] (change-all cfg sol))
    (num-moves [_ sol] (change-num cfg sol))))

(defn- build-change-neighbourhood
  [{:keys [kind max-ops bound op-message op-data size-message]}]
  (when (<= max-ops 0)
    (throw (ex-info op-message op-data)))
  (if (= kind :add)
    (when (<= bound 0)
      (throw (ex-info size-message {:max-size bound})))
    (when (< bound 0)
      (throw (ex-info size-message {:min-size bound})))))

(defn- change-construct [{:keys [kind mode default-op default-bound op-message op-key size-message]} op bound fixed-ids]
  (build-change-neighbourhood {:kind kind :max-ops op :bound bound
                               :op-message op-message :op-data {op-key op}
                               :size-message size-message})
  (change-neighbourhood {:kind kind :mode mode :max-ops op :bound bound
                         :fixed (fixed-set fixed-ids)}))

(defn- change-api [{:keys [default-op default-bound] :as cfg}]
  (fn
    ([] (change-construct cfg default-op default-bound nil))
    ([op] (change-construct cfg op default-bound nil))
    ([op bound] (change-construct cfg op bound nil))
    ([op bound fixed-ids] (change-construct cfg op bound fixed-ids))))

(def multi-addition-neighbourhood
  (change-api {:kind :add :mode :multi :default-op max-int :default-bound max-int
               :op-key :max-additions
               :op-message "The maximum number of additions should be strictly positive."
               :size-message "The maximum subset size should be strictly positive."}))

(def multi-deletion-neighbourhood
  (change-api {:kind :delete :mode :multi :default-op max-int :default-bound 0
               :op-key :max-deletions
               :op-message "The maximum number of deletions should be strictly positive."
               :size-message "The minimum subset size should be non-negative."}))

(def disjoint-multi-addition-neighbourhood
  (change-api {:kind :add :mode :disjoint :default-op 1 :default-bound max-int
               :op-key :num-additions
               :op-message "The number of additions should be strictly positive."
               :size-message "The maximum subset size should be strictly positive."}))

(def disjoint-multi-deletion-neighbourhood
  (change-api {:kind :delete :mode :disjoint :default-op 1 :default-bound 0
               :op-key :num-deletions
               :op-message "The number of deletions should be strictly positive."
               :size-message "The minimum subset size should be non-negative."}))

;; ---------------------------------------------------------------------------
;; Multi swap neighbourhoods
;; ---------------------------------------------------------------------------

(defn- swap-context [mode sol fixed max-swaps]
  (let [rem (remove-candidates sol fixed)
        add (add-candidates sol fixed)]
    {:rem rem :add add
     :cm (min max-swaps (count add) (count rem))}))

(defn- swap-random [mode sol fixed max-swaps]
  (let [{:keys [rem add cm]} (swap-context mode sol fixed max-swaps)
        k (change-random-k {:mode mode} cm)]
    (when k
      (sm/general-subset-move (random-subset-vec add k) (random-subset-vec rem k)))))

(defn- swap-all [mode sol fixed max-swaps]
  (let [{:keys [rem add cm]} (swap-context mode sol fixed max-swaps)]
    (vec (for [k (change-ks {:mode mode} cm)
               del (util/subset-seq rem k k)
               a (util/subset-seq add k k)]
           (sm/general-subset-move (set a) (set del))))))

(defn- swap-count [mode sol fixed max-swaps]
  (let [{:keys [rem add cm]} (swap-context mode sol fixed max-swaps)
        nr (count rem)
        na (count add)]
    (reduce + 0 (map (fn [k] (* (combinations-count nr k) (combinations-count na k)))
                     (change-ks {:mode mode} cm)))))

(defn- swap-neighbourhood [mode max-swaps fixed]
  (reify p/INeighborhood
    (random-move [_ sol] (swap-random mode sol fixed max-swaps))
    (all-moves [_ sol] (swap-all mode sol fixed max-swaps))
    (num-moves [_ sol] (swap-count mode sol fixed max-swaps))))

(defn- swap-construct [{:keys [mode default-max error-key error-message]} max-swaps fixed-ids]
  (when (<= max-swaps 0)
    (throw (ex-info error-message {error-key max-swaps})))
  (swap-neighbourhood mode max-swaps (fixed-set fixed-ids)))

(defn- swap-api [{:keys [default-max] :as cfg}]
  (defaulted-pair-api (fn [max-swaps fixed-ids _]
                        (swap-construct cfg max-swaps fixed-ids))
                      default-max nil))

(def multi-swap-neighbourhood
  (swap-api {:mode :multi :default-max max-int :error-key :max-swaps
             :error-message "The maximum number of swaps should be strictly positive."}))

(def disjoint-multi-swap-neighbourhood
  (swap-api {:mode :disjoint :default-max 1 :error-key :num-swaps
             :error-message "The number of swaps should be strictly positive."}))
