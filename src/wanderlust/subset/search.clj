(ns wanderlust.subset.search
  "Subset-specific searches and support: SubsetSolutionIterator,
   IDBasedSubsetTabuMemory, and LRSubsetSearch."
  (:require [wanderlust.search.core :as sc]
            [wanderlust.search.algo.tabu :as tabu]
            [wanderlust.protocols :as p]
            [wanderlust.validation :as v]
            [wanderlust.problem :as pr]
            [wanderlust.numeric :as num]
            [wanderlust.subset.solution :as ss]
            [wanderlust.subset.moves :as sm]
            [wanderlust.subset.problem :as sp]
            [wanderlust.subset.neighborhood :as sn]
            [wanderlust.util :as util]))

;; ---------------------------------------------------------------------------
;; SubsetSolutionIterator
;; ---------------------------------------------------------------------------

(defn subset-solution-iterator
  "Creates a SolutionIterator over all subset solutions of IDs within the size
   range (or fixed size)."
  ([ids fixed-size] (subset-solution-iterator ids fixed-size fixed-size))
  ([ids min-size max-size]
   (when (nil? ids)
     (throw (ex-info "IDs can not be null." {})))
   (let [ids-vec (vec ids)
         it (util/subset-iterator ids-vec min-size max-size)]
     (reify util/SolutionIterator
       (has-next? [_] (util/has-next? it))
       (next-solution [_]
         (let [subset (util/next-solution it)]
           (ss/make-subset-solution ids-vec subset)))))))

;; ---------------------------------------------------------------------------
;; IDBasedSubsetTabuMemory
;; ---------------------------------------------------------------------------

(defn- require-subset-move! [move]
  (when-not (satisfies? sm/SubsetMove move)
    (throw (ex-info (str "ID based subset tabu memory can only be used in combination with "
                         "neighbourhoods that generate moves of type SubsetMove. Received: " (type move))
                    {:move move :reason :incompatible-tabu-memory}))))

(defrecord IDBasedSubsetTabuMemory [q]
  tabu/TabuMemory
  (is-tabu? [_ move _solution]
    (require-subset-move! move)
    (boolean (some #(util/flq-contains? q %)
                   (concat (sm/added-ids move) (sm/deleted-ids move)))))
  (register-visited! [_ _visited-solution applied-move]
    (when (some? applied-move)
      (require-subset-move! applied-move)
      (util/flq-add-all q (sm/added-ids applied-move))
      (util/flq-add-all q (sm/deleted-ids applied-move))))
  (clear-tabu-memory! [_]
    (util/flq-clear! q))

  tabu/TransitionTabuMemory
  (register-transition! [this _new-solution applied-move _prev-solution]
    (tabu/register-visited! this nil applied-move)))

(defn id-based-subset-tabu-memory [size]
  (when-not (and (integer? size) (> size 0))
    (throw (ex-info "Tabu memory size should be > 0." {:size size})))
  (->IDBasedSubsetTabuMemory (util/fast-limited-queue size)))

;; ---------------------------------------------------------------------------
;; LRSubsetSearch
;; ---------------------------------------------------------------------------

(defn- subset-constraints-passed? [val]
  (if (instance? v/SubsetValidation val)
    (v/subset-validation-passed? val false)
    (v/passed? val)))

(defn- greedy-best-move [ctx]
  (reduce (fn [best m]
            (let [nv (pr/validate-move (:problem ctx) m (:cur-sol ctx) (:cur-val ctx))]
              (if (subset-constraints-passed? nv)
                (let [ne (pr/evaluate-move (:problem ctx) m (:cur-sol ctx) (:cur-eval ctx))
                      delta (sc/compute-delta (:search ctx) ne (:cur-eval ctx))]
                  (if (or (nil? (:delta best))
                          (num/compare-nonfinite? > delta (:delta best)))
                    {:move m :delta delta :eval ne :val nv}
                    best))
                best)))
          nil
          (p/all-moves (:neigh ctx) (:cur-sol ctx))))

(defn- apply-greedy-step! [ctx]
  (when-let [{:keys [move eval val]} (greedy-best-move ctx)]
    (let [new-sol (p/apply-move move (:cur-sol ctx))]
      (sc/update-current-and-best-solution! (:search ctx) new-sol eval val)
      true)))

(defn- lr-greedy-once! [search neigh]
  (apply-greedy-step!
   {:search search
    :problem (sc/search-problem search)
    :neigh neigh
    :cur-sol (sc/current-solution search)
    :cur-eval (sc/current-solution-evaluation search)
    :cur-val (sc/current-solution-validation search)}))

(defn- lr-greedy-moves! [search n neigh]
  (loop [applied 0]
    (if (or (>= applied n) (not (lr-greedy-once! search neigh)))
      applied
      (recur (inc applied)))))

(defn- validate-lr-args! [problem l r]
  (when (nil? problem)
    (throw (ex-info "Problem can not be null." {})))
  (when-not (instance? sp/SubsetProblem problem)
    (throw (ex-info "LRSubsetSearch requires a SubsetProblem." {:problem (type problem)})))
  (when (< l 0)
    (throw (ex-info "Can not create LRSubsetSearch: l < 0." {:l l})))
  (when (< r 0)
    (throw (ex-info "Can not create LRSubsetSearch: r < 0." {:r r})))
  (when (= l r)
    (throw (ex-info "Can not create LRSubsetSearch: l = r." {:l l :r r}))))

(defn- lr-init! [increasing? s]
  (when (nil? (sc/current-solution s))
    (let [prob (sc/search-problem s)
          empty-sol (sp/create-empty-subset-solution prob)
          initial (if increasing? empty-sol (ss/select-all empty-sol))]
      (sc/update-current-and-best-solution! s initial)))
  (sc/local-init! s))

(defn- lr-step-moves [ctx s]
  (let [{:keys [increasing? l r delta add-neigh del-neigh]} ctx]
    (if increasing?
      (let [na (lr-greedy-moves! s l add-neigh)
            nd (lr-greedy-moves! s (- na delta) del-neigh)]
        [na nd])
      (let [nd (lr-greedy-moves! s r del-neigh)
            na (lr-greedy-moves! s (- nd delta) add-neigh)]
        [na nd]))))

(defn- lr-at-boundary? [increasing? cur-size prob]
  (if increasing?
    (>= cur-size (sp/max-subset-size prob))
    (<= cur-size (sp/min-subset-size prob))))

(defn- lr-step! [ctx s]
  (let [cur-sol (sc/current-solution s)
        cur-size (ss/num-selected cur-sol)
        prob (sc/search-problem s)]
    (if (lr-at-boundary? (:increasing? ctx) cur-size prob)
      (sc/stop! s)
      (let [[num-add num-del] (lr-step-moves ctx s)]
        (when (or (zero? num-add) (zero? num-del))
          (sc/stop! s))))))

(defn lr-subset-search
  ([problem l r] (lr-subset-search "LRSubsetSearch" problem l r))
  ([name problem l r]
   (validate-lr-args! problem l r)
   (let [increasing? (> l r)
         delta (Math/abs (- l r))
         ctx {:increasing? increasing? :l l :r r :delta delta
              :add-neigh (sn/single-addition-neighbourhood)
              :del-neigh (sn/single-deletion-neighbourhood)}]
     (sc/make-search
      problem name
      {:kind :local
       :l l
       :r r
       :init-fn (fn [s] (lr-init! increasing? s))
       :step-fn (fn [s] (lr-step! ctx s))}))))

(defn lr-l [search] (:l (sc/search-config search)))
(defn lr-r [search] (:r (sc/search-config search)))
