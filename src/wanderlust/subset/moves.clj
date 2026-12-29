(ns wanderlust.subset.moves
  "Subset moves: addition, deletion, swap and general subset moves."
  (:require [wanderlust.protocols :as p]
            [wanderlust.subset.solution :as ss]))

(defprotocol SubsetMove
  "Protocol for moves operating on subset solutions."
  (added-ids [move] "Set of IDs added by this move.")
  (deleted-ids [move] "Set of IDs deleted by this move.")
  (num-added [move] "Number of added IDs.")
  (num-deleted [move] "Number of deleted IDs."))

(defn subset-move? [m] (satisfies? SubsetMove m))

(defn- apply-general [add delete sol]
  (let [selected (ss/selected-ids sol)
        all-set (ss/all-ids sol)]
    (doseq [id add]
      (when-not (contains? all-set id)
        (throw (ex-info (str "Cannot add ID " id " to selection (not present in all IDs).") {:id id})))
      (when (contains? selected id)
        (throw (ex-info (str "Cannot add ID " id " to selection (already selected).") {:id id :solution sol}))))
    (doseq [id delete]
      (when-not (contains? selected id)
        (throw (ex-info (str "Cannot remove ID " id " from selection (currently not selected).")
                        {:id id :solution sol}))))
    (-> sol
        (assoc :selected (into (reduce disj selected delete) add)))))

(defrecord AdditionMove [add]
  SubsetMove
  (added-ids [_] #{add})
  (deleted-ids [_] #{})
  (num-added [_] 1)
  (num-deleted [_] 0)
  p/IMove
  (apply-move [_ sol]
    (when (contains? (ss/selected-ids sol) add)
      (throw (ex-info "Error while applying addition move: added ID is already selected." {:id add :solution sol})))
    (ss/select-id sol add))
  p/IMoveType
  (move-type [_] :addition))

(defrecord DeletionMove [delete]
  SubsetMove
  (added-ids [_] #{})
  (deleted-ids [_] #{delete})
  (num-added [_] 0)
  (num-deleted [_] 1)
  p/IMove
  (apply-move [_ sol]
    (when-not (contains? (ss/selected-ids sol) delete)
      (throw (ex-info "Error while applying deletion move to subset solution: deleted ID currently not selected."
                      {:id delete :solution sol})))
    (ss/deselect-id sol delete))
  p/IMoveType
  (move-type [_] :deletion))

(defrecord SwapMove [add delete]
  SubsetMove
  (added-ids [_] #{add})
  (deleted-ids [_] #{delete})
  (num-added [_] 1)
  (num-deleted [_] 1)
  p/IMove
  (apply-move [_ sol]
    (let [selected (ss/selected-ids sol)]
      (when (contains? selected add)
        (throw (ex-info "Error while applying swap move to subset solution: added ID already selected."
                        {:id add :solution sol})))
      (when-not (contains? selected delete)
        (throw (ex-info "Error while applying swap move to subset solution: deleted ID currently not selected."
                        {:id delete :solution sol}))))
    (-> sol
        (ss/select-id add)
        (ss/deselect-id delete)))
  p/IMoveType
  (move-type [_] :swap))

(defrecord GeneralSubsetMove [add delete]
  SubsetMove
  (added-ids [_] add)
  (deleted-ids [_] delete)
  (num-added [_] (count add))
  (num-deleted [_] (count delete))
  p/IMove
  (apply-move [_ sol] (apply-general add delete sol))
  p/IMoveType
  (move-type [_] :general-subset))

(defn addition-move [id] (->AdditionMove id))
(defn deletion-move [id] (->DeletionMove id))
(defn swap-move
  [add delete]
  (when (= add delete)
    (throw (ex-info "Error while creating swap move: added and deleted ID can not be equal."
                    {:add add :delete delete})))
  (->SwapMove add delete))
(defn general-subset-move
  [add delete]
  (->GeneralSubsetMove (set (or add #{})) (set (or delete #{}))))

(defn undo-move
  "Returns the inverse of a subset move."
  [move]
  (cond
    (instance? AdditionMove move) (deletion-move (:add move))
    (instance? DeletionMove move) (addition-move (:delete move))
    (instance? SwapMove move) (swap-move (:delete move) (:add move))
    (instance? GeneralSubsetMove move) (general-subset-move (:delete move) (:add move))
    :else (throw (ex-info "Cannot undo move" {:move move}))))

(defn same-subset-effect?
  "True if two subset moves add and delete the same sets (matches source move
   equality semantics across concrete move types)."
  [a b]
  (and (subset-move? a) (subset-move? b)
       (= (added-ids a) (added-ids b))
       (= (deleted-ids a) (deleted-ids b))))
