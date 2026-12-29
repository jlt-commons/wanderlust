(ns wanderlust.subset.solution
  "Immutable subset solution over integer IDs with optional ID ordering.")

(defn- normalize-order
  "Returns a comparator function, or nil. :natural sorts ascending, :reverse
   sorts descending; a function is used as given."
  [order]
  (cond
    (nil? order) compare
    (= order :natural) compare
    (= order :reverse) (fn [a b] (compare b a))
    (fn? order) order
    :else (throw (ex-info "Invalid ID order" {:order order}))))

(defrecord SubsetSolution [all selected]
  Object
  (equals [this other]
    (and (instance? SubsetSolution other)
         (= (set (:all this)) (set (:all other)))
         (= (:selected this) (:selected other))))
  (hashCode [this]
    (hash [::subset-solution (set (:all this)) (:selected this)])))

(defn- validate-ids! [ids label]
  (when (nil? ids)
    (throw (ex-info (str "Error when creating subset solution: " label " can not be null.") {})))
  (when (some nil? ids)
    (throw (ex-info (str "Error when creating subset solution: " label " can not contain any null elements.") {}))))

(defn- parse-order-opts [opts]
  (cond
    (boolean? opts) {:order :natural}
    (nil? opts) {}
    :else opts))

(defn- build-subset-solution [all-ids selected-ids opts]
  (let [order-fn (normalize-order (:order opts))]
    (validate-ids! all-ids "set of all IDs")
    (when (empty? all-ids)
      (throw (ex-info "Error when creating subset solution: set of all IDs can not be empty." {})))
    (validate-ids! selected-ids "set of selected IDs")
    (let [all-vec (vec (sort order-fn (distinct all-ids)))
          all-set (set all-vec)
          selected-vec (vec selected-ids)]
      (doseq [id selected-vec]
        (when-not (contains? all-set id)
          (throw (ex-info (str "Error while creating subset solution: set of selected IDs should be a subset of set of all IDs."
                               " Unknown ID: " id)
                          {:id id :all all-set}))))
      (->SubsetSolution all-vec (set selected-vec)))))

(defn make-subset-solution
  "Creates a subset solution.
   all-ids: non-empty collection of integer IDs (set/vector/seq).
   selected-ids: optional collection of selected IDs (default empty).
   options: optional map {:order :natural/:reverse/fn} or boolean natural-order?.
   IDs are stored in the imposed order (default ascending natural order)."
  ([all-ids] (make-subset-solution all-ids #{} {}))
  ([all-ids selected-ids] (make-subset-solution all-ids selected-ids {}))
  ([all-ids selected-ids opts]
   (build-subset-solution (if (set? all-ids) (vec all-ids) all-ids)
                          (if (set? selected-ids) (vec selected-ids) selected-ids)
                          (parse-order-opts opts))))

(defn subset-solution-copy [sol] sol)

(defn all-seq
  "All IDs in imposed order (vector)."
  [^SubsetSolution sol]
  (:all sol))

(defn all-ids [sol]
  (set (:all sol)))

(defn selected-ids [^SubsetSolution sol]
  (:selected sol))

(defn selected-seq
  "Selected IDs in imposed order (vector)."
  [^SubsetSolution sol]
  (let [selected (:selected sol)]
    (filterv selected (:all sol))))

(defn unselected-ids [^SubsetSolution sol]
  (let [selected (:selected sol)]
    (set (remove selected (:all sol)))))

(defn unselected-seq [^SubsetSolution sol]
  (let [selected (:selected sol)]
    (filterv #(not (contains? selected %)) (:all sol))))

(defn num-selected [^SubsetSolution sol] (count (:selected sol)))
(defn num-unselected [^SubsetSolution sol] (- (count (:all sol)) (count (:selected sol))))
(defn total-ids [^SubsetSolution sol] (count (:all sol)))

(defn- set-selection
  "Returns sol with id selected or deselected. Validates membership and leaves
   sol unchanged when it already has the requested selection state."
  [sol id selected? action]
  (when-not (contains? (all-ids sol) id)
    (throw (ex-info (str "Error while modifying subset solution: unable to " action " ID " id
                         " (no entity with this ID).")
                    {:id id :solution sol})))
  (if (= selected? (contains? (:selected sol) id))
    sol
    (assoc sol :selected (if selected?
                           (conj (:selected sol) id)
                           (disj (:selected sol) id)))))

(defn select-id
  "Returns a new solution with ID selected. Throws if ID is not in all IDs.
   Selecting an already selected ID leaves the solution unchanged."
  [sol id]
  (set-selection sol id true "select"))

(defn deselect-id
  "Returns a new solution with ID deselected. Throws if ID is not in all IDs.
   Deselecting an unselected ID leaves the solution unchanged."
  [sol id]
  (set-selection sol id false "deselect"))

(defn select-all
  "Selects all given IDs (or all IDs in the solution when no collection given)."
  ([sol] (assoc sol :selected (set (:all sol))))
  ([sol ids] (reduce select-id sol ids)))

(defn deselect-all
  "Deselects all given IDs (or all IDs in the solution when no collection given)."
  ([sol] (assoc sol :selected #{}))
  ([sol ids] (reduce deselect-id sol ids)))

(defn subset-solution=
  [a b]
  (= a b))

(defn solution-str [sol]
  (str "Subset solution: {" (clojure.string/join ", " (selected-seq sol)) "}"))
