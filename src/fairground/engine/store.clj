(ns fairground.engine.store
  "Temporal triple store protocol and in-memory backend.

  Facts are stored as temporal datoms {:e entity :a attr :v val :tx turn :added? bool}
  where :tx is the monotonically increasing turn count.")

(defprotocol TemporalStore
  "Abstract persistence surface for Fairground's temporal triple store."
  (transact [store tx-id tx-data]
    "Atomically applies tx-data at transaction tx-id (turn count).
    Returns an updated store or throws ex-info if any operation is invalid.")
  (as-of [store tx-id]
    "Returns a store view containing only facts transacted at or before tx-id.")
  (latest-tx [store]
    "Returns the highest transaction ID in the store, or nil if empty.")
  (all-datoms [store]
    "Returns all datoms in chronological order.")
  (current-facts [store]
    "Returns a map of {entity-id {attr value}} representing active facts.")
  (entity [store entity-id]
    "Returns the active entity map for entity-id, or nil if absent.")
  (entities [store]
    "Returns a sequence of all active entity maps.")
  (query-datoms [store pattern]
    "Returns active datoms matching pattern {:e ... :a ... :v ...}.
    Nil or omitted keys act as wildcards.")
  (entity-history [store entity-id]
    "Returns all datoms for entity-id in chronological order."))

(defn- expand-op
  [op]
  (cond
    (map? op)
    (let [e (:fairground/id op)]
      (when (nil? e)
        (throw (ex-info "Entity map in transaction must contain :fairground/id"
                        {:op op})))
      (keep (fn [[a v]]
              (when (some? v)
                [:add e a v]))
            op))

    (vector? op)
    (let [[kind e a v] op]
      (case kind
        :add
        (do
          (when (or (nil? e) (not (keyword? a)) (nil? v))
            (throw (ex-info "Invalid :add operation; expected [:add entity keyword-attr non-nil-val]"
                            {:op op})))
          [[:add e a v]])

        :retract
        (do
          (when (or (nil? e) (not (keyword? a)))
            (throw (ex-info "Invalid :retract operation; expected [:retract entity keyword-attr]"
                            {:op op})))
          [[:retract e a v]])

        (throw (ex-info "Unknown transaction operation kind" {:op op}))))

    :else
    (throw (ex-info "Invalid transaction operation; expected vector or entity map"
                    {:op op}))))

(defn- apply-datom-to-index
  [index {:keys [e a v tx added?]}]
  (if added?
    (assoc-in index [e a] {:v v :tx tx})
    (let [entity-map (dissoc (get index e) a)]
      (if (empty? entity-map)
        (dissoc index e)
        (assoc index e entity-map)))))

(defn- build-index
  [datoms]
  (reduce apply-datom-to-index {} datoms))

(defn- index->entity
  [attrs-map]
  (when (seq attrs-map)
    (reduce-kv (fn [acc a {:keys [v]}]
                 (assoc acc a v))
               {}
               attrs-map)))

(defrecord InMemoryStore [datoms index last-tx]
  TemporalStore
  (transact [this tx-id tx-data]
    (when-not (and (integer? tx-id) (>= tx-id 0))
      (throw (ex-info "Transaction ID (turn count) must be a non-negative integer"
                      {:tx-id tx-id})))
    (when (and (some? last-tx) (< tx-id last-tx))
      (throw (ex-info "Transaction ID must be monotonic (cannot transact earlier than latest-tx)"
                      {:tx-id tx-id :latest-tx last-tx})))
    (let [ops (vec (mapcat expand-op tx-data))
          {:keys [new-datoms new-index]}
          (reduce (fn [{:keys [new-datoms new-index]} [kind e a v]]
                    (case kind
                      :add
                      (let [datom {:e e :a a :v v :tx tx-id :added? true}]
                        {:new-datoms (conj new-datoms datom)
                         :new-index (apply-datom-to-index new-index datom)})

                      :retract
                      (let [existing (get-in new-index [e a])]
                        (if (and existing (or (nil? v) (= v (:v existing))))
                          (let [datom {:e e :a a :v (:v existing) :tx tx-id :added? false}]
                            {:new-datoms (conj new-datoms datom)
                             :new-index (apply-datom-to-index new-index datom)})
                          {:new-datoms new-datoms
                           :new-index new-index}))))
                  {:new-datoms datoms
                   :new-index index}
                  ops)]
      (->InMemoryStore new-datoms new-index tx-id)))

  (as-of [_ tx-id]
    (when-not (and (integer? tx-id) (>= tx-id 0))
      (throw (ex-info "as-of tx-id must be a non-negative integer" {:tx-id tx-id})))
    (let [filtered (into [] (filter #(<= (:tx %) tx-id)) datoms)
          new-last-tx (when (seq filtered)
                        (reduce max (map :tx filtered)))]
      (->InMemoryStore filtered (build-index filtered) new-last-tx)))

  (latest-tx [_]
    last-tx)

  (all-datoms [_]
    datoms)

  (current-facts [_]
    (reduce-kv (fn [acc e attrs-map]
                 (assoc acc e (index->entity attrs-map)))
               {}
               index))

  (entity [_ entity-id]
    (index->entity (get index entity-id)))

  (entities [_]
    (mapv index->entity (vals index)))

  (query-datoms [_ {:keys [e a v]}]
    (let [candidate-entities (if (some? e)
                               (if-let [attrs (get index e)]
                                 [[e attrs]]
                                 [])
                               (seq index))]
      (vec
       (for [[eid attrs-map] candidate-entities
             [attr {:keys [tx] val :v}] attrs-map
             :when (and (or (nil? a) (= a attr))
                        (or (nil? v) (= v val)))]
         {:e eid :a attr :v val :tx tx}))))

  (entity-history [_ entity-id]
    (into [] (filter #(= entity-id (:e %))) datoms)))

(defn memory-store
  "Creates an empty in-memory TemporalStore."
  []
  (->InMemoryStore [] {} nil))

(defn canonical-facts
  "Returns a deterministically ordered vector of [e a v] tuples for all active facts.
  Used for state hashing and debugging dumps."
  [store]
  (->> (current-facts store)
       (mapcat (fn [[e attrs]]
                 (map (fn [[a v]] [e a v]) attrs)))
       (sort-by (fn [[e a _]] [(pr-str e) (pr-str a)]))
       vec))
