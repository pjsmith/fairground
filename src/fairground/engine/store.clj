(ns fairground.engine.store
  "Temporal triple store protocols and in-memory backend.

  Supports multiple logical TemporalStores (e.g. [:world run-id], [:prefs profile-id])
  backed by a single physical StoreBackend.

  Facts are stored as temporal datoms {:e entity :a attr :v val :tx tx-id :added? bool}
  where :tx increases monotonically."
  (:refer-clojure :exclude []))

(defprotocol TemporalStore
  "Abstract persistence surface for a logical temporal triple store."
  (transact [store tx-id tx-data]
    "Atomically applies tx-data at transaction tx-id.
    Returns an updated store or throws ex-info if any operation is invalid.")
  (as-of [store tx-id]
    "Returns a store view containing only facts transacted at or before tx-id.")
  (latest-tx [store]
    "Returns the highest transaction ID in the store, or nil if empty.")
  (all-datoms [store]
    "Returns all datoms in chronological order.")
  (tx-datoms [store tx-id]
    "Returns all datoms committed in transaction tx-id.")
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

(defprotocol StoreBackend
  "Physical storage backend hosting multiple isolated logical TemporalStores
  (e.g. [:world run-id] and [:prefs profile-id])."
  (get-store [backend store-id]
    "Returns the logical TemporalStore for store-id (creating an empty one if absent).")
  (put-store [backend store-id store]
    "Returns an updated backend with store stored under store-id.")
  (list-stores [backend]
    "Returns a sorted vector of logical store IDs present in this backend."))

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

(defrecord InMemoryStore [datoms index last-tx tx-index]
  TemporalStore
  (transact [_ tx-id tx-data]
    (when-not (and (integer? tx-id) (>= tx-id 0))
      (throw (ex-info "Transaction ID must be a non-negative integer"
                      {:tx-id tx-id})))
    (when (and (some? last-tx) (< tx-id last-tx))
      (throw (ex-info "Transaction ID must be monotonic (cannot transact earlier than latest-tx)"
                      {:tx-id tx-id :latest-tx last-tx})))
    (let [ops (vec (mapcat expand-op tx-data))
          {:keys [new-datoms delta-datoms new-index]}
          (reduce (fn [{:keys [new-datoms delta-datoms new-index]} [kind e a v]]
                    (case kind
                      :add
                      (let [datom {:e e :a a :v v :tx tx-id :added? true}]
                        {:new-datoms (conj new-datoms datom)
                         :delta-datoms (conj delta-datoms datom)
                         :new-index (apply-datom-to-index new-index datom)})

                      :retract
                      (let [existing (get-in new-index [e a])]
                        (if (and existing (or (nil? v) (= v (:v existing))))
                          (let [datom {:e e :a a :v (:v existing) :tx tx-id :added? false}]
                            {:new-datoms (conj new-datoms datom)
                             :delta-datoms (conj delta-datoms datom)
                             :new-index (apply-datom-to-index new-index datom)})
                          {:new-datoms new-datoms
                           :delta-datoms delta-datoms
                           :new-index new-index}))))
                  {:new-datoms datoms
                   :delta-datoms []
                   :new-index index}
                  ops)
          new-tx-index (update tx-index tx-id (fnil into []) delta-datoms)]
      (->InMemoryStore new-datoms new-index tx-id new-tx-index)))

  (as-of [_ tx-id]
    (when-not (and (integer? tx-id) (>= tx-id 0))
      (throw (ex-info "as-of tx-id must be a non-negative integer" {:tx-id tx-id})))
    (let [filtered (into [] (filter #(<= (:tx %) tx-id)) datoms)
          new-last-tx (when (seq filtered)
                        (reduce max (map :tx filtered)))
          new-tx-index (into {} (filter (fn [[k _]] (<= k tx-id))) tx-index)]
      (->InMemoryStore filtered (build-index filtered) new-last-tx new-tx-index)))

  (latest-tx [_]
    last-tx)

  (all-datoms [_]
    datoms)

  (tx-datoms [_ tx-id]
    (get tx-index tx-id []))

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
  (->InMemoryStore [] {} nil {}))

(defrecord InMemoryBackend [stores]
  StoreBackend
  (get-store [_ store-id]
    (get stores store-id (memory-store)))
  (put-store [_ store-id st]
    (->InMemoryBackend (assoc stores store-id st)))
  (list-stores [_]
    (->> (keys stores)
         (sort-by pr-str)
         vec)))

(defn memory-backend
  "Creates an in-memory StoreBackend hosting multiple logical TemporalStores."
  []
  (->InMemoryBackend {}))

(defn transact-in-backend
  "Convenience helper: transacts tx-data into logical store store-id within backend."
  [backend store-id tx-id tx-data]
  (let [updated (transact (get-store backend store-id) tx-id tx-data)]
    (put-store backend store-id updated)))

(defn next-tx
  "Returns the next sequential transaction ID for store (0 if empty)."
  [st]
  (if-let [t (latest-tx st)]
    (inc t)
    0))

(defn canonical-facts
  "Returns a deterministically ordered vector of [e a v] tuples for all active facts."
  [st]
  (->> (current-facts st)
       (mapcat (fn [[e attrs]]
                 (map (fn [[a v]] [e a v]) attrs)))
       (sort-by (fn [[e a _]] [(pr-str e) (pr-str a)]))
       vec))

(defn canonical-tx-delta
  "Returns a deterministically ordered vector of [e a v added?] tuples for datoms
  committed in transaction tx-id. Used for O(delta) Merkle RNG hash chaining."
  [st tx-id]
  (->> (tx-datoms st tx-id)
       (mapv (fn [{:keys [e a v added?]}] [e a v added?]))
       (sort-by (fn [[e a v added?]] [(pr-str e) (pr-str a) (pr-str v) (str added?)]))
       vec))
