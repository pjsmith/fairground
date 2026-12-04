(ns fairground.engine.ecs
  "Entity-Component System helpers built on top of the temporal triple store.

  An entity is a plain map of namespaced keys containing :fairground/id (a UUID).
  A component is a single namespaced keyword or a collection of keywords."
  (:require [fairground.engine.store :as store]))

(defn make-entity
  "Constructs an entity map, assigning a random UUID to :fairground/id if omitted."
  [attrs]
  (if (:fairground/id attrs)
    attrs
    (assoc attrs :fairground/id (java.util.UUID/randomUUID))))

(defn entity-id
  "Returns the entity's UUID identifier."
  [entity]
  (:fairground/id entity))

(defn has-component?
  "Returns true if entity possesses component (a keyword or collection of keywords)
  with non-nil values."
  [entity component]
  (cond
    (nil? entity) false
    (keyword? component) (some? (get entity component))
    (coll? component) (every? #(some? (get entity %)) component)
    :else (throw (ex-info "Component must be a keyword or collection of keywords"
                          {:component component}))))

(defn entities-with
  "Returns all active entities in store that possess component, sorted deterministically by ID."
  [st component]
  (->> (store/entities st)
       (filter #(has-component? % component))
       (sort-by #(str (:fairground/id %)))
       vec))

(defn find-entities
  "Returns all active entities in store matching pred, sorted deterministically by ID."
  [st pred]
  (->> (store/entities st)
       (filter pred)
       (sort-by #(str (:fairground/id %)))
       vec))

(defn upsert-entity-tx
  "Converts an entity map into transaction operations."
  [entity]
  (let [e (:fairground/id entity)]
    (when (nil? e)
      (throw (ex-info "Entity must have :fairground/id" {:entity entity})))
    (into []
          (keep (fn [[a v]]
                  (when (some? v)
                    [:add e a v])))
          entity)))

(defn retract-entity-tx
  "Produces transaction operations retracting all active attributes of entity-id."
  [st eid]
  (if-let [ent (store/entity st eid)]
    (mapv (fn [a] [:retract eid a]) (keys ent))
    []))
