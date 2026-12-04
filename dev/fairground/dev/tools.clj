(ns fairground.dev.tools
  "Dev-mode commands and omniscient inspection helpers.

  Loaded only when :dev is on the classpath. Dev-mode state mutations execute as
  atomic :dev/* commands through the engine's normal transaction and Merkle RNG
  pipeline, marking the run :dev-tainted? true."
  (:require [fairground.dev.logging :as dev-log]
            [fairground.engine.core :as engine]
            [fairground.engine.ecs :as ecs]
            [fairground.engine.map :as fg-map]
            [fairground.engine.scheduler :as sched]
            [fairground.engine.store :as store]))

(defn handle-dev-command
  "Executes a :dev/* command against the current world store.
  Returns the standard command result map with :dev-tainted? true."
  [{:keys [store level-map rng actor]}
   {:command/keys [type entity attr value pos]}]
  (case type
    :dev/set-attr
    (let [target-ent (store/entity store entity)]
      (cond
        (nil? target-ent)
        {:tx-data []
         :rng rng
         :events [{:event/type :ignored
                   :event/reason :dev-target-missing
                   :event/entity entity}]
         :status-change nil
         :action-cost 0}

        (not (keyword? attr))
        {:tx-data []
         :rng rng
         :events [{:event/type :ignored
                   :event/reason :dev-invalid-attr
                   :event/attr attr}]
         :status-change nil
         :action-cost 0}

        (nil? value)
        {:tx-data []
         :rng rng
         :events [{:event/type :ignored
                   :event/reason :dev-nil-value}]
         :status-change nil
         :action-cost 0}

        :else
        {:tx-data [[:add entity attr value]]
         :rng rng
         :events [{:event/type :dev/set-attr
                   :event/entity entity
                   :event/attr attr
                   :event/value value}]
         :status-change nil
         :action-cost 0
         :dev-tainted? true}))

    :dev/identify-all
    (let [items (ecs/find-entities store #(= :item (:fairground/kind %)))
          all-kinds (into (or (:fairground/known-item-kinds actor) #{})
                          (keep :item/true-kind items))
          actor-id (:fairground/id actor)
          item-tx (mapv (fn [item]
                          [:add (:fairground/id item) :item/buc-known? true])
                        items)]
      {:tx-data (into [[:add actor-id :fairground/known-item-kinds all-kinds]] item-tx)
       :rng rng
       :events [{:event/type :dev/identify-all
                 :event/count (count all-kinds)}]
       :status-change nil
       :action-cost 0
       :dev-tainted? true})

    :dev/heal
    (let [actor-id (:fairground/id actor)
          max-hp (or (:fairground/max-hp actor) (:fairground/hp actor) 20)]
      {:tx-data [[:add actor-id :fairground/hp max-hp]
                 [:add actor-id :fairground/alive? true]
                 [:add actor-id :fairground/blocks? true]]
       :rng rng
       :events [{:event/type :dev/heal :event/actor actor-id :event/hp max-hp}]
       :status-change nil
       :action-cost 0
       :dev-tainted? true})

    :dev/teleport
    (if (and (vector? pos) (= 2 (count pos)) (fg-map/in-bounds? level-map pos))
      {:tx-data [[:add (:fairground/id actor) :fairground/pos pos]]
       :rng rng
       :events [{:event/type :dev/teleport :event/actor (:fairground/id actor) :event/pos pos}]
       :status-change nil
       :action-cost 0
       :dev-tainted? true}
      {:tx-data []
       :rng rng
       :events [{:event/type :ignored :event/reason :dev-invalid-pos :event/pos pos}]
       :status-change nil
       :action-cost 0})

    :dev/possess
    (let [target (store/entity store entity)
          old-id (:fairground/id actor)]
      (cond
        (nil? target)
        {:tx-data []
         :rng rng
         :events [{:event/type :ignored :event/reason :dev-target-missing :event/entity entity}]
         :status-change nil
         :action-cost 0}

        (not (and (:fairground/actor? target) (:fairground/alive? target)))
        {:tx-data []
         :rng rng
         :events [{:event/type :ignored :event/reason :dev-target-not-living-actor :event/entity entity}]
         :status-change nil
         :action-cost 0}

        (= old-id entity)
        {:tx-data []
         :rng rng
         :events [{:event/type :dev/possess :event/from old-id :event/to entity}]
         :status-change nil
         :action-cost 0
         :dev-tainted? true}

        :else
        (let [tx (cond-> [[:add old-id :fairground/player? false]
                          [:add old-id :fairground/energy (dec sched/action-threshold)]
                          [:add entity :fairground/player? true]
                          [:add entity :fairground/energy sched/action-threshold]]
                   (nil? (:fairground/inventory target)) (conj [:add entity :fairground/inventory []])
                   (nil? (:fairground/known-item-kinds target)) (conj [:add entity :fairground/known-item-kinds #{}])
                   (nil? (:fairground/memory target)) (conj [:add entity :fairground/memory {}]))]
          {:tx-data tx
           :rng rng
           :events [{:event/type :dev/possess
                     :event/from old-id
                     :event/to entity
                     :event/target-name (:fairground/name target)}]
           :status-change :running
           :player-id-change entity
           :level-change (:fairground/level target)
           :action-cost 0
           :dev-tainted? true})))

    {:tx-data []
     :rng rng
     :events [{:event/type :ignored :event/reason :unknown-dev-command :event/command-type type}]
     :status-change nil
     :action-cost 0}))

(defn- build-appearance-truth
  [game-state st]
  (let [appearance-map (or (:engine/appearance-map game-state) {})
        content-items (get-in game-state [:engine/content :items] [])
        store-items (ecs/find-entities st #(= :item (:fairground/kind %)))
        all-items (concat content-items store-items)
        by-kind (reduce (fn [acc item]
                          (if-let [k (:item/true-kind item)]
                            (update acc k (fnil conj []) item)
                            acc))
                        {}
                        all-items)]
    (->> appearance-map
         (map (fn [[true-kind appearance]]
                (let [sample (first (get by-kind true-kind))]
                  {:appearance appearance
                   :true-kind true-kind
                   :true-name (or (:item/true-name sample) (name true-kind))
                   :fixed? (boolean (:item/fixed-appearance sample))
                   :effects (:item/effects sample)})))
         (sort-by :appearance)
         vec)))

(defn omniscient-snapshot
  "Returns a complete, unmasked dev snapshot of game-state bypassing the zero-leak filter."
  [game-state]
  (let [st (engine/world-store game-state)
        level-id (:engine/active-level game-state)
        live-map (engine/live-level-map st level-id)
        level-entities (ecs/find-entities st (fn [ent]
                                               (and (= (:fairground/level ent) level-id)
                                                    (some? (:fairground/pos ent))
                                                    (not= :tile (:fairground/kind ent)))))
        all-entities (->> (store/entities st)
                          (map #(dissoc % :fairground/level-map))
                          (sort-by (fn [e] [(str (:fairground/kind e)) (str (:fairground/id e))]))
                          vec)]
    {:meta {:version (:engine/version game-state)
            :code-hash engine/engine-code-hash
            :content-hash (:engine/content-hash game-state)
            :tx (:engine/tx game-state)
            :turn (:engine/turn game-state)
            :tick (:engine/tick game-state)
            :level level-id
            :seed (get-in game-state [:engine/rng :current-seed])
            :status (:engine/status game-state)
            :dev-tainted? (boolean (:engine/dev-tainted? game-state))}
     :level-map live-map
     :level-entities level-entities
     :all-entities all-entities
     :appearance-truth (build-appearance-truth game-state st)
     :logs (vec (take-last 100 (dev-log/entries)))}))
