(ns fairground.engine.command
  "Unified command execution with player and NPC parity.

  Both player and NPC actors issue plain command maps and are resolved through
  the same pure command execution pipeline."
  (:require [fairground.engine.ecs :as ecs]
            [fairground.engine.map :as fg-map]
            [fairground.engine.rng :as rng]
            [fairground.engine.store :as store]))

(def direction-deltas
  {:north [0 -1]
   :south [0 1]
   :east [1 0]
   :west [-1 0]
   :ne [1 -1]
   :nw [-1 -1]
   :se [1 1]
   :sw [-1 1]})

(defn- add-pos
  [[x y] [dx dy]]
  [(+ x dx) (+ y dy)])

(defn- living-blocking-actor-at
  [st level-id pos exclude-id]
  (first
   (ecs/find-entities
    st
    (fn [ent]
      (and (not= (:fairground/id ent) exclude-id)
           (= (:fairground/level ent) level-id)
           (= (:fairground/pos ent) pos)
           (:fairground/alive? ent)
           (:fairground/blocks? ent))))))

(defn- resolve-attack
  [rng-state attacker target]
  (let [base-atk (or (:fairground/attack attacker) 1)
        [bonus next-rng] (rng/next-range rng-state 0 2)
        damage (+ base-atk bonus)
        new-hp (max 0 (- (or (:fairground/hp target) 1) damage))
        killed? (zero? new-hp)
        target-id (:fairground/id target)
        tx-data (cond-> [[:add target-id :fairground/hp new-hp]]
                  killed? (conj [:add target-id :fairground/alive? false]
                                [:add target-id :fairground/blocks? false]))
        events (cond-> [{:event/type :attack
                         :event/attacker (:fairground/id attacker)
                         :event/target target-id
                         :event/damage damage
                         :event/remaining-hp new-hp}]
                 killed? (conj {:event/type :death
                                :event/actor target-id
                                :event/by (:fairground/id attacker)}))]
    {:tx-data tx-data
     :rng next-rng
     :events events
     :status-change (when (and killed? (:fairground/player? target))
                      :lost)}))

(defn execute-command
  "Executes a single actor command against the current working store and level map.
  Returns {:tx-data [...] :rng next-rng :events [...] :status-change kw-or-nil}."
  [{:keys [store level-map rng]} {:command/keys [type actor dir target] :as command}]
  (let [actor-ent (store/entity store actor)]
    (cond
      (or (nil? actor-ent) (not (:fairground/alive? actor-ent)))
      {:tx-data []
       :rng rng
       :events [{:event/type :ignored
                 :event/reason :actor-inactive
                 :event/command command}]
       :status-change nil}

      (= type :quit)
      (if (:fairground/player? actor-ent)
        {:tx-data []
         :rng rng
         :events [{:event/type :quit :event/actor actor}]
         :status-change :quit}
        {:tx-data []
         :rng rng
         :events [{:event/type :ignored :event/reason :npc-cannot-quit}]
         :status-change nil})

      (= type :wait)
      {:tx-data []
       :rng rng
       :events [{:event/type :wait :event/actor actor}]
       :status-change nil}

      (= type :attack)
      (if-let [target-ent (and target (store/entity store target))]
        (if (:fairground/alive? target-ent)
          (resolve-attack rng actor-ent target-ent)
          {:tx-data []
           :rng rng
           :events [{:event/type :ignored :event/reason :target-dead}]
           :status-change nil})
        {:tx-data []
         :rng rng
         :events [{:event/type :ignored :event/reason :target-missing}]
         :status-change nil})

      (= type :move)
      (if-let [delta (get direction-deltas dir)]
        (let [from-pos (:fairground/pos actor-ent)
              to-pos (add-pos from-pos delta)
              level-id (:fairground/level actor-ent)]
          (if-let [occupant (living-blocking-actor-at store level-id to-pos actor)]
            ;; Bump-to-attack works identically for players and NPCs
            (resolve-attack rng actor-ent occupant)
            (if (fg-map/walkable? level-map to-pos)
              {:tx-data [[:add actor :fairground/pos to-pos]]
               :rng rng
               :events [{:event/type :move
                         :event/actor actor
                         :event/from from-pos
                         :event/to to-pos}]
               :status-change nil}
              {:tx-data []
               :rng rng
               :events [{:event/type :blocked
                         :event/actor actor
                         :event/target-pos to-pos}]
               :status-change nil})))
        {:tx-data []
         :rng rng
         :events [{:event/type :ignored
                   :event/reason :unknown-direction
                   :event/dir dir}]
         :status-change nil})

      :else
      {:tx-data []
       :rng rng
       :events [{:event/type :ignored
                 :event/reason :unknown-command
                 :event/command command}]
       :status-change nil})))

(defn- step-direction-toward
  [[x1 y1] [x2 y2]]
  (let [dx (compare x2 x1)
        dy (compare y2 y1)]
    (cond
      (and (zero? dx) (neg? dy)) :north
      (and (zero? dx) (pos? dy)) :south
      (and (pos? dx) (zero? dy)) :east
      (and (neg? dx) (zero? dy)) :west
      (and (pos? dx) (neg? dy)) :ne
      (and (neg? dx) (neg? dy)) :nw
      (and (pos? dx) (pos? dy)) :se
      (and (neg? dx) (pos? dy)) :sw
      :else nil)))

(defn decide-npc-command
  "Determines an NPC's next command using only its composited (perceived) map and the turn RNG.
  Returns [command next-rng]."
  [perceived-map npc rng-state]
  (let [npc-id (:fairground/id npc)
        npc-pos (:fairground/pos npc)
        visible-player (->> (:level/tiles perceived-map)
                            vals
                            (mapcat :tile/entities)
                            (filter :fairground/player?)
                            first)]
    (if visible-player
      (if-let [dir (step-direction-toward npc-pos (:fairground/pos visible-player))]
        [{:command/type :move :command/actor npc-id :command/dir dir} rng-state]
        [{:command/type :wait :command/actor npc-id} rng-state])
      (let [[roll rng1] (rng/next-int rng-state 5)]
        (if (zero? roll)
          [{:command/type :wait :command/actor npc-id} rng1]
          (let [[dir rng2] (rng/next-choice rng1 [:north :south :east :west])]
            [{:command/type :move :command/actor npc-id :command/dir dir} rng2]))))))
