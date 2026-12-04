(ns fairground.engine.core
  "Core Fairground game engine: logical multi-store persistence, variable-speed
  energy/tick scheduler, per-action atomic transactions, hashed-delta Merkle RNG,
  zero-leak perception, off-level catch-up simulation, lossless replay, and time-travel."
  (:require [clojure.java.io :as io]
            [fairground.engine.command :as cmd]
            [fairground.engine.ecs :as ecs]
            [fairground.engine.events :as events]
            [fairground.engine.map :as fg-map]
            [fairground.engine.perception :as perception]
            [fairground.engine.ports :as ports]
            [fairground.engine.rng :as rng]
            [fairground.engine.scheduler :as sched]
            [fairground.engine.store :as store]))

(def base-version "0.1.0")

(def ^:private engine-source-resources
  ["fairground/engine/command.clj"
   "fairground/engine/core.clj"
   "fairground/engine/ecs.clj"
   "fairground/engine/events.clj"
   "fairground/engine/map.clj"
   "fairground/engine/perception.clj"
   "fairground/engine/ports.clj"
   "fairground/engine/rng.clj"
   "fairground/engine/scheduler.clj"
   "fairground/engine/store.clj"])

(defn compute-engine-code-hash
  "Computes a deterministic SHA-256 hash over the engine source files on the classpath."
  []
  (let [entries (->> (sort engine-source-resources)
                     (mapv (fn [path]
                             [path (if-let [res (io/resource path)]
                                     (slurp res)
                                     "")])))]
    (rng/sha256-hex (rng/canonical-str entries))))

(def engine-code-hash
  (compute-engine-code-hash))

(def engine-version
  (str base-version "+" (subs engine-code-hash 0 12)))

(defn dev-resolve
  "Resolves a dev namespace symbol only if :dev is on the classpath; returns nil otherwise."
  [sym]
  (try
    (requiring-resolve sym)
    (catch java.io.FileNotFoundException _
      nil)))

(defn dev-mode?
  "Returns true when the :dev alias tools are loaded/available on the classpath."
  []
  (boolean (dev-resolve 'fairground.dev.tools/handle-dev-command)))

(defn dev-log!
  "Emits a structured verbose log entry when :dev logging is available; no-op otherwise."
  [level event data]
  (when-let [log-fn (dev-resolve 'fairground.dev.logging/log!)]
    (log-fn level event data)))

(defn- level-entity-id
  [level-id]
  [:fairground/level-entity level-id])

(defn world-store
  "Returns the active run's logical :world TemporalStore from game-state."
  [game-state]
  (store/get-store (:engine/backend game-state) (:engine/world-store-id game-state)))

(defn prefs-store
  "Returns the isolated logical :prefs TemporalStore from game-state."
  [game-state]
  (store/get-store (:engine/backend game-state) (:engine/prefs-store-id game-state)))

(defn update-prefs
  "Transacts preference/keymap updates into the isolated :prefs store without
  touching :world or the Merkle RNG."
  [game-state tx-data]
  (let [ps (prefs-store game-state)
        next-pref-tx (store/next-tx ps)
        updated-ps (store/transact ps next-pref-tx tx-data)
        backend (store/put-store (:engine/backend game-state)
                                 (:engine/prefs-store-id game-state)
                                 updated-ps)]
    (assoc game-state :engine/backend backend)))

(defn undo-prefs
  "Rewinds the isolated :prefs store by one transaction (undo) without affecting :world."
  [game-state]
  (let [ps (prefs-store game-state)
        cur-tx (store/latest-tx ps)]
    (if (and (some? cur-tx) (pos? cur-tx))
      (let [prev-ps (store/as-of ps (dec cur-tx))
            backend (store/put-store (:engine/backend game-state)
                                     (:engine/prefs-store-id game-state)
                                     prev-ps)]
        (assoc game-state :engine/backend backend))
      game-state)))

(defn base-level-map
  "Retrieves the base generated terrain map for level-id from world-store."
  [st level-id]
  (:fairground/level-map (store/entity st (level-entity-id level-id))))

(defn live-level-map
  "Materializes the live reality map for level-id by applying sparse tile mutations
  from world-store onto the level's base map."
  [st level-id]
  (fg-map/materialize-map st (base-level-map st level-id)))

(defn- active-level-entities
  [st level-id]
  (ecs/find-entities st (fn [ent]
                          (and (= (:fairground/level ent) level-id)
                               (some? (:fairground/pos ent))
                               (or (:fairground/alive? ent)
                                   (= :item (:fairground/kind ent)))))))

(defn- living-level-actors
  [st level-id]
  (ecs/find-entities st (fn [ent]
                          (and (:fairground/actor? ent)
                               (:fairground/alive? ent)
                               (= (:fairground/level ent) level-id)))))

(defn actor-view
  "Produces the zero-leak composited map as perceived by actor-id."
  ([game-state actor-id]
   (actor-view game-state actor-id []))
  ([game-state actor-id extra-transforms]
   (let [st (world-store game-state)
         actor (store/entity st actor-id)
         level-id (:fairground/level actor)
         base-map (base-level-map st level-id)
         ents (active-level-entities st level-id)]
     (perception/perceived-map st base-map actor ents extra-transforms))))

(defn- spawn-npcs
  [rng-state content level-id level-map occupied-positions]
  (let [npc-defs (or (:npcs content) [])
        walkable-positions (->> (:level/tiles level-map)
                                (filter (fn [[pos tile]]
                                          (and (:tile/walkable? tile)
                                               (not (contains? occupied-positions pos)))))
                                (map first)
                                (sort)
                                vec)]
    (loop [remaining npc-defs
           avail walkable-positions
           npcs []
           cur-rng rng-state]
      (if (or (empty? remaining) (empty? avail))
        [npcs cur-rng]
        (let [npc-def (first remaining)
              [idx r1] (rng/next-int cur-rng (count avail))
              pos (nth avail idx)
              next-avail (into (subvec avail 0 idx) (subvec avail (inc idx)))
              [eid r2] (rng/next-uuid r1)
              npc (merge {:fairground/id eid
                          :fairground/kind :npc
                          :fairground/name "Goblin"
                          :fairground/level level-id
                          :fairground/pos pos
                          :fairground/hp 6
                          :fairground/max-hp 6
                          :fairground/attack 2
                          :fairground/speed sched/default-speed
                          :fairground/energy (dec sched/action-threshold)
                          :fairground/vision-radius 5
                          :fairground/actor? true
                          :fairground/player? false
                          :fairground/alive? true
                          :fairground/blocks? true
                          :fairground/memory {}}
                         npc-def)]
          (recur (rest remaining) next-avail (conj npcs npc) r2))))))

(defn- roll-instance-buc
  "Deterministically rolls per-instance blessed/uncursed/cursed status (15% / 70% / 15%)."
  [rng-state]
  (let [[roll next-rng] (rng/next-int rng-state 100)]
    [(cond
       (< roll 15) :blessed
       (< roll 85) :uncursed
       :else :cursed)
     next-rng]))

(defn- spawn-items
  [rng-state content level-id level-map occupied-positions appearance-map]
  (let [item-defs (or (:items content) [])
        walkable-positions (->> (:level/tiles level-map)
                                (filter (fn [[pos tile]]
                                          (and (:tile/walkable? tile)
                                               (not (contains? occupied-positions pos)))))
                                (map first)
                                (sort)
                                vec)]
    (loop [remaining item-defs
           avail walkable-positions
           items []
           cur-rng rng-state]
      (if (or (empty? remaining) (empty? avail))
        [items cur-rng]
        (let [item-def (first remaining)
              [idx r1] (rng/next-int cur-rng (count avail))
              pos (nth avail idx)
              next-avail (into (subvec avail 0 idx) (subvec avail (inc idx)))
              [eid r2] (rng/next-uuid r1)
              [rolled-buc r3] (if (:item/buc item-def)
                                [(:item/buc item-def) r2]
                                (roll-instance-buc r2))
              true-kind (:item/true-kind item-def)
              unid-name (or (:item/fixed-appearance item-def)
                            (get appearance-map true-kind)
                            (:item/unidentified-name item-def)
                            "mysterious item")
              item (merge {:fairground/id eid
                           :fairground/kind :item
                           :fairground/level level-id
                           :fairground/pos pos}
                          item-def
                          {:item/buc rolled-buc
                           :item/unidentified-name unid-name})]
          (recur (rest remaining) next-avail (conj items item) r3))))))

(defn- assign-appearances
  "Deterministically maps each unique :item/true-kind to either its :item/fixed-appearance
  or a unique randomized appearance drawn from its :item/appearance-pool (or legacy :appearances)."
  [rng-state content]
  (let [items (or (:items content) [])
        pools (cond-> (or (:appearance-pools content) {})
                (seq (:appearances content))
                (assoc :default (vec (:appearances content))))
        ;; Group unique item kinds deterministically
        kind-defs (->> items
                       (filter :item/true-kind)
                       (reduce (fn [acc item]
                                 (let [k (:item/true-kind item)]
                                   (if (contains? acc k)
                                     acc
                                     (assoc acc k item))))
                               {})
                       (sort-by (comp str key)))]
    (loop [remaining kind-defs
           avail-pools (reduce-kv (fn [acc k v] (assoc acc k (vec v))) {} pools)
           mapping {}
           cur-rng rng-state]
      (if (empty? remaining)
        [mapping cur-rng]
        (let [[true-kind item-def] (first remaining)]
          (if-let [fixed (:item/fixed-appearance item-def)]
            (recur (rest remaining) avail-pools (assoc mapping true-kind fixed) cur-rng)
            (let [pool-key (or (:item/appearance-pool item-def) :default)
                  pool (get avail-pools pool-key [])]
              (if (empty? pool)
                (recur (rest remaining) avail-pools mapping cur-rng)
                (let [[idx r1] (rng/next-int cur-rng (count pool))
                      chosen (nth pool idx)
                      next-pool (into (subvec pool 0 idx) (subvec pool (inc idx)))]
                  (recur (rest remaining)
                         (assoc avail-pools pool-key next-pool)
                         (assoc mapping true-kind chosen)
                         r1))))))))))

(defn- depth->level-id
  [depth]
  (keyword (str "dungeon-" depth)))

(defn new-game
  "Initializes a new Fairground game state using a physical StoreBackend hosting
  isolated :world and :prefs logical stores."
  [{:keys [seed content content-port backend world-store-id prefs-store-id
           game-version level-config op-registry]
    :or {game-version engine-version
         world-store-id [:world :default]
         prefs-store-id [:prefs :default]
         level-config {:level-id :dungeon-1
                       :width 24
                       :height 16
                       :max-rooms 5}}}]
  (let [resolved-content (cond
                           content-port (ports/load-content content-port)
                           content content
                           :else {})
        c-hash (if content-port
                 (ports/content-hash content-port)
                 (rng/sha256-hex (rng/canonical-str resolved-content)))
        phys-backend (or backend (store/memory-backend))
        base-world (store/memory-store)
        rng0 (rng/init-rng {:seed seed
                            :game-version game-version
                            :content-hash c-hash})
        [appearance-map rng0'] (assign-appearances rng0 resolved-content)
        [generated-map meta-info rng1] (fg-map/generate-rooms-dungeon rng0' level-config)
        level-id (:level/id generated-map)
        [player-id rng2] (rng/next-uuid rng1)
        player-pos (:spawn-pos meta-info)
        player (merge {:fairground/id player-id
                       :fairground/kind :player
                       :fairground/name "Adventurer"
                       :fairground/level level-id
                       :fairground/pos player-pos
                       :fairground/hp 20
                       :fairground/max-hp 20
                       :fairground/attack 4
                       :fairground/speed sched/default-speed
                       :fairground/energy sched/action-threshold
                       :fairground/vision-radius 6
                       :fairground/actor? true
                       :fairground/player? true
                       :fairground/alive? true
                       :fairground/blocks? true
                       :fairground/inventory []
                       :fairground/equipped []
                       :fairground/known-item-kinds #{}
                       :fairground/memory {}}
                      (:player resolved-content))
        [npcs rng3] (spawn-npcs rng2 resolved-content level-id generated-map #{player-pos})
        npc-positions (into #{player-pos} (map :fairground/pos npcs))
        [items rng4] (spawn-items rng3 resolved-content level-id generated-map npc-positions appearance-map)
        level-ent {:fairground/id (level-entity-id level-id)
                   :fairground/kind :level
                   :fairground/level-id level-id
                   :level/depth 1
                   :level/spawn-pos player-pos
                   :level/stairs-down-pos (:stairs-down-pos meta-info)
                   :fairground/level-map generated-map
                   :level/last-active-tick 0}
        clock-ent {:fairground/id :fairground/clock
                   :fairground/kind :clock
                   :world/tick 0}
        initial-tx (concat (ecs/upsert-entity-tx clock-ent)
                           (ecs/upsert-entity-tx level-ent)
                           (ecs/upsert-entity-tx player)
                           (mapcat ecs/upsert-entity-tx npcs)
                           (mapcat ecs/upsert-entity-tx items))
        world0 (store/transact base-world 0 initial-tx)
        ;; Compute initial player memory and persist at tx 0
        temp-backend (store/put-store phys-backend world-store-id world0)
        temp-state {:engine/backend temp-backend
                    :engine/world-store-id world-store-id}
        initial-view (actor-view temp-state player-id)
        initial-memory (fg-map/update-memory {} initial-view)
        world0-with-mem (store/transact world0 0 [[:add player-id :fairground/memory initial-memory]])
        final-backend (store/put-store phys-backend world-store-id world0-with-mem)
        rng-ready (rng/advance-seed rng4 world0-with-mem 0)
        initial-state {:engine/version game-version
                       :engine/initial-seed (str seed)
                       :engine/content resolved-content
                       :engine/content-hash c-hash
                       :engine/level-config level-config
                       :engine/appearance-map appearance-map
                       :engine/op-registry (or op-registry events/default-ops)
                       :engine/backend final-backend
                       :engine/world-store-id world-store-id
                       :engine/prefs-store-id prefs-store-id
                       :engine/rng rng-ready
                       :engine/seed-history {0 (:current-seed rng-ready)}
                       :engine/tx 0
                       :engine/turn 0
                       :engine/tick 0
                       :engine/status :running
                       :engine/dev-tainted? false
                       :engine/player-id player-id
                       :engine/active-level level-id
                       :engine/command-log []
                       :engine/tx-at-turn {0 0}
                       :engine/events [{:event/type :game-started :event/tx 0}]}]
    (dev-log! :debug :engine/new-game
              {:version game-version
               :seed (str seed)
               :content-hash c-hash
               :level level-id
               :npcs (count npcs)
               :items (count items)})
    initial-state))

(defn- commit-actor-action
  "Executes and commits a single actor action as one atomic tx in :world,
  advancing the hashed-delta Merkle RNG."
  [game-state actor-id command {:keys [ticks-elapsed energy-updates]} prepared-rng]
  (let [next-tx (inc (:engine/tx game-state))
        st (world-store game-state)
        level-id (:engine/active-level game-state)
        live-map (live-level-map st level-id)
        new-tick (+ (:engine/tick game-state) ticks-elapsed)
        action-rng (or prepared-rng
                       (rng/begin-turn (:engine/rng game-state)
                                       {:game-version (:engine/version game-state)
                                        :content-hash (:engine/content-hash game-state)}))
        res (cmd/execute-command {:store st
                                  :level-map live-map
                                  :rng action-rng
                                  :current-tick new-tick
                                  :op-registry (:engine/op-registry game-state)
                                  :dev-command-handler (dev-resolve 'fairground.dev.tools/handle-dev-command)}
                                 (assoc command :command/actor actor-id))
        actor-before (store/entity st actor-id)
        active-statuses (:fairground/statuses actor-before)
        expired-tx (if (seq active-statuses)
                     (let [remaining (vec (filter #(> (or (:status/until-tick %) Long/MAX_VALUE) new-tick)
                                                  active-statuses))]
                       (if (not= (count remaining) (count active-statuses))
                         [[:add actor-id :fairground/statuses remaining]]
                         []))
                     [])
        actor-energy-before (get energy-updates actor-id
                                 (or (:fairground/energy actor-before) 0))
        actor-energy-after (sched/spend-energy actor-energy-before (:action-cost res))
        energy-tx (into []
                        (map (fn [[aid e]]
                               [:add aid :fairground/energy
                                (if (= aid actor-id) actor-energy-after e)]))
                        (assoc energy-updates actor-id actor-energy-before))
        clock-tx (if (pos? ticks-elapsed)
                   [[:add :fairground/clock :world/tick new-tick]
                    [:add (level-entity-id level-id) :level/last-active-tick new-tick]]
                   [])
        staged-tx (vec (concat clock-tx energy-tx expired-tx (:tx-data res)))
        next-player-id (or (:player-id-change res) (:engine/player-id game-state))
        next-level-id (or (:level-change res) level-id)
        ;; Recompute player's remembered tiles when the player moved or switched bodies
        player-needs-mem? (or (some? (:player-id-change res))
                              (and (= actor-id next-player-id)
                                   (some #(= :move (:event/type %)) (:events res))))
        committed-world
        (if player-needs-mem?
          (let [staged-world (store/transact st next-tx staged-tx)
                player-after (store/entity staged-world next-player-id)]
            (if (and player-after (:fairground/alive? player-after))
              (let [temp-backend (store/put-store (:engine/backend game-state)
                                                  (:engine/world-store-id game-state)
                                                  staged-world)
                    p-view (actor-view (assoc game-state
                                              :engine/backend temp-backend
                                              :engine/active-level next-level-id)
                                       next-player-id)
                    new-mem (fg-map/update-memory (:fairground/memory player-after) p-view)]
                (if (not= new-mem (:fairground/memory player-after))
                  (store/transact st next-tx (conj staged-tx [:add next-player-id :fairground/memory new-mem]))
                  staged-world))
              staged-world))
          (store/transact st next-tx staged-tx))
        next-rng (rng/advance-seed (:rng res) committed-world next-tx)
        next-backend (store/put-store (:engine/backend game-state)
                                      (:engine/world-store-id game-state)
                                      committed-world)
        next-status (or (:status-change res) (:engine/status game-state))
        dev-tainted? (boolean (or (:engine/dev-tainted? game-state)
                                  (:dev-tainted? res)))]
    (dev-log! :debug :engine/action-committed
              {:tx next-tx
               :tick new-tick
               :actor actor-id
               :command command
               :events (:events res)
               :seed (:current-seed next-rng)
               :dev-tainted? dev-tainted?})
    (-> game-state
        (assoc :engine/backend next-backend
               :engine/rng next-rng
               :engine/tx next-tx
               :engine/tick new-tick
               :engine/status next-status
               :engine/player-id next-player-id
               :engine/active-level next-level-id
               :engine/dev-tainted? dev-tainted?)
        (update :engine/seed-history assoc next-tx (:current-seed next-rng))
        (update :engine/events into (:events res)))))

(defn- advance-npcs-until-player
  "Runs the variable-speed energy/tick scheduler for NPCs until the player is next
  ready to act (or the game is no longer :running). Each NPC action is its own atomic tx."
  [game-state]
  (loop [state game-state]
    (if (not= :running (:engine/status state))
      state
      (let [st (world-store state)
            actors (living-level-actors st (:engine/active-level state))
            sched-res (sched/next-ready-actor actors)]
        (if (or (nil? sched-res)
                (= (:actor-id sched-res) (:engine/player-id state)))
          state
          (let [npc-id (:actor-id sched-res)
                npc (store/entity st npc-id)
                perceived (actor-view state npc-id)
                action-rng (rng/begin-turn (:engine/rng state)
                                           {:game-version (:engine/version state)
                                            :content-hash (:engine/content-hash state)})
                [npc-cmd rng-after-ai] (cmd/decide-npc-command perceived npc action-rng)
                next-state (commit-actor-action state
                                                npc-id
                                                npc-cmd
                                                sched-res
                                                rng-after-ai)]
            (recur next-state)))))))

(defn enter-level
  "Transitions the player to target-level-id and runs deterministic off-level
  catch-up simulation on target-level-id based on elapsed :world/tick since
  the level was last active."
  [game-state target-level-id target-pos]
  (let [st (world-store game-state)
        current-tick (:engine/tick game-state)
        prev-level-id (:engine/active-level game-state)
        target-level-ent (store/entity st (level-entity-id target-level-id))]
    (when-not target-level-ent
      (throw (ex-info "Target level does not exist in world store"
                      {:target-level-id target-level-id})))
    (let [last-tick (or (:level/last-active-tick target-level-ent) current-tick)
          elapsed (max 0 (- current-tick last-tick))
          regen-amount (quot elapsed 50)
          npcs-on-target (filter #(not (:fairground/player? %))
                                 (living-level-actors st target-level-id))
          catchup-tx (when (pos? regen-amount)
                       (keep (fn [npc]
                               (let [hp (:fairground/hp npc)
                                     max-hp (:fairground/max-hp npc)
                                     healed (min max-hp (+ hp regen-amount))]
                                 (when (> healed hp)
                                   [:add (:fairground/id npc) :fairground/hp healed])))
                             npcs-on-target))
          player-id (:engine/player-id game-state)
          tx-data (concat [[:add (level-entity-id prev-level-id) :level/last-active-tick current-tick]
                           [:add (level-entity-id target-level-id) :level/last-active-tick current-tick]
                           [:add player-id :fairground/level target-level-id]
                           [:add player-id :fairground/pos target-pos]
                           [:add player-id :fairground/memory {}]]
                          catchup-tx)
          next-tx (inc (:engine/tx game-state))
          committed (store/transact st next-tx tx-data)
          next-rng (rng/advance-seed (:engine/rng game-state) committed next-tx)
          next-backend (store/put-store (:engine/backend game-state)
                                        (:engine/world-store-id game-state)
                                        committed)]
      (dev-log! :debug :engine/level-entered
                {:tx next-tx
                 :level target-level-id
                 :catchup-ticks elapsed})
      (-> game-state
          (assoc :engine/backend next-backend
                 :engine/rng next-rng
                 :engine/tx next-tx
                 :engine/active-level target-level-id)
          (update :engine/seed-history assoc next-tx (:current-seed next-rng))
          (update :engine/events conj {:event/type :level-entered
                                       :event/level target-level-id
                                       :event/catchup-ticks elapsed})))))

(defn step-turn
  "Executes one player command (1 atomic tx) and then advances all ready NPCs
  via the variable-speed energy/tick scheduler (each NPC action committing its own
  atomic tx) until the player is ready to act again."
  [game-state player-command]
  (if (not= :running (:engine/status game-state))
    game-state
    (let [state-at-player (advance-npcs-until-player (assoc game-state :engine/events []))
          st (world-store state-at-player)
          actors (living-level-actors st (:engine/active-level state-at-player))
          sched-res (or (sched/next-ready-actor actors)
                        {:actor-id (:engine/player-id state-at-player)
                         :ticks-elapsed 0
                         :energy-updates {}})
          after-player (commit-actor-action state-at-player
                                            (:engine/player-id state-at-player)
                                            player-command
                                            sched-res
                                            nil)
          after-transition
          (let [st-after (world-store after-player)
                cur-level-id (:engine/active-level after-player)
                cur-level-ent (store/entity st-after (level-entity-id cur-level-id))
                cur-depth (or (:level/depth cur-level-ent) 1)
                p-cmd-type (:command/type player-command)
                tile-type (:tile/type (fg-map/tile-at (live-level-map st-after cur-level-id)
                                                      (:fairground/pos (store/entity st-after (:engine/player-id after-player)))))]
            (cond
              (and (= :descend p-cmd-type) (= :stairs-down tile-type))
              (let [next-depth (inc cur-depth)
                    target-id (depth->level-id next-depth)]
                (if-let [existing (store/entity st-after (level-entity-id target-id))]
                  (enter-level after-player target-id (:level/spawn-pos existing))
                  (let [rng-tr (rng/begin-turn (:engine/rng after-player)
                                               {:game-version (:engine/version after-player)
                                                :content-hash (:engine/content-hash after-player)})
                        cfg (assoc (:engine/level-config after-player) :level-id target-id)
                        [raw-map meta-info r1] (fg-map/generate-rooms-dungeon rng-tr cfg)
                        spawn-pos (:spawn-pos meta-info)
                        ;; Place stairs-up at the new level's spawn-pos
                        new-map (assoc-in raw-map [:level/tiles spawn-pos] fg-map/stairs-up-tile)
                        [npcs r2] (spawn-npcs r1 (:engine/content after-player) target-id new-map #{spawn-pos})
                        occ (into #{spawn-pos} (map :fairground/pos npcs))
                        [items r3] (spawn-items r2 (:engine/content after-player) target-id new-map occ (:engine/appearance-map after-player))
                        new-level-ent {:fairground/id (level-entity-id target-id)
                                       :fairground/kind :level
                                       :fairground/level-id target-id
                                       :level/depth next-depth
                                       :level/spawn-pos spawn-pos
                                       :level/stairs-down-pos (:stairs-down-pos meta-info)
                                       :fairground/level-map new-map
                                       :level/last-active-tick (:engine/tick after-player)}
                        player-id (:engine/player-id after-player)
                        gen-tx (concat (ecs/upsert-entity-tx new-level-ent)
                                       (mapcat ecs/upsert-entity-tx npcs)
                                       (mapcat ecs/upsert-entity-tx items)
                                       [[:add (level-entity-id cur-level-id) :level/last-active-tick (:engine/tick after-player)]
                                        [:add player-id :fairground/level target-id]
                                        [:add player-id :fairground/pos spawn-pos]
                                        [:add player-id :fairground/memory {}]])
                        next-tx (inc (:engine/tx after-player))
                        w1 (store/transact st-after next-tx gen-tx)
                        tb (store/put-store (:engine/backend after-player)
                                            (:engine/world-store-id after-player)
                                            w1)
                        v1 (actor-view (assoc after-player :engine/backend tb :engine/active-level target-id) player-id)
                        mem1 (fg-map/update-memory {} v1)
                        w2 (store/transact st-after next-tx (conj (vec gen-tx) [:add player-id :fairground/memory mem1]))
                        next-rng (rng/advance-seed r3 w2 next-tx)
                        nb (store/put-store (:engine/backend after-player)
                                            (:engine/world-store-id after-player)
                                            w2)]
                    (-> after-player
                        (assoc :engine/backend nb
                               :engine/rng next-rng
                               :engine/tx next-tx
                               :engine/active-level target-id)
                        (update :engine/seed-history assoc next-tx (:current-seed next-rng))
                        (update :engine/events conj {:event/type :level-entered
                                                     :event/level target-id
                                                     :event/depth next-depth
                                                     :event/catchup-ticks 0})))))

              (and (= :ascend p-cmd-type) (= :stairs-up tile-type) (> cur-depth 1))
              (let [prev-depth (dec cur-depth)
                    target-id (depth->level-id prev-depth)
                    prev-ent (store/entity st-after (level-entity-id target-id))]
                (enter-level after-player target-id (or (:level/stairs-down-pos prev-ent)
                                                        (:level/spawn-pos prev-ent))))

              :else
              after-player))
          after-npcs (advance-npcs-until-player after-transition)
          next-turn (inc (:engine/turn game-state))]
      (-> after-npcs
          (assoc :engine/turn next-turn)
          (update :engine/tx-at-turn assoc next-turn (:engine/tx after-npcs))
          (update :engine/command-log conj (dissoc player-command :command/actor))))))

(defn view-model
  "Builds a strict zero-leak pure-data view model for OutputPort/render!."
  [game-state]
  (let [player-id (:engine/player-id game-state)
        st (world-store game-state)
        player (store/entity st player-id)
        level-id (:engine/active-level game-state)
        level-ent (store/entity st (level-entity-id level-id))]
    {:turn (:engine/turn game-state)
     :tx (:engine/tx game-state)
     :tick (:engine/tick game-state)
     :level level-id
     :depth (or (:level/depth level-ent) 1)
     :status (:engine/status game-state)
     :seed (get-in game-state [:engine/rng :current-seed])
     :player (perception/project-entity player player)
     :inventory (perception/perceived-inventory st player)
     :map (actor-view game-state player-id)
     :events (:engine/events game-state)}))

(defn run-loop
  "Runs the game loop using the supplied InputPort and OutputPort.
  Optionally accepts :state-atom so an external dev server can inspect or mutate state."
  [initial-state {:keys [input-port output-port max-turns state-atom]}]
  (when state-atom
    (reset! state-atom initial-state))
  (let [get-state (if state-atom
                    (fn [] @state-atom)
                    (constantly initial-state))]
    (when output-port
      (ports/render! output-port (view-model (get-state))))
    (loop [state (get-state)
           steps 0]
      (if (or (not= :running (:engine/status state))
              (and max-turns (>= steps max-turns)))
        state
        (if-let [command (ports/next-command input-port state)]
          (let [next-state (if state-atom
                             (swap! state-atom step-turn command)
                             (step-turn state command))]
            (when output-port
              (ports/render! output-port (view-model next-state)))
            (recur next-state (inc steps)))
          (if state-atom @state-atom state))))))

(defn export-replay
  "Exports a lossless replay representation of a game (seed + player commands + verification metadata)."
  [game-state]
  {:seed (:engine/initial-seed game-state)
   :game-version (:engine/version game-state)
   :content-hash (:engine/content-hash game-state)
   :level-config (:engine/level-config game-state)
   :commands (:engine/command-log game-state)
   :turn (:engine/turn game-state)
   :tx (:engine/tx game-state)
   :dev-tainted? (boolean (:engine/dev-tainted? game-state))
   :final-seed (get-in game-state [:engine/rng :current-seed])})

(defn replay-game
  "Reconstructs a game state deterministically from lossless replay data."
  [{:keys [seed game-version level-config commands]} {:keys [content content-port backend]}]
  (let [initial (new-game {:seed seed
                           :game-version (or game-version engine-version)
                           :level-config level-config
                           :content content
                           :content-port content-port
                           :backend backend})]
    (reduce step-turn initial commands)))

(defn verify-replay
  "Replays a saved game and validates that the reconstructed state matches :final-seed, :turn, and :tx."
  [replay-data opts]
  (let [replayed (replay-game replay-data opts)
        actual-seed (get-in replayed [:engine/rng :current-seed])
        actual-turn (:engine/turn replayed)
        actual-tx (:engine/tx replayed)
        dev-tainted? (boolean (:dev-tainted? replay-data))
        valid? (and (= (:final-seed replay-data) actual-seed)
                    (= (:turn replay-data) actual-turn)
                    (= (:tx replay-data) actual-tx)
                    (= (:content-hash replay-data) (:engine/content-hash replayed)))]
    {:valid? valid?
     :dev-tainted? dev-tainted?
     :legitimate? (and valid? (not dev-tainted?))
     :expected-seed (:final-seed replay-data)
     :actual-seed actual-seed
     :expected-turn (:turn replay-data)
     :actual-turn actual-turn
     :expected-tx (:tx replay-data)
     :actual-tx actual-tx
     :game-state replayed}))

(defn rewind-to-turn
  "Time-travel: rewinds ONLY the :world logical store back to target-turn (preserving
  the isolated :prefs store), restoring the Merkle RNG seed for that point in time."
  [game-state target-turn]
  (let [current-turn (:engine/turn game-state)]
    (when-not (and (integer? target-turn) (<= 0 target-turn current-turn))
      (throw (ex-info "target-turn must be between 0 and current turn"
                      {:target-turn target-turn :current-turn current-turn})))
    (let [target-tx (get-in game-state [:engine/tx-at-turn target-turn])
          past-world (store/as-of (world-store game-state) target-tx)
          past-tick (or (:world/tick (store/entity past-world :fairground/clock)) 0)
          past-seed (get-in game-state [:engine/seed-history target-tx])
          past-rng (assoc (:engine/rng game-state)
                          :current-seed past-seed
                          :draws 0)
          past-history (into {} (filter (fn [[t _]] (<= t target-tx))
                                        (:engine/seed-history game-state)))
          past-tx-map (into {} (filter (fn [[turn _]] (<= turn target-turn))
                                       (:engine/tx-at-turn game-state)))
          next-backend (store/put-store (:engine/backend game-state)
                                        (:engine/world-store-id game-state)
                                        past-world)
          past-player (first (ecs/find-entities past-world :fairground/player?))
          past-player-id (or (:fairground/id past-player) (:engine/player-id game-state))
          past-level-id (or (:fairground/level past-player) (:engine/active-level game-state))]
      (assoc game-state
             :engine/backend next-backend
             :engine/rng past-rng
             :engine/seed-history past-history
             :engine/tx-at-turn past-tx-map
             :engine/tx target-tx
             :engine/turn target-turn
             :engine/tick past-tick
             :engine/status :running
             :engine/player-id past-player-id
             :engine/active-level past-level-id
             :engine/command-log (subvec (:engine/command-log game-state) 0 target-turn)
             :engine/events [{:event/type :rewound :event/turn target-turn :event/tx target-tx}]))))
