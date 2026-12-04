(ns fairground.engine.core
  "Core Fairground game engine: logical multi-store persistence, variable-speed
  energy/tick scheduler, per-action atomic transactions, hashed-delta Merkle RNG,
  zero-leak perception, off-level catch-up simulation, lossless replay, and time-travel."
  (:require [fairground.engine.command :as cmd]
            [fairground.engine.ecs :as ecs]
            [fairground.engine.events :as events]
            [fairground.engine.map :as fg-map]
            [fairground.engine.perception :as perception]
            [fairground.engine.ports :as ports]
            [fairground.engine.rng :as rng]
            [fairground.engine.scheduler :as sched]
            [fairground.engine.store :as store]))

(def engine-version "0.1.0")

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
        [generated-map meta-info rng1] (fg-map/generate-rooms-dungeon rng0 level-config)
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
        level-ent {:fairground/id (level-entity-id level-id)
                   :fairground/kind :level
                   :fairground/level-id level-id
                   :fairground/level-map generated-map
                   :level/last-active-tick 0}
        clock-ent {:fairground/id :fairground/clock
                   :fairground/kind :clock
                   :world/tick 0}
        initial-tx (concat (ecs/upsert-entity-tx clock-ent)
                           (ecs/upsert-entity-tx level-ent)
                           (ecs/upsert-entity-tx player)
                           (mapcat ecs/upsert-entity-tx npcs))
        world0 (store/transact base-world 0 initial-tx)
        ;; Compute initial player memory and persist at tx 0
        temp-backend (store/put-store phys-backend world-store-id world0)
        temp-state {:engine/backend temp-backend
                    :engine/world-store-id world-store-id}
        initial-view (actor-view temp-state player-id)
        initial-memory (fg-map/update-memory {} initial-view)
        world0-with-mem (store/transact world0 0 [[:add player-id :fairground/memory initial-memory]])
        final-backend (store/put-store phys-backend world-store-id world0-with-mem)
        rng-ready (rng/advance-seed rng3 world0-with-mem 0)]
    {:engine/version game-version
     :engine/initial-seed (str seed)
     :engine/content resolved-content
     :engine/content-hash c-hash
     :engine/level-config level-config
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
     :engine/player-id player-id
     :engine/active-level level-id
     :engine/command-log []
     :engine/tx-at-turn {0 0}
     :engine/events [{:event/type :game-started :event/tx 0}]}))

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
                                  :op-registry (:engine/op-registry game-state)}
                                 (assoc command :command/actor actor-id))
        actor-energy-before (get energy-updates actor-id
                                 (or (:fairground/energy (store/entity st actor-id)) 0))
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
        staged-tx (vec (concat clock-tx energy-tx (:tx-data res)))
        ;; Only recompute player's remembered tiles when the player actually moved
        player-id (:engine/player-id game-state)
        player-moved? (and (= actor-id player-id)
                           (some #(= :move (:event/type %)) (:events res)))
        committed-world
        (if player-moved?
          (let [staged-world (store/transact st next-tx staged-tx)
                player-after (store/entity staged-world player-id)]
            (if (and player-after (:fairground/alive? player-after))
              (let [temp-backend (store/put-store (:engine/backend game-state)
                                                  (:engine/world-store-id game-state)
                                                  staged-world)
                    p-view (actor-view (assoc game-state :engine/backend temp-backend) player-id)
                    new-mem (fg-map/update-memory (:fairground/memory player-after) p-view)]
                (if (not= new-mem (:fairground/memory player-after))
                  (store/transact st next-tx (conj staged-tx [:add player-id :fairground/memory new-mem]))
                  staged-world))
              staged-world))
          (store/transact st next-tx staged-tx))
        next-rng (rng/advance-seed (:rng res) committed-world next-tx)
        next-backend (store/put-store (:engine/backend game-state)
                                      (:engine/world-store-id game-state)
                                      committed-world)
        next-status (or (:status-change res) (:engine/status game-state))]
    (-> game-state
        (assoc :engine/backend next-backend
               :engine/rng next-rng
               :engine/tx next-tx
               :engine/tick new-tick
               :engine/status next-status)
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
          after-npcs (advance-npcs-until-player after-player)
          next-turn (inc (:engine/turn game-state))]
      (-> after-npcs
          (assoc :engine/turn next-turn)
          (update :engine/tx-at-turn assoc next-turn (:engine/tx after-npcs))
          (update :engine/command-log conj (dissoc player-command :command/actor))))))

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
                           [:add player-id :fairground/pos target-pos]]
                          catchup-tx)
          next-tx (inc (:engine/tx game-state))
          committed (store/transact st next-tx tx-data)
          next-rng (rng/advance-seed (:engine/rng game-state) committed next-tx)
          next-backend (store/put-store (:engine/backend game-state)
                                        (:engine/world-store-id game-state)
                                        committed)]
      (-> game-state
          (assoc :engine/backend next-backend
                 :engine/rng next-rng
                 :engine/tx next-tx
                 :engine/active-level target-level-id)
          (update :engine/seed-history assoc next-tx (:current-seed next-rng))
          (update :engine/events conj {:event/type :level-entered
                                       :event/level target-level-id
                                       :event/catchup-ticks elapsed})))))

(defn view-model
  "Builds a strict zero-leak pure-data view model for OutputPort/render!."
  [game-state]
  (let [player-id (:engine/player-id game-state)
        st (world-store game-state)
        player (store/entity st player-id)]
    {:turn (:engine/turn game-state)
     :tx (:engine/tx game-state)
     :tick (:engine/tick game-state)
     :status (:engine/status game-state)
     :seed (get-in game-state [:engine/rng :current-seed])
     :player (perception/project-entity player player)
     :inventory (perception/perceived-inventory st player)
     :map (actor-view game-state player-id)
     :events (:engine/events game-state)}))

(defn run-loop
  "Runs the game loop using the supplied InputPort and OutputPort."
  [initial-state {:keys [input-port output-port max-turns]}]
  (when output-port
    (ports/render! output-port (view-model initial-state)))
  (loop [state initial-state
         steps 0]
    (if (or (not= :running (:engine/status state))
            (and max-turns (>= steps max-turns)))
      state
      (if-let [command (ports/next-command input-port state)]
        (let [next-state (step-turn state command)]
          (when output-port
            (ports/render! output-port (view-model next-state)))
          (recur next-state (inc steps)))
        state))))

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
        valid? (and (= (:final-seed replay-data) actual-seed)
                    (= (:turn replay-data) actual-turn)
                    (= (:tx replay-data) actual-tx)
                    (= (:content-hash replay-data) (:engine/content-hash replayed)))]
    {:valid? valid?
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
                                        past-world)]
      (assoc game-state
             :engine/backend next-backend
             :engine/rng past-rng
             :engine/seed-history past-history
             :engine/tx-at-turn past-tx-map
             :engine/tx target-tx
             :engine/turn target-turn
             :engine/tick past-tick
             :engine/status :running
             :engine/command-log (subvec (:engine/command-log game-state) 0 target-turn)
             :engine/events [{:event/type :rewound :event/turn target-turn :event/tx target-tx}]))))
