(ns fairground.engine.core
  "Core Fairground game engine: initialization, turn loop, map compositing views,
  lossless replay, verification, and temporal rewind."
  (:require [fairground.engine.command :as cmd]
            [fairground.engine.ecs :as ecs]
            [fairground.engine.map :as fg-map]
            [fairground.engine.ports :as ports]
            [fairground.engine.rng :as rng]
            [fairground.engine.store :as store]))

(def engine-version "0.1.0")

(defn- level-entity-id
  [level-id]
  [:fairground/level-entity level-id])

(defn level-map
  "Retrieves the base reality map for level-id from the store."
  [st level-id]
  (:fairground/level-map (store/entity st (level-entity-id level-id))))

(defn- active-level-entities
  [st level-id]
  (ecs/find-entities st (fn [ent]
                          (and (= (:fairground/level ent) level-id)
                               (some? (:fairground/pos ent))
                               (:fairground/alive? ent)))))

(defn actor-view
  "Produces the composited map as perceived by actor-id.
  Starts with base reality and stacks visibility, memory, entity overlay,
  and any extra transforms."
  ([game-state actor-id]
   (actor-view game-state actor-id []))
  ([game-state actor-id extra-transforms]
   (let [st (:engine/store game-state)
         actor (store/entity st actor-id)
         level-id (:fairground/level actor)
         base-map (level-map st level-id)
         pos (:fairground/pos actor)
         radius (or (:fairground/vision-radius actor) 6)
         memory (or (:fairground/memory actor) {})
         ents (active-level-entities st level-id)
         transforms (concat [(fg-map/visibility-transform pos radius)
                             (fg-map/memory-transform memory)
                             (fg-map/entity-overlay-transform ents)]
                            extra-transforms)]
     (fg-map/compose-map base-map transforms))))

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
                          :fairground/vision-radius 5
                          :fairground/actor? true
                          :fairground/player? false
                          :fairground/alive? true
                          :fairground/blocks? true
                          :fairground/memory {}}
                         npc-def)]
          (recur (rest remaining) next-avail (conj npcs npc) r2))))))

(defn new-game
  "Initializes a new Fairground game state from seed, content, and optional config."
  [{:keys [seed content content-port store game-version level-config]
    :or {game-version engine-version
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
        base-store (or store (store/memory-store))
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
                       :fairground/vision-radius 6
                       :fairground/actor? true
                       :fairground/player? true
                       :fairground/alive? true
                       :fairground/blocks? true
                       :fairground/inventory []
                       :fairground/memory {}}
                      (:player resolved-content))
        [npcs rng3] (spawn-npcs rng2 resolved-content level-id generated-map #{player-pos})
        level-ent {:fairground/id (level-entity-id level-id)
                   :fairground/kind :level
                   :fairground/level-id level-id
                   :fairground/level-map generated-map}
        initial-tx (concat (ecs/upsert-entity-tx level-ent)
                           (ecs/upsert-entity-tx player)
                           (mapcat ecs/upsert-entity-tx npcs))
        store0 (store/transact base-store 0 initial-tx)
        ;; Compute initial player memory and persist at turn 0
        temp-state {:engine/store store0}
        initial-view (actor-view temp-state player-id)
        initial-memory (fg-map/update-memory {} initial-view)
        store0-with-mem (store/transact store0 0 [[:add player-id :fairground/memory initial-memory]])
        rng-ready (rng/advance-seed rng3 store0-with-mem)]
    {:engine/version game-version
     :engine/initial-seed (str seed)
     :engine/content resolved-content
     :engine/content-hash c-hash
     :engine/level-config level-config
     :engine/store store0-with-mem
     :engine/rng rng-ready
     :engine/seed-history {0 (:current-seed rng-ready)}
     :engine/turn 0
     :engine/status :running
     :engine/player-id player-id
     :engine/active-level level-id
     :engine/command-log []
     :engine/events [{:event/type :game-started :event/turn 0}]}))

(defn step-turn
  "Executes one complete turn:
  1. Verifies version & content-hash consistency and seeds the turn RNG.
  2. Resolves the player's command.
  3. Resolves each living NPC's command through the same command pipeline.
  4. Commits all turn facts atomically at tx = next-turn.
  5. Advances the Merkle RNG seed by hashing the committed store + previous seed."
  [game-state player-command]
  (if (not= :running (:engine/status game-state))
    game-state
    (let [next-turn (inc (:engine/turn game-state))
          base-store (:engine/store game-state)
          player-id (:engine/player-id game-state)
          level-id (:engine/active-level game-state)
          base-map (level-map base-store level-id)
          turn-rng (rng/begin-turn (:engine/rng game-state)
                                   {:game-version (:engine/version game-state)
                                    :content-hash (:engine/content-hash game-state)})
          normalized-cmd (assoc player-command :command/actor player-id)
          ;; 1. Player command
          p-res (cmd/execute-command {:store base-store
                                      :level-map base-map
                                      :rng turn-rng}
                                     normalized-cmd)
          working-store-1 (if (seq (:tx-data p-res))
                            (store/transact base-store next-turn (:tx-data p-res))
                            base-store)
          status-after-player (or (:status-change p-res) :running)
          ;; 2. NPC commands (same pipeline, using composited actor perception)
          npc-ids (if (= status-after-player :running)
                    (->> (ecs/find-entities working-store-1
                                            (fn [ent]
                                              (and (:fairground/actor? ent)
                                                   (not (:fairground/player? ent))
                                                   (:fairground/alive? ent)
                                                   (= (:fairground/level ent) level-id))))
                         (mapv :fairground/id))
                    [])
          {:keys [working-store tx-acc rng-acc events-acc status]}
          (reduce
           (fn [{:keys [working-store tx-acc rng-acc events-acc status] :as acc} npc-id]
             (if (not= status :running)
               acc
               (let [npc (store/entity working-store npc-id)]
                 (if (and npc (:fairground/alive? npc))
                   (let [perceived (actor-view (assoc game-state :engine/store working-store) npc-id)
                         [npc-cmd rng1] (cmd/decide-npc-command perceived npc rng-acc)
                         res (cmd/execute-command {:store working-store
                                                   :level-map base-map
                                                   :rng rng1}
                                                  npc-cmd)
                         next-working (if (seq (:tx-data res))
                                        (store/transact working-store next-turn (:tx-data res))
                                        working-store)]
                     {:working-store next-working
                      :tx-acc (into tx-acc (:tx-data res))
                      :rng-acc (:rng res)
                      :events-acc (into events-acc (:events res))
                      :status (or (:status-change res) status)})
                   acc))))
           {:working-store working-store-1
            :tx-acc (vec (:tx-data p-res))
            :rng-acc (:rng p-res)
            :events-acc (vec (:events p-res))
            :status status-after-player}
           npc-ids)
          ;; 3. Update player's remembered map tiles
          player-after (store/entity working-store player-id)
          mem-tx (if (and player-after (:fairground/alive? player-after))
                   (let [p-view (actor-view (assoc game-state :engine/store working-store) player-id)
                         new-mem (fg-map/update-memory (:fairground/memory player-after) p-view)]
                     (if (not= new-mem (:fairground/memory player-after))
                       [[:add player-id :fairground/memory new-mem]]
                       []))
                   [])
          all-tx (into tx-acc mem-tx)
          ;; 4. Single atomic commit for the entire turn
          committed-store (store/transact base-store next-turn all-tx)
          ;; 5. Merkle RNG seed advancement
          next-rng (rng/advance-seed rng-acc committed-store)]
      (-> game-state
          (assoc :engine/store committed-store
                 :engine/rng next-rng
                 :engine/turn next-turn
                 :engine/status status
                 :engine/events events-acc)
          (update :engine/seed-history assoc next-turn (:current-seed next-rng))
          (update :engine/command-log conj (dissoc player-command :command/actor))))))

(defn view-model
  "Builds a pure-data view model for OutputPort/render!."
  [game-state]
  (let [player-id (:engine/player-id game-state)
        st (:engine/store game-state)]
    {:turn (:engine/turn game-state)
     :status (:engine/status game-state)
     :seed (get-in game-state [:engine/rng :current-seed])
     :player (store/entity st player-id)
     :map (actor-view game-state player-id)
     :events (:engine/events game-state)}))

(defn run-loop
  "Runs the turn-based game loop using the supplied InputPort and OutputPort."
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
  "Exports a lossless replay representation of a game (seed + commands + verification metadata)."
  [game-state]
  {:seed (:engine/initial-seed game-state)
   :game-version (:engine/version game-state)
   :content-hash (:engine/content-hash game-state)
   :level-config (:engine/level-config game-state)
   :commands (:engine/command-log game-state)
   :turn (:engine/turn game-state)
   :final-seed (get-in game-state [:engine/rng :current-seed])})

(defn replay-game
  "Reconstructs a game state deterministically from lossless replay data."
  [{:keys [seed game-version level-config commands]} {:keys [content content-port store]}]
  (let [initial (new-game {:seed seed
                           :game-version (or game-version engine-version)
                           :level-config level-config
                           :content content
                           :content-port content-port
                           :store store})]
    (reduce step-turn initial commands)))

(defn verify-replay
  "Replays a saved game and validates that the reconstructed state matches :final-seed and :turn."
  [replay-data opts]
  (let [replayed (replay-game replay-data opts)
        actual-seed (get-in replayed [:engine/rng :current-seed])
        actual-turn (:engine/turn replayed)
        valid? (and (= (:final-seed replay-data) actual-seed)
                    (= (:turn replay-data) actual-turn)
                    (= (:content-hash replay-data) (:engine/content-hash replayed)))]
    {:valid? valid?
     :expected-seed (:final-seed replay-data)
     :actual-seed actual-seed
     :expected-turn (:turn replay-data)
     :actual-turn actual-turn
     :game-state replayed}))

(defn rewind-to-turn
  "Time-travel: rewinds game-state back to target-turn using the temporal triple store's
  as-of view and the recorded seed history, allowing branching into an alternate timeline."
  [game-state target-turn]
  (let [current-turn (:engine/turn game-state)]
    (when-not (and (integer? target-turn) (<= 0 target-turn current-turn))
      (throw (ex-info "target-turn must be between 0 and current turn"
                      {:target-turn target-turn :current-turn current-turn})))
    (let [past-store (store/as-of (:engine/store game-state) target-turn)
          past-seed (get-in game-state [:engine/seed-history target-turn])
          past-rng (assoc (:engine/rng game-state)
                          :current-seed past-seed
                          :draws 0)
          past-history (into {} (filter (fn [[t _]] (<= t target-turn))
                                        (:engine/seed-history game-state)))]
      (assoc game-state
             :engine/store past-store
             :engine/rng past-rng
             :engine/seed-history past-history
             :engine/turn target-turn
             :engine/status :running
             :engine/command-log (subvec (:engine/command-log game-state) 0 target-turn)
             :engine/events [{:event/type :rewound :event/turn target-turn}]))))
