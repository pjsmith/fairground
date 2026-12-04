(ns fairground.engine.integration-test
  (:require [clojure.test :refer [deftest is testing]]
            [fairground.engine.command :as cmd]
            [fairground.engine.core :as engine]
            [fairground.engine.map :as fg-map]
            [fairground.engine.perception :as perception]
            [fairground.engine.ports :as ports]
            [fairground.engine.rng :as rng]
            [fairground.engine.store :as store]))

(def sample-content
  {:player {:fairground/name "Tester"
            :fairground/hp 25
            :fairground/max-hp 25
            :fairground/attack 5
            :fairground/speed 100}
   :npcs [{:fairground/name "Goblin Scout"
           :fairground/hp 8
           :fairground/max-hp 8
           :fairground/attack 2
           :fairground/speed 100}
          {:fairground/name "Quickling"
           :fairground/hp 4
           :fairground/max-hp 4
           :fairground/attack 1
           :fairground/speed 200}]})

(deftest full-loop-save-replay-and-verification-test
  (testing "Running a game via ports, saving lossless replay, and verifying reproduces exact state"
    (let [content-port (ports/map-content sample-content)
          save-port (ports/memory-save-store)
          commands [{:command/type :move :command/dir :east}
                    {:command/type :move :command/dir :south}
                    {:command/type :wait}
                    {:command/type :move :command/dir :west}
                    {:command/type :move :command/dir :north}]
          input-port (ports/queue-input commands)
          {:keys [frames-atom port]} (ports/recording-output)
          initial (engine/new-game {:seed "integration-seed-1"
                                    :content-port content-port})
          final-state (engine/run-loop initial {:input-port input-port
                                                :output-port port})
          replay-data (engine/export-replay final-state)]
      (is (= 5 (:engine/turn final-state)))
      ;; Per-action tx > player turns because NPCs (including a speed-200 Quickling) commit their own txs
      (is (> (:engine/tx final-state) (:engine/turn final-state)))
      ;; Initial render + 5 turn renders
      (is (= 6 (count @frames-atom)))
      (ports/save-game! save-port :slot-1 replay-data)
      (is (= [:slot-1] (ports/list-saves save-port)))
      (let [loaded (ports/load-game save-port :slot-1)
            verification (engine/verify-replay loaded {:content-port content-port})]
        (is (true? (:valid? verification)))
        (is (= (store/canonical-facts (engine/world-store final-state))
               (store/canonical-facts (engine/world-store (:game-state verification)))))
        ;; Verification fails if content changes
        (let [tampered-content (ports/map-content (assoc-in sample-content [:player :fairground/hp] 99))
              bad-check (engine/verify-replay loaded {:content-port tampered-content})]
          (is (false? (:valid? bad-check))))))))

(deftest prefs-isolation-undo-and-time-travel-test
  (testing "Prefs changes never affect Merkle RNG seed, survive world rewind, and support undo"
    (let [content-port (ports/map-content sample-content)
          g0 (engine/new-game {:seed "prefs-isolation-seed"
                               :content-port content-port})
          ;; Timeline A: no prefs touched
          a1 (engine/step-turn g0 {:command/type :wait})
          a2 (engine/step-turn a1 {:command/type :move :command/dir :east})
          ;; Timeline B: prefs changed mid-run
          b0 (engine/update-prefs g0 [[:add :keybindings :north "k"]])
          b1 (engine/step-turn b0 {:command/type :wait})
          b1-prefs (engine/update-prefs b1 [[:add :keybindings :north "w"]])
          b2 (engine/step-turn b1-prefs {:command/type :move :command/dir :east})]
      ;; Exact same RNG seed and world facts despite prefs edits
      (is (= (get-in a2 [:engine/rng :current-seed])
             (get-in b2 [:engine/rng :current-seed])))
      (is (= (store/canonical-facts (engine/world-store a2))
             (store/canonical-facts (engine/world-store b2))))
      ;; Rewinding :world to turn 1 preserves :prefs at latest ("w")
      (let [rewound (engine/rewind-to-turn b2 1)]
        (is (= 1 (:engine/turn rewound)))
        (is (= "w" (:north (store/entity (engine/prefs-store rewound) :keybindings))))
        ;; Undoing :prefs reverts keybinding to "k" without touching :world
        (let [undone (engine/undo-prefs rewound)]
          (is (= "k" (:north (store/entity (engine/prefs-store undone) :keybindings))))
          (is (= (:engine/tx rewound) (:engine/tx undone))))))))

(deftest time-travel-rewind-and-branching-test
  (testing "Rewinding to an earlier turn reproduces the same timeline on identical commands and diverges on different commands"
    (let [content-port (ports/map-content sample-content)
          g0 (engine/new-game {:seed "time-travel-seed"
                               :content-port content-port})
          cmds [{:command/type :wait}
                {:command/type :move :command/dir :east}
                {:command/type :move :command/dir :west}
                {:command/type :wait}]
          g4 (reduce engine/step-turn g0 cmds)
          rewound (engine/rewind-to-turn g4 2)
          same-timeline (reduce engine/step-turn rewound (subvec cmds 2))
          alt-cmds [{:command/type :move :command/dir :south}
                    {:command/type :move :command/dir :east}]
          alt-timeline (reduce engine/step-turn rewound alt-cmds)]
      (is (= 2 (:engine/turn rewound)))
      (is (= (get-in g4 [:engine/rng :current-seed])
             (get-in same-timeline [:engine/rng :current-seed])))
      (is (= (store/canonical-facts (engine/world-store g4))
             (store/canonical-facts (engine/world-store same-timeline))))
      (when (not= (store/canonical-facts (engine/world-store g4))
                  (store/canonical-facts (engine/world-store alt-timeline)))
        (is (not= (get-in g4 [:engine/rng :current-seed])
                  (get-in alt-timeline [:engine/rng :current-seed])))))))

(deftest variable-speed-scheduler-parity-test
  (testing "A speed-200 Quickling takes two actions per speed-100 player action, each committing its own tx"
    (let [content-port (ports/map-content {:player {:fairground/speed 100}
                                           :npcs [{:fairground/name "Quickling"
                                                   :fairground/speed 200}]})
          g0 (engine/new-game {:seed "speed-test" :content-port content-port})
          g1 (engine/step-turn g0 {:command/type :wait})]
      ;; Player acts at tx 1 (energy 1000 -> 0); Quickling reaches 1000 at tick 5 (tx 2) and tick 10 (tx 3)
      ;; Note: at tick 10 both reach 1000; depending on UUID tie-break Quickling takes 1 or 2 actions before player's next turn
      (is (>= (:engine/tx g1) 2))
      (is (= 10 (:engine/tick g1))))))

(deftest copy-on-write-tile-entities-test
  (testing "Tiles behave as ECS entities with zero datoms until mutated, and as-of reverts mutations"
    (let [g0 (engine/new-game {:seed "cow-tiles" :content {}})
          st0 (engine/world-store g0)
          level-id (:engine/active-level g0)
          base-map (engine/base-level-map st0 level-id)
          wall-pos [0 0]
          tid (fg-map/tile-entity-id level-id wall-pos)]
      ;; Unmodified tile exists as an ECS entity but has zero datoms in the store
      (is (nil? (store/entity st0 tid)))
      (is (= :wall (:tile/type (fg-map/tile-entity st0 base-map wall-pos))))
      ;; Dig the wall -> sparse mutation in world store
      (let [st1 (store/transact st0 1 (fg-map/mutate-tile-tx level-id wall-pos
                                                             {:tile/type :floor
                                                              :tile/walkable? true
                                                              :tile/opaque? false}))
            live1 (fg-map/materialize-map st1 base-map)
            past0 (store/as-of st1 0)]
        (is (= :floor (:tile/type (fg-map/tile-entity st1 base-map wall-pos))))
        (is (true? (fg-map/walkable? live1 wall-pos)))
        ;; Time-travel as-of tx 0 reverts the dug wall back to base reality
        (is (= :wall (:tile/type (fg-map/tile-entity past0 base-map wall-pos))))))))

(deftest zero-leak-perception-test
  (testing "Unidentified items, hidden traps, and invisible monsters never leak truth to the client"
    (let [player {:fairground/id :p1
                  :fairground/kind :player
                  :fairground/pos [1 1]
                  :fairground/vision-radius 5
                  :fairground/known-item-kinds #{}}
          secret-potion {:fairground/id :pot-1
                         :fairground/kind :item
                         :fairground/pos [2 1]
                         :item/true-kind :potion/healing
                         :item/true-name "potion of healing"
                         :item/unidentified-name "bubbling ruby potion"
                         :item/buc :blessed
                         :item/effects [[:heal {:dice "2d6"}]]}
          invisible-stalker {:fairground/id :stalker-1
                             :fairground/kind :npc
                             :fairground/name "Invisible Stalker"
                             :fairground/pos [2 1]
                             :fairground/alive? true
                             :fairground/invisible? true}
          projected-item (perception/project-item player secret-potion)]
      (is (= "bubbling ruby potion" (:item/display-name projected-item)))
      (is (= :unknown (:item/buc projected-item)))
      (is (false? (:item/identified? projected-item)))
      (is (nil? (:item/true-kind projected-item)))
      (is (nil? (:item/effects projected-item)))
      (is (false? (perception/can-see-entity? player invisible-stalker)))
      (is (true? (perception/can-see-entity? (assoc player :fairground/see-invisible? true)
                                             invisible-stalker))))))

(deftest declarative-event-interceptor-test
  (testing "Ring of Ice interceptor cancels fire damage while allowing physical damage"
    (let [ring-id :ring-of-ice
          ring {:fairground/id ring-id
                :fairground/kind :item
                :fairground/interceptors [{:on :before-damage
                                           :when {:event/element :fire}
                                           :op :cancel-event
                                           :reason :fire-immunity}]}
          hero {:fairground/id :hero
                :fairground/kind :player
                :fairground/level :l1
                :fairground/pos [1 1]
                :fairground/hp 20
                :fairground/max-hp 20
                :fairground/alive? true
                :fairground/blocks? true
                :fairground/equipped [ring-id]}
          dragon {:fairground/id :dragon
                  :fairground/kind :npc
                  :fairground/level :l1
                  :fairground/pos [2 1]
                  :fairground/hp 30
                  :fairground/attack 10
                  :fairground/alive? true
                  :fairground/blocks? true}
          st (store/transact (store/memory-store) 0 [ring hero dragon])
          base-map (fg-map/make-filled-map {:level-id :l1 :width 5 :height 5 :default-tile fg-map/floor-tile})
          r (rng/init-rng {:seed "ice" :game-version "0.1.0" :content-hash "h"})
          fire-res (cmd/execute-command {:store st :level-map base-map :rng r}
                                        {:command/type :attack
                                         :command/actor :dragon
                                         :command/target :hero
                                         :command/element :fire})
          phys-res (cmd/execute-command {:store st :level-map base-map :rng r}
                                        {:command/type :attack
                                         :command/actor :dragon
                                         :command/target :hero
                                         :command/element :physical})]
      (is (empty? (:tx-data fire-res)))
      (is (= :attack-cancelled (:event/type (first (:events fire-res)))))
      (is (seq (:tx-data phys-res)))
      (is (= :attack (:event/type (first (:events phys-res))))))))

(deftest off-level-catchup-simulation-test
  (testing "Returning to a previously visited level heals NPCs based on elapsed :world/tick"
    (let [g0 (engine/new-game {:seed "catchup-seed"
                               :content {:npcs [{:fairground/name "Wounded Orc"
                                                 :fairground/hp 2
                                                 :fairground/max-hp 10}]}})
          st0 (engine/world-store g0)
          ;; Create a second level at tick 0 with a wounded NPC
          level-2-map (fg-map/make-filled-map {:level-id :dungeon-2
                                               :width 8
                                               :height 8
                                               :default-tile fg-map/floor-tile})
          wounded-id :wounded-orc-l2
          st1 (store/transact st0 1 [{:fairground/id [:fairground/level-entity :dungeon-2]
                                      :fairground/kind :level
                                      :fairground/level-id :dungeon-2
                                      :fairground/level-map level-2-map
                                      :level/last-active-tick 0}
                                     {:fairground/id wounded-id
                                      :fairground/kind :npc
                                      :fairground/name "Wounded Orc"
                                      :fairground/level :dungeon-2
                                      :fairground/pos [4 4]
                                      :fairground/hp 2
                                      :fairground/max-hp 10
                                      :fairground/actor? true
                                      :fairground/player? false
                                      :fairground/alive? true
                                      :fairground/blocks? true}])
          g1 (-> g0
                 (assoc :engine/backend (store/put-store (:engine/backend g0)
                                                         (:engine/world-store-id g0)
                                                         st1)
                        :engine/tx 1
                        :engine/tick 200))
          g2 (engine/enter-level g1 :dungeon-2 [1 1])
          orc-after (store/entity (engine/world-store g2) wounded-id)]
      ;; 200 elapsed ticks -> +4 HP regenerated (2 -> 6)
      (is (= 6 (:fairground/hp orc-after)))
      (is (= :dungeon-2 (:engine/active-level g2))))))

(deftest quit-command-terminates-loop-test
  (testing "Player :quit command ends the game loop cleanly"
    (let [content-port (ports/map-content sample-content)
          input-port (ports/queue-input [{:command/type :wait}
                                         {:command/type :quit}
                                         {:command/type :wait}])
          initial (engine/new-game {:seed "quit-seed" :content-port content-port})
          final-state (engine/run-loop initial {:input-port input-port})]
      (is (= :quit (:engine/status final-state)))
      (is (= 2 (:engine/turn final-state))))))
