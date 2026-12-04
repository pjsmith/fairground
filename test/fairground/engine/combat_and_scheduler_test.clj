(ns fairground.engine.combat-and-scheduler-test
  (:require [clojure.test :refer [deftest is testing]]
            [fairground.engine.core :as engine]
            [fairground.engine.events :as events]
            [fairground.engine.map :as fg-map]
            [fairground.engine.ports :as ports]
            [fairground.engine.rng :as rng]
            [fairground.engine.store :as store]))

(defn- open-arena-game
  "Creates a deterministic open-room game with explicit player and NPC placements
  so combat and scheduler workflows can be tested without random spawn variance."
  [{:keys [seed player-overrides npcs]}]
  (let [g0 (engine/new-game {:seed (or seed "arena-seed")
                             :content {}
                             :level-config {:level-id :arena
                                            :width 10
                                            :height 10
                                            :max-rooms 1}})
        st0 (engine/world-store g0)
        player-id (:engine/player-id g0)
        arena-map (fg-map/make-filled-map {:level-id :arena
                                           :width 10
                                           :height 10
                                           :default-tile fg-map/floor-tile})
        player-tx (into [[:add player-id :fairground/pos [2 2]]]
                        (map (fn [[k v]] [:add player-id k v]))
                        (merge {:fairground/hp 20
                                :fairground/max-hp 20
                                :fairground/attack 5
                                :fairground/speed 100
                                :fairground/energy 1000}
                               player-overrides))
        npc-tx (mapcat (fn [npc]
                         (let [full (merge {:fairground/kind :npc
                                            :fairground/level :arena
                                            :fairground/hp 6
                                            :fairground/max-hp 6
                                            :fairground/attack 2
                                            :fairground/speed 100
                                            :fairground/energy 999
                                            :fairground/vision-radius 6
                                            :fairground/actor? true
                                            :fairground/player? false
                                            :fairground/alive? true
                                            :fairground/blocks? true
                                            :fairground/memory {}}
                                           npc)]
                           (map (fn [[k v]] [:add (:fairground/id full) k v]) full)))
                       npcs)
        st1 (store/transact st0 0 (concat [[:add [:fairground/level-entity :arena]
                                            :fairground/level-map arena-map]]
                                          player-tx
                                          npc-tx))
        next-rng (rng/advance-seed (:engine/rng g0) st1 0)]
    (-> g0
        (assoc :engine/backend (store/put-store (:engine/backend g0)
                                                (:engine/world-store-id g0)
                                                st1)
               :engine/rng next-rng
               :engine/seed-history {0 (:current-seed next-rng)}))))

(deftest player-kills-npc-and-walks-onto-tile-test
  (testing "Bumping into an adjacent weak NPC kills it, unblocks the tile, and stops it from acting"
    (let [npc-id :weak-rat
          g0 (open-arena-game {:seed "kill-npc"
                               :player-overrides {:fairground/attack 10}
                               :npcs [{:fairground/id npc-id
                                       :fairground/name "Weak Rat"
                                       :fairground/pos [3 2]
                                       :fairground/hp 5
                                       :fairground/max-hp 5}]})
          ;; Turn 1: bump east -> attack kills rat
          g1 (engine/step-turn g0 {:command/type :move :command/dir :east})
          rat1 (store/entity (engine/world-store g1) npc-id)
          ;; Turn 2: move east again -> tile is now unblocked, player steps onto [3 2]
          g2 (engine/step-turn g1 {:command/type :move :command/dir :east})
          player2 (store/entity (engine/world-store g2) (:engine/player-id g2))]
      (is (some #(= :death (:event/type %)) (:engine/events g1)))
      (is (false? (:fairground/alive? rat1)))
      (is (false? (:fairground/blocks? rat1)))
      (is (= 0 (:fairground/hp rat1)))
      (is (= [3 2] (:fairground/pos player2)))
      ;; Only 1 tx happened on turn 2 (the player's move), proving dead rat was not scheduled
      (is (= (inc (:engine/tx g1)) (:engine/tx g2))))))

(deftest npc-kills-player-terminates-loop-test
  (testing "When an NPC kills the player, status becomes :lost, run-loop stops, and step-turn becomes a no-op"
    (let [g0 (open-arena-game {:seed "player-dies"
                               :player-overrides {:fairground/hp 3
                                                  :fairground/max-hp 20}
                               :npcs [{:fairground/id :ogre
                                       :fairground/name "Ogre"
                                       :fairground/pos [3 2]
                                       :fairground/hp 30
                                       :fairground/attack 15
                                       :fairground/speed 100}]})
          input-port (ports/queue-input [{:command/type :wait}
                                         {:command/type :wait}
                                         {:command/type :wait}])
          {:keys [frames-atom port]} (ports/recording-output)
          final-state (engine/run-loop g0 {:input-port input-port
                                           :output-port port})
          after-extra (engine/step-turn final-state {:command/type :wait})]
      (is (= :lost (:engine/status final-state)))
      ;; Loop stopped on turn 1 instead of consuming all 3 queued commands
      (is (= 1 (:engine/turn final-state)))
      (is (= 2 (count @frames-atom)))
      (is (= final-state after-extra)))))

(deftest mixed-speed-multi-turn-scheduler-and-subturn-as-of-test
  (testing "Over 10 player turns, speed-200 Quickling acts ~2x, speed-50 Golem acts ~0.5x, and as-of inspects between NPC actions"
    (let [quickling-id :actor-quickling
          golem-id :actor-golem
          g0 (open-arena-game {:seed "mixed-speed"
                               :player-overrides {:fairground/pos [1 1]
                                                  :fairground/speed 100
                                                  :fairground/hp 200
                                                  :fairground/max-hp 200}
                               :npcs [{:fairground/id quickling-id
                                       :fairground/name "Quickling"
                                       :fairground/pos [8 8]
                                       :fairground/speed 200
                                       :fairground/vision-radius 2}
                                      {:fairground/id golem-id
                                       :fairground/name "Stone Golem"
                                       :fairground/pos [8 1]
                                       :fairground/speed 50
                                       :fairground/vision-radius 2}]})
          {:keys [state events-by-turn]}
          (reduce (fn [{:keys [state events-by-turn]} _]
                    (let [next-state (engine/step-turn state {:command/type :wait})]
                      {:state next-state
                       :events-by-turn (conj events-by-turn (:engine/events next-state))}))
                  {:state g0 :events-by-turn []}
                  (range 10))
          all-events (apply concat events-by-turn)
          action-events (filter #(#{:move :wait :blocked :attack} (:event/type %)) all-events)
          counts (frequencies (map :event/actor action-events))
          player-count (get counts (:engine/player-id state) 0)
          quickling-count (get counts quickling-id 0)
          golem-count (get counts golem-id 0)]
      (is (= 10 player-count))
      ;; Speed 200 vs 100 over 100 ticks: 19 or 20 actions depending on tie-break at tick 100
      (is (<= 19 quickling-count 20))
      ;; Speed 50 vs 100 over 100 ticks: 4 or 5 actions depending on tie-break at tick 100
      (is (<= 4 golem-count 5))
      ;; Verify sub-turn as-of: tx jumped by multiple steps during turn 1 (player + quickling actions)
      (let [tx-turn-1 (get-in state [:engine/tx-at-turn 1])
            st (engine/world-store state)]
        (is (> tx-turn-1 1))
        ;; Inspecting tx 1 vs tx 2 shows distinct intermediate temporal states
        (is (= 1 (store/latest-tx (store/as-of st 1))))
        (is (= 2 (store/latest-tx (store/as-of st 2))))))))

(deftest interceptor-chaining-and-short-circuit-test
  (testing "Multiple interceptors compose in order, :cancel-event short-circuits, and unknown ops throw"
    (let [ev {:event/type :before-damage :event/element :fire :event/damage 20}
          chained (events/run-interceptors
                   ev
                   [{:on :before-damage :op :modify-damage :multiplier 0.5}
                    {:on :before-damage :op :modify-damage :delta -3}
                    {:on :before-damage :op :add-note :note "resisted"}])]
      (is (= 7 (:event/damage chained)))
      (is (= ["resisted"] (:event/notes chained))))

    (let [ev {:event/type :before-damage :event/element :fire :event/damage 20}
          cancelled (events/run-interceptors
                     ev
                     [{:on :before-damage :when {:event/element :fire} :op :cancel-event :reason :immune}
                      ;; Would throw if not short-circuited
                      {:on :before-damage :op :non-existent-op}])]
      (is (true? (:event/cancelled? cancelled)))
      (is (= :immune (:event/cancel-reason cancelled))))

    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unknown interceptor op"
                          (events/run-interceptors
                           {:event/type :before-damage :event/damage 10}
                           [{:on :before-damage :op :bogus-op}])))))
