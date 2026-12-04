(ns fairground.engine.mechanics-test
  "Content-agnostic tests for generic engine mechanics:
  - Timed status effects, expiry, and perception compositing distortion
  - Directional charged items, :destroy-beam copy-on-write terrain mutation, and rewind
  - :equip/:unequip and :before-death :save-life interceptor lifecycle"
  (:require [clojure.test :refer [deftest is testing]]
            [fairground.engine.core :as engine]
            [fairground.engine.map :as fg-map]
            [fairground.engine.store :as store]))

(defn- synthetic-room-game
  [{:keys [seed map-fn player-pos player-overrides extra-tx]}]
  (let [g0 (engine/new-game {:seed (or seed "mechanics-test")
                             :content {}
                             :level-config {:level-id :test-room
                                            :width 12
                                            :height 7
                                            :max-rooms 1}})
        st0 (engine/world-store g0)
        player-id (:engine/player-id g0)
        base (fg-map/make-filled-map {:level-id :test-room
                                      :width 12
                                      :height 7
                                      :default-tile fg-map/floor-tile})
        built-map (if map-fn (map-fn base) base)
        player-tx (into [[:add player-id :fairground/pos (or player-pos [2 3])]
                         [:add player-id :fairground/vision-radius 8]]
                        (map (fn [[k v]] [:add player-id k v]))
                        player-overrides)
        st1 (store/transact st0 0 (concat [[:add [:fairground/level-entity :test-room]
                                            :fairground/level-map built-map]]
                                          player-tx
                                          extra-tx))]
    (assoc g0 :engine/backend (store/put-store (:engine/backend g0)
                                               (:engine/world-store-id g0)
                                               st1))))

(deftest timed-hallucination-status-and-expiry-test
  (testing ":apply-status :hallucinating distorts perceived map/entities and expires on :world/tick"
    (let [fixture-item {:fairground/id :test-status-item
                        :fairground/kind :item
                        :item/true-kind :test/status-vial
                        :item/true-name "status vial"
                        :item/unidentified-name "strange vial"
                        :item/effects [[:apply-status {:status :hallucinating :duration 30}]]}
          npc {:fairground/id :test-npc
               :fairground/kind :npc
               :fairground/name "Test Creature"
               :fairground/level :test-room
               :fairground/pos [4 3]
               :fairground/hp 20
               :fairground/max-hp 20
               :fairground/attack 1
               :fairground/speed 100
               :fairground/energy 0
               :fairground/actor? true
               :fairground/player? false
               :fairground/alive? true
               :fairground/blocks? true}
          g0 (synthetic-room-game {:seed "status-mech"
                                   :player-overrides {:fairground/inventory [:test-status-item]
                                                      :fairground/hp 100
                                                      :fairground/max-hp 100}
                                   :extra-tx [fixture-item npc]})
          g1 (engine/step-turn g0 {:command/type :use :command/item-id :test-status-item})
          vm1 (engine/view-model g1)
          npc-pos (:fairground/pos (store/entity (engine/world-store g1) :test-npc))
          perceived-npc (first (filter #(= :test-npc (:fairground/id %))
                                       (:tile/entities (fg-map/tile-at (:map vm1) npc-pos))))]
      (is (true? (:tile/hallucinated? (fg-map/tile-at (:map vm1) [2 3]))))
      (is (not= "Test Creature" (:fairground/name perceived-npc)))
      (is (= "Test Creature" (:fairground/name (store/entity (engine/world-store g1) :test-npc))))
      (let [g-later (reduce (fn [s _] (engine/step-turn s {:command/type :wait})) g1 (range 5))
            vm-later (engine/view-model g-later)]
        (is (empty? (get-in vm-later [:player :fairground/statuses])))
        (is (nil? (:tile/hallucinated? (fg-map/tile-at (:map vm-later) [2 3]))))))))

(deftest directional-charged-destroy-beam-and-rewind-test
  (testing "Directional charged :destroy-beam hides charges until identified, mutates walls via CoW, respects borders, and rewinds"
    (let [beam-tool {:fairground/id :test-beam
                     :fairground/kind :item
                     :item/true-kind :test/beam-rod
                     :item/true-name "beam rod"
                     :item/unidentified-name "metal rod"
                     :item/needs-dir? true
                     :item/charges 2
                     :item/effects [[:destroy-beam {:range 8 :damage 15}]]}
          target {:fairground/id :test-target
                  :fairground/kind :npc
                  :fairground/name "Target"
                  :fairground/level :test-room
                  :fairground/pos [6 3]
                  :fairground/hp 10
                  :fairground/max-hp 10
                  :fairground/attack 1
                  :fairground/speed 100
                  :fairground/energy 0
                  :fairground/actor? true
                  :fairground/player? false
                  :fairground/alive? true
                  :fairground/blocks? true}
          g0 (synthetic-room-game {:seed "beam-mech"
                                   :map-fn (fn [m]
                                             (-> m
                                                 (assoc-in [:level/tiles [3 3]] fg-map/wall-tile)
                                                 (assoc-in [:level/tiles [4 3]] fg-map/wall-tile)
                                                 (assoc-in [:level/tiles [5 3]] fg-map/wall-tile)
                                                 (assoc-in [:level/tiles [11 3]] fg-map/wall-tile)))
                                   :player-pos [2 3]
                                   :player-overrides {:fairground/inventory [:test-beam]}
                                   :extra-tx [beam-tool target]})
          vm0 (engine/view-model g0)]
      (is (nil? (:item/charges (first (:inventory vm0)))))
      (let [g-no-dir (engine/step-turn g0 {:command/type :use :command/item-id :test-beam})]
        (is (some #(= :direction-required (:event/reason %)) (:engine/events g-no-dir)))
        (is (= 2 (:item/charges (store/entity (engine/world-store g-no-dir) :test-beam)))))
      (let [g1 (engine/step-turn g0 {:command/type :use :command/item-id :test-beam :command/dir :east})
            st1 (engine/world-store g1)
            live1 (engine/live-level-map st1 :test-room)
            vm1 (engine/view-model g1)]
        (is (true? (fg-map/walkable? live1 [3 3])))
        (is (true? (fg-map/walkable? live1 [4 3])))
        (is (true? (fg-map/walkable? live1 [5 3])))
        (is (false? (fg-map/walkable? live1 [11 3])))
        (is (false? (:fairground/alive? (store/entity st1 :test-target))))
        (is (= 1 (:item/charges (first (:inventory vm1)))))
        (let [rewound (engine/rewind-to-turn g1 0)
              live0 (engine/live-level-map (engine/world-store rewound) :test-room)]
          (is (false? (fg-map/walkable? live0 [3 3])))
          (is (false? (fg-map/walkable? live0 [4 3]))))
        (let [g2 (engine/step-turn g1 {:command/type :use :command/item-id :test-beam :command/dir :east})]
          (is (some #(= :wand-exhausted (:event/type %)) (:engine/events g2)))
          (is (nil? (store/entity (engine/world-store g2) :test-beam)))
          (is (empty? (:inventory (engine/view-model g2)))))))))

(deftest equip-unequip-and-before-death-save-life-interceptor-test
  (testing "Wearable item with :before-death :save-life saves life once, destroys itself, and allows death on second lethal hit"
    (let [charm {:fairground/id :test-charm
                 :fairground/kind :item
                 :item/true-kind :test/life-charm
                 :item/true-name "life charm"
                 :item/unidentified-name "plain charm"
                 :item/wearable? true
                 :item/slot :neck
                 :fairground/interceptors [{:on :before-death :op :save-life}]}
          attacker {:fairground/id :test-attacker
                    :fairground/kind :npc
                    :fairground/name "Bruiser"
                    :fairground/level :test-room
                    :fairground/pos [3 3]
                    :fairground/hp 40
                    :fairground/max-hp 40
                    :fairground/attack 25
                    :fairground/speed 100
                    :fairground/energy 999
                    :fairground/actor? true
                    :fairground/player? false
                    :fairground/alive? true
                    :fairground/blocks? true}
          g0 (synthetic-room-game {:seed "charm-mech"
                                   :player-pos [2 3]
                                   :player-overrides {:fairground/hp 5
                                                      :fairground/max-hp 20
                                                      :fairground/inventory [:test-charm]}
                                   :extra-tx [charm attacker]})
          g1 (engine/step-turn g0 {:command/type :equip :command/item-id :test-charm})
          st1 (engine/world-store g1)
          player1 (store/entity st1 (:engine/player-id g1))]
      (is (= :running (:engine/status g1)))
      (is (true? (:fairground/alive? player1)))
      (is (= 20 (:fairground/hp player1)))
      (is (some #(= :life-saved (:event/type %)) (:engine/events g1)))
      (is (contains? (:fairground/known-item-kinds player1) :test/life-charm))
      (is (nil? (store/entity st1 :test-charm)))
      (is (empty? (:fairground/equipped player1)))
      (is (empty? (:fairground/inventory player1)))
      (let [g2 (engine/step-turn g1 {:command/type :wait})]
        (is (= :lost (:engine/status g2)))
        (is (false? (:fairground/alive? (store/entity (engine/world-store g2) (:engine/player-id g2)))))))))
