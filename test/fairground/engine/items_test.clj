(ns fairground.engine.items-test
  (:require [clojure.test :refer [deftest is testing]]
            [fairground.engine.core :as engine]
            [fairground.engine.map :as fg-map]
            [fairground.engine.store :as store]))

(defn- custom-room-game
  [{:keys [seed map-fn player-pos player-overrides extra-tx]}]
  (let [g0 (engine/new-game {:seed (or seed "items-test")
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

(deftest potion-of-hallucination-compositing-and-expiry-test
  (testing "Drinking a potion of hallucination warps perceived map/entities and expires after its duration"
    (let [pot {:fairground/id :halluc-pot
               :fairground/kind :item
               :item/true-kind :potion/hallucination
               :item/true-name "potion of hallucination"
               :item/unidentified-name "swirling violet potion"
               :item/category :potion
               :item/effects [[:apply-status {:status :hallucinating :duration 30}]]}
          goblin {:fairground/id :real-goblin
                  :fairground/kind :npc
                  :fairground/name "Goblin Scout"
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
          g0 (custom-room-game {:seed "halluc-seed"
                                :player-overrides {:fairground/inventory [:halluc-pot]
                                                   :fairground/hp 100
                                                   :fairground/max-hp 100}
                                :extra-tx [pot goblin]})
          g1 (engine/step-turn g0 {:command/type :use :command/item-id :halluc-pot})
          vm1 (engine/view-model g1)
          goblin-pos (:fairground/pos (store/entity (engine/world-store g1) :real-goblin))
          perceived-goblin (first (filter #(= :real-goblin (:fairground/id %))
                                          (:tile/entities (fg-map/tile-at (:map vm1) goblin-pos))))]
      (is (true? (:tile/hallucinated? (fg-map/tile-at (:map vm1) [2 3]))))
      ;; Perceived NPC name is hallucinated while real world name stays untouched
      (is (not= "Goblin Scout" (:fairground/name perceived-goblin)))
      (is (= "Goblin Scout" (:fairground/name (store/entity (engine/world-store g1) :real-goblin))))
      ;; Wait 5 turns (50 ticks > 30 duration) -> hallucination expires
      (let [g-later (reduce (fn [s _] (engine/step-turn s {:command/type :wait})) g1 (range 5))
            vm-later (engine/view-model g-later)]
        (is (empty? (get-in vm-later [:player :fairground/statuses])))
        (is (nil? (:tile/hallucinated? (fg-map/tile-at (:map vm-later) [2 3]))))))))

(deftest wand-of-destruction-terrain-charges-and-rewind-test
  (testing "Wand of destruction hides charges until identified, destroys a line of walls, damages NPCs, respects borders, and rewinds cleanly"
    (let [wand {:fairground/id :wand-1
                :fairground/kind :item
                :item/true-kind :wand/destruction
                :item/true-name "wand of destruction"
                :item/unidentified-name "gnarled obsidian wand"
                :item/category :wand
                :item/needs-dir? true
                :item/charges 2
                :item/effects [[:destroy-beam {:range 8 :damage 15}]]}
          target-orc {:fairground/id :beam-orc
                      :fairground/kind :npc
                      :fairground/name "Orc"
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
          g0 (custom-room-game {:seed "wand-seed"
                                :map-fn (fn [m]
                                          (-> m
                                              (assoc-in [:level/tiles [3 3]] fg-map/wall-tile)
                                              (assoc-in [:level/tiles [4 3]] fg-map/wall-tile)
                                              (assoc-in [:level/tiles [5 3]] fg-map/wall-tile)
                                              (assoc-in [:level/tiles [11 3]] fg-map/wall-tile)))
                                :player-pos [2 3]
                                :player-overrides {:fairground/inventory [:wand-1]}
                                :extra-tx [wand target-orc]})
          vm0 (engine/view-model g0)]
      ;; Unidentified wand does not leak charges
      (is (nil? (:item/charges (first (:inventory vm0)))))
      ;; Using without direction is ignored without consuming a charge
      (let [g-no-dir (engine/step-turn g0 {:command/type :use :command/item-id :wand-1})]
        (is (some #(= :direction-required (:event/reason %)) (:engine/events g-no-dir)))
        (is (= 2 (:item/charges (store/entity (engine/world-store g-no-dir) :wand-1)))))
      ;; Fire east: destroys walls at [3 3], [4 3], [5 3], kills Orc at [6 3], leaves outer border [11 3] intact!
      (let [g1 (engine/step-turn g0 {:command/type :use :command/item-id :wand-1 :command/dir :east})
            st1 (engine/world-store g1)
            live1 (engine/live-level-map st1 :test-room)
            vm1 (engine/view-model g1)]
        (is (true? (fg-map/walkable? live1 [3 3])))
        (is (true? (fg-map/walkable? live1 [4 3])))
        (is (true? (fg-map/walkable? live1 [5 3])))
        (is (false? (fg-map/walkable? live1 [11 3])))
        (is (false? (:fairground/alive? (store/entity st1 :beam-orc))))
        ;; Identified wand now shows remaining charge (1)
        (is (= 1 (:item/charges (first (:inventory vm1)))))
        ;; Rewinding to turn 0 restores the destroyed walls via copy-on-write as-of!
        (let [rewound (engine/rewind-to-turn g1 0)
              live0 (engine/live-level-map (engine/world-store rewound) :test-room)]
          (is (false? (fg-map/walkable? live0 [3 3])))
          (is (false? (fg-map/walkable? live0 [4 3]))))
        ;; Second zap exhausts and destroys the wand
        (let [g2 (engine/step-turn g1 {:command/type :use :command/item-id :wand-1 :command/dir :east})]
          (is (some #(= :wand-exhausted (:event/type %)) (:engine/events g2)))
          (is (nil? (store/entity (engine/world-store g2) :wand-1)))
          (is (empty? (:inventory (engine/view-model g2)))))))))

(deftest amulet-of-life-saving-triggers-once-and-destroys-itself-test
  (testing "Wearing an Amulet of Life Saving saves the player from lethal damage once, destroys itself, and a second lethal hit kills the player"
    (let [amulet {:fairground/id :life-amulet
                  :fairground/kind :item
                  :item/true-kind :amulet/life-saving
                  :item/true-name "amulet of life saving"
                  :item/unidentified-name "silver crescent amulet"
                  :item/category :amulet
                  :item/wearable? true
                  :item/slot :neck
                  :fairground/interceptors [{:on :before-death :op :save-life}]}
          ogre {:fairground/id :lethal-ogre
                :fairground/kind :npc
                :fairground/name "Ogre"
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
          g0 (custom-room-game {:seed "amulet-seed"
                                :player-pos [2 3]
                                :player-overrides {:fairground/hp 5
                                                   :fairground/max-hp 20
                                                   :fairground/inventory [:life-amulet]}
                                :extra-tx [amulet ogre]})
          ;; Turn 1: equip the amulet; Ogre immediately hits for 25+ damage (lethal!) -> amulet saves life!
          g1 (engine/step-turn g0 {:command/type :equip :command/item-id :life-amulet})
          st1 (engine/world-store g1)
          player1 (store/entity st1 (:engine/player-id g1))]
      (is (= :running (:engine/status g1)))
      (is (true? (:fairground/alive? player1)))
      (is (= 20 (:fairground/hp player1)))
      (is (some #(= :life-saved (:event/type %)) (:engine/events g1)))
      (is (contains? (:fairground/known-item-kinds player1) :amulet/life-saving))
      ;; Amulet was destroyed and unequipped
      (is (nil? (store/entity st1 :life-amulet)))
      (is (empty? (:fairground/equipped player1)))
      (is (empty? (:fairground/inventory player1)))
      ;; Turn 2: wait -> Ogre hits for 25+ damage again -> no amulet left -> player dies!
      (let [g2 (engine/step-turn g1 {:command/type :wait})]
        (is (= :lost (:engine/status g2)))
        (is (false? (:fairground/alive? (store/entity (engine/world-store g2) (:engine/player-id g2)))))))))
