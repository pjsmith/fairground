(ns fairground.content.reference-content-test
  "Integration tests for the standalone content/reference EDN content pack."
  (:require [clojure.test :refer [deftest is testing]]
            [fairground.engine.core :as engine]
            [fairground.engine.ports :as ports]
            [fairground.engine.store :as store]
            [fairground.server.content :as srv-content]))

(deftest reference-pack-definitions-test
  (testing "content/reference defines expected player, monsters, pools, and reference items"
    (let [c-port (srv-content/dir-content "reference")
          loaded (ports/load-content c-port)
          item-kinds (set (map :item/true-kind (:items loaded)))]
      (is (= "Wanderer" (get-in loaded [:player :fairground/name])))
      (is (>= (count (:npcs loaded)) 4))
      (is (contains? (:appearance-pools loaded) :potions))
      (is (contains? (:appearance-pools loaded) :wands))
      (is (contains? (:appearance-pools loaded) :amulets))
      (is (every? #(contains? item-kinds %)
                  [:potion/healing
                   :potion/poison
                   :potion/water
                   :potion/hallucination
                   :wand/destruction
                   :amulet/life-saving])))))

(deftest reference-pack-appearances-and-instance-buc-test
  (testing "Potion of water is always 'watery potion', healing/poison/hallucination randomize uniquely across seeds, and B/U/C varies per instance"
    (let [c-port (srv-content/dir-content "reference")
          runs (mapv #(engine/new-game {:seed (str "ref-pot-seed-" %) :content-port c-port})
                     (range 25))
          water-names (set (map #(get-in % [:engine/appearance-map :potion/water]) runs))
          healing-names (set (map #(get-in % [:engine/appearance-map :potion/healing]) runs))
          poison-names (set (map #(get-in % [:engine/appearance-map :potion/poison]) runs))
          halluc-names (set (map #(get-in % [:engine/appearance-map :potion/hallucination]) runs))
          all-bucs (->> runs
                        (mapcat (fn [g]
                                  (->> (store/entities (engine/world-store g))
                                       (filter #(= :item (:fairground/kind %)))
                                       (map :item/buc))))
                        set)]
      (is (= #{"watery potion"} water-names))
      (is (> (count healing-names) 1))
      (is (> (count poison-names) 1))
      (is (> (count halluc-names) 1))
      (is (every? (fn [g]
                    (let [am (:engine/appearance-map g)]
                      (= 3 (count (set [(get am :potion/healing)
                                        (get am :potion/poison)
                                        (get am :potion/hallucination)])))))
                  runs))
      (is (= #{:blessed :uncursed :cursed} all-bucs)))))

(deftest reference-pack-items-playable-end-to-end-test
  (testing "Spawned potion of hallucination, wand of destruction, and amulet of life saving from content/reference work in-game"
    (let [c-port (srv-content/dir-content "reference")
          g0 (engine/new-game {:seed "ref-items-play" :content-port c-port})
          st0 (engine/world-store g0)
          player-id (:engine/player-id g0)
          find-item (fn [kind]
                      (first (filter #(= kind (:item/true-kind %)) (store/entities st0))))
          halluc (find-item :potion/hallucination)
          wand (find-item :wand/destruction)
          amulet (find-item :amulet/life-saving)]
      (is (some? halluc))
      (is (some? wand))
      (is (some? amulet))
      ;; Put all three into player's inventory and exercise them
      (let [st1 (store/transact st0 0 [[:add player-id :fairground/inventory
                                        [(:fairground/id halluc)
                                         (:fairground/id wand)
                                         (:fairground/id amulet)]]])
            g1 (assoc g0 :engine/backend (store/put-store (:engine/backend g0)
                                                          (:engine/world-store-id g0)
                                                          st1))
            g2 (engine/step-turn g1 {:command/type :use :command/item-id (:fairground/id halluc)})
            g3 (engine/step-turn g2 {:command/type :use :command/item-id (:fairground/id wand) :command/dir :east})
            g4 (engine/step-turn g3 {:command/type :equip :command/item-id (:fairground/id amulet)})
            vm4 (engine/view-model g4)]
        (is (some #(= :hallucinating (:status/type %)) (get-in vm4 [:player :fairground/statuses])))
        (is (= 2 (:item/charges (store/entity (engine/world-store g4) (:fairground/id wand)))))
        (is (some #(= (:fairground/id amulet) %)
                  (:fairground/equipped (store/entity (engine/world-store g4) player-id))))))))
