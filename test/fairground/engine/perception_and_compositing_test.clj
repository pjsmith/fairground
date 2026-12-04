(ns fairground.engine.perception-and-compositing-test
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.walk :as walk]
            [fairground.engine.core :as engine]
            [fairground.engine.map :as fg-map]
            [fairground.engine.rng :as rng]
            [fairground.engine.store :as store]))

(defn- collect-all-tokens
  "Walks an arbitrary nested Clojure data structure and returns a set of all
  keywords, strings, and scalar values present anywhere in it."
  [data]
  (let [found (atom #{})]
    (walk/postwalk (fn [node]
                     (when-not (coll? node)
                       (swap! found conj node))
                     node)
                   data)
    @found))

(deftest end-to-end-zero-leak-view-model-audit-test
  (testing "Walking the entire engine/view-model proves zero forbidden secrets leak to clients"
    (let [g0 (engine/new-game {:seed "zero-leak-e2e" :content {}})
          st0 (engine/world-store g0)
          player-id (:engine/player-id g0)
          level-id (:engine/active-level g0)
          ;; 7x3 corridor with a solid wall at x=3 hiding a secret room at x=5
          corridor (-> (fg-map/make-filled-map {:level-id level-id
                                                :width 7
                                                :height 3
                                                :default-tile fg-map/floor-tile})
                       (assoc-in [:level/tiles [3 0]] fg-map/wall-tile)
                       (assoc-in [:level/tiles [3 1]] fg-map/wall-tile)
                       (assoc-in [:level/tiles [3 2]] fg-map/wall-tile)
                       (assoc-in [:level/tiles [5 1]] fg-map/stairs-down-tile))
          inv-potion {:fairground/id :inv-potion-1
                      :fairground/kind :item
                      :item/true-kind :potion/healing
                      :item/true-name "potion of healing"
                      :item/unidentified-name "bubbling ruby potion"
                      :item/buc :blessed
                      :item/effects [[:heal {:dice "2d6"}]]}
          floor-potion {:fairground/id :floor-potion-1
                        :fairground/kind :item
                        :fairground/level level-id
                        :fairground/pos [2 1]
                        :item/true-kind :potion/poison
                        :item/true-name "potion of poison"
                        :item/unidentified-name "murky green potion"
                        :item/buc :cursed
                        :item/effects [[:damage {:dice "1d8"}]]}
          invisible-npc {:fairground/id :secret-stalker
                         :fairground/kind :npc
                         :fairground/name "Invisible Stalker"
                         :fairground/level level-id
                         :fairground/pos [2 1]
                         :fairground/alive? true
                         :fairground/invisible? true}
          hidden-npc {:fairground/id :behind-wall-dragon
                      :fairground/kind :npc
                      :fairground/name "Red Dragon"
                      :fairground/level level-id
                      :fairground/pos [5 1]
                      :fairground/alive? true}
          trap-tx (fg-map/mutate-tile-tx level-id [2 1]
                                         {:tile/trap {:trap/type :poison-dart
                                                      :trap/hidden? true}})
          st1 (store/transact st0 1 (concat [[:add [:fairground/level-entity level-id]
                                              :fairground/level-map corridor]
                                             [:add player-id :fairground/pos [1 1]]
                                             [:add player-id :fairground/memory {}]
                                             [:add player-id :fairground/inventory [:inv-potion-1]]
                                             [:add player-id :fairground/known-item-kinds #{}]
                                             inv-potion
                                             floor-potion
                                             invisible-npc
                                             hidden-npc]
                                            trap-tx))
          g1 (assoc g0
                    :engine/backend (store/put-store (:engine/backend g0)
                                                     (:engine/world-store-id g0)
                                                     st1)
                    :engine/tx 1)
          vm (engine/view-model g1)
          tokens (collect-all-tokens vm)]
      ;; Zero leakage of unidentified item secrets
      (is (not (contains? tokens :item/true-kind)))
      (is (not (contains? tokens :potion/healing)))
      (is (not (contains? tokens :potion/poison)))
      (is (not (contains? tokens :blessed)))
      (is (not (contains? tokens :cursed)))
      (is (not (contains? tokens :item/effects)))
      (is (contains? tokens "bubbling ruby potion"))
      (is (contains? tokens "murky green potion"))
      ;; Zero leakage of invisible NPC, hidden trap, or behind-wall room/dragon
      (is (not (contains? tokens :secret-stalker)))
      (is (not (contains? tokens "Invisible Stalker")))
      (is (not (contains? tokens :poison-dart)))
      (is (not (contains? tokens :behind-wall-dragon)))
      (is (not (contains? tokens "Red Dragon")))
      (is (not (contains? tokens :stairs-down)))
      ;; Hidden tile behind wall carries ONLY :tile/type :unknown and :tile/visibility :hidden
      (is (= {:tile/type :unknown :tile/visibility :hidden}
             (fg-map/tile-at (:map vm) [5 1])))
      ;; Once the player identifies :potion/healing, only that kind is revealed
      (let [st2 (store/transact st1 2 [[:add player-id :fairground/known-item-kinds #{:potion/healing}]])
            g2 (assoc g1 :engine/backend (store/put-store (:engine/backend g1)
                                                          (:engine/world-store-id g1)
                                                          st2))
            vm2 (engine/view-model g2)
            tokens2 (collect-all-tokens vm2)]
        (is (contains? tokens2 "potion of healing"))
        (is (contains? tokens2 :potion/healing))
        ;; Floor poison potion is still unidentified
        (is (not (contains? tokens2 :potion/poison)))))))

(deftest stale-memory-vs-live-reality-test
  (testing "When a tile changes out of sight, actor sees stale remembered tile until returning to LOS"
    (let [g0 (engine/new-game {:seed "stale-memory" :content {}})
          st0 (engine/world-store g0)
          player-id (:engine/player-id g0)
          level-id (:engine/active-level g0)
          ;; Long 15x3 corridor; wall at [10 1] is initially out of sight from [1 1] (radius 4)
          corridor (-> (fg-map/make-filled-map {:level-id level-id
                                                :width 15
                                                :height 3
                                                :default-tile fg-map/floor-tile})
                       (assoc-in [:level/tiles [10 1]] fg-map/wall-tile))
          st1 (store/transact st0 1 [[:add [:fairground/level-entity level-id]
                                      :fairground/level-map corridor]
                                     [:add player-id :fairground/pos [8 1]]
                                     [:add player-id :fairground/vision-radius 4]
                                     [:add player-id :fairground/memory {}]])
          g1 (assoc g0 :engine/backend (store/put-store (:engine/backend g0)
                                                        (:engine/world-store-id g0)
                                                        st1))
          ;; Observe [10 1] as :wall and record into player memory
          view1 (engine/actor-view g1 player-id)
          mem1 (fg-map/update-memory {} view1)
          ;; Move player far away to [1 1] (out of sight of [10 1]) AND dig [10 1] into :floor
          st2 (store/transact st1 2 (concat [[:add player-id :fairground/pos [1 1]]
                                             [:add player-id :fairground/memory mem1]]
                                            (fg-map/mutate-tile-tx level-id [10 1]
                                                                   {:tile/type :floor
                                                                    :tile/walkable? true
                                                                    :tile/opaque? false})))
          g2 (assoc g1 :engine/backend (store/put-store (:engine/backend g1)
                                                        (:engine/world-store-id g1)
                                                        st2))
          view-out-of-sight (engine/actor-view g2 player-id)
          ;; Reality at [10 1] is now :floor, but player's remembered view is still stale :wall
          _ (is (= :floor (:tile/type (fg-map/tile-entity st2 corridor [10 1]))))
          _ (is (= {:tile/type :wall :tile/walkable? false :tile/opaque? true :tile/visibility :remembered}
                   (fg-map/tile-at view-out-of-sight [10 1])))
          ;; Move player back into sight at [8 1] -> live view now shows :floor!
          st3 (store/transact st2 3 [[:add player-id :fairground/pos [8 1]]])
          g3 (assoc g2 :engine/backend (store/put-store (:engine/backend g2)
                                                        (:engine/world-store-id g2)
                                                        st3))
          view-back-in-sight (engine/actor-view g3 player-id)]
      (is (= :visible (:tile/visibility (fg-map/tile-at view-back-in-sight [10 1]))))
      (is (= :floor (:tile/type (fg-map/tile-at view-back-in-sight [10 1])))))))

(deftest blindness-reduces-vision-radius-to-zero-test
  (testing "A blind actor only sees its own tile; adjacent tiles are hidden unless remembered"
    (let [g0 (engine/new-game {:seed "blind-test" :content {}})
          st0 (engine/world-store g0)
          player-id (:engine/player-id g0)
          pos (:fairground/pos (store/entity st0 player-id))
          st1 (store/transact st0 1 [[:add player-id :fairground/blind? true]
                                     [:add player-id :fairground/memory {}]])
          g1 (assoc g0 :engine/backend (store/put-store (:engine/backend g0)
                                                        (:engine/world-store-id g0)
                                                        st1))
          view (engine/actor-view g1 player-id)
          visible-tiles (filter (fn [[_ t]] (= :visible (:tile/visibility t)))
                                (:level/tiles view))]
      (is (= [pos] (mapv first visible-tiles))))))

(defn- reachable?
  [game-map start goal]
  (loop [queue (conj clojure.lang.PersistentQueue/EMPTY start)
         visited #{start}]
    (if (empty? queue)
      false
      (let [[x y :as cur] (peek queue)
            rest-q (pop queue)]
        (if (= cur goal)
          true
          (let [nbrs (->> [[(inc x) y] [(dec x) y] [x (inc y)] [x (dec y)]]
                          (filter #(and (fg-map/walkable? game-map %)
                                        (not (contains? visited %)))))]
            (recur (into rest-q nbrs)
                   (into visited nbrs))))))))

(deftest dungeon-connectivity-across-seeds-test
  (testing "Generated dungeons always connect :spawn-pos to :stairs-down-pos via walkable tiles"
    (doseq [seed ["seed-a" "seed-b" "seed-c" "seed-d" 42 99999]
            cfg [{:width 20 :height 14 :max-rooms 4}
                 {:width 36 :height 22 :max-rooms 8}]]
      (let [r (rng/init-rng {:seed seed :game-version "0.1.0" :content-hash "h"})
            [m {:keys [spawn-pos stairs-down-pos]} _] (fg-map/generate-rooms-dungeon r cfg)]
        (is (reachable? m spawn-pos stairs-down-pos)
            (str "Disconnected dungeon for seed=" seed " cfg=" cfg))))))
