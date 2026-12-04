(ns fairground.engine.map-test
  (:require [clojure.test :refer [deftest is testing]]
            [fairground.engine.map :as fg-map]
            [fairground.engine.rng :as rng]))

(deftest deterministic-dungeon-generation-test
  (testing "Same RNG seed produces identical dungeon maps"
    (let [r (rng/init-rng {:seed "dungeon-test" :game-version "0.1.0" :content-hash "h"})
          [m1 meta1 _] (fg-map/generate-rooms-dungeon r {:width 24 :height 16 :max-rooms 5})
          [m2 meta2 _] (fg-map/generate-rooms-dungeon r {:width 24 :height 16 :max-rooms 5})]
      (is (= m1 m2))
      (is (= meta1 meta2))
      (is (fg-map/walkable? m1 (:spawn-pos meta1)))
      (is (fg-map/walkable? m1 (:stairs-down-pos meta1))))))

(deftest map-compositing-pipeline-test
  (testing "Visibility, memory, entity overlay, and custom transforms compose cleanly"
    (let [base (-> (fg-map/make-filled-map {:level-id :test
                                            :width 7
                                            :height 3
                                            :default-tile fg-map/floor-tile})
                   ;; Vertical wall blocking line of sight at x=3
                   (assoc-in [:level/tiles [3 0]] fg-map/wall-tile)
                   (assoc-in [:level/tiles [3 1]] fg-map/wall-tile)
                   (assoc-in [:level/tiles [3 2]] fg-map/wall-tile))
          remembered {[5 1] {:tile/type :stairs-down :tile/walkable? true :tile/opaque? false}}
          entities [{:fairground/id :e-visible :fairground/pos [2 1]}
                    {:fairground/id :e-hidden :fairground/pos [5 1]}]
          hallucinate (fg-map/tile-remap-transform
                       (fn [_pos tile]
                         (if (= :visible (:tile/visibility tile))
                           (assoc tile :tile/hallucinated? true)
                           tile)))
          composed (fg-map/compose-map
                    base
                    [(fg-map/visibility-transform [1 1] 6)
                     (fg-map/memory-transform remembered)
                     (fg-map/entity-overlay-transform entities)
                     hallucinate])]
      ;; Visible tile on player's side of the wall
      (is (= :visible (:tile/visibility (fg-map/tile-at composed [2 1]))))
      (is (= [:e-visible] (mapv :fairground/id (:tile/entities (fg-map/tile-at composed [2 1])))))
      (is (true? (:tile/hallucinated? (fg-map/tile-at composed [2 1]))))
      ;; Tile behind wall is hidden, except remembered tile shows stale memory without live entities
      (is (= :hidden (:tile/visibility (fg-map/tile-at composed [4 1]))))
      (is (= :unknown (:tile/type (fg-map/tile-at composed [4 1]))))
      (is (= :remembered (:tile/visibility (fg-map/tile-at composed [5 1]))))
      (is (= :stairs-down (:tile/type (fg-map/tile-at composed [5 1]))))
      (is (nil? (:tile/entities (fg-map/tile-at composed [5 1])))))))
