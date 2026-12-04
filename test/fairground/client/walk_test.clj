(ns fairground.client.walk-test
  (:require [clojure.test :refer [deftest is testing]]
            [fairground.client.walk :as walk]
            [fairground.engine.core :as engine]
            [fairground.engine.map :as fg-map]
            [fairground.engine.ports :as ports]
            [fairground.engine.store :as store]
            [fairground.tui.input :as tui-input]
            [fairground.web.server :as web-server])
  (:import [java.io BufferedReader StringReader StringWriter]))

(defn- corridor-game
  "Creates a game on a wall-filled 10x10 map with only `floor-coords` carved as floor."
  [{:keys [seed floor-coords player-pos extra-tx]}]
  (let [g0 (engine/new-game {:seed (or seed "walk-test")
                             :content {}
                             :level-config {:level-id :corridor
                                            :width 10
                                            :height 10
                                            :max-rooms 1}})
        st0 (engine/world-store g0)
        player-id (:engine/player-id g0)
        base (fg-map/make-filled-map {:level-id :corridor
                                      :width 10
                                      :height 10
                                      :default-tile fg-map/wall-tile})
        carved (reduce (fn [m pos]
                         (assoc-in m [:level/tiles pos] fg-map/floor-tile))
                       base
                       floor-coords)
        st1 (store/transact st0 0 (concat [[:add [:fairground/level-entity :corridor]
                                            :fairground/level-map carved]
                                           [:add player-id :fairground/pos player-pos]
                                           [:add player-id :fairground/vision-radius 5]]
                                          extra-tx))]
    (assoc g0 :engine/backend (store/put-store (:engine/backend g0)
                                               (:engine/world-store-id g0)
                                               st1))))

(deftest walk-turns-corners-in-l-shaped-corridor-test
  (testing "Walking east in an L-shaped corridor turns the corner south and stops at dead end"
    (let [l-corridor [[1 1] [2 1] [3 1] [4 1]
                      [4 2] [4 3] [4 4]]
          g0 (corridor-game {:floor-coords l-corridor :player-pos [1 1]})
          g-after (walk/run-walk g0 :east engine/view-model engine/step-turn)
          final-pos (:fairground/pos (store/entity (engine/world-store g-after) (:engine/player-id g-after)))]
      (is (= [4 4] final-pos))
      ;; 6 atomic :move commands logged (3 east + 3 south)
      (is (= 6 (:engine/turn g-after)))
      (is (= [:east :east :east :south :south :south]
             (mapv :command/dir (:engine/command-log g-after)))))))

(deftest walk-stops-at-t-junction-test
  (testing "Walking east stops at a T-junction where two exits branch off"
    (let [t-corridor [[1 2] [2 2] [3 2] [4 2]
                      [4 1] [4 3]]
          g0 (corridor-game {:floor-coords t-corridor :player-pos [1 2]})
          g-after (walk/run-walk g0 :east engine/view-model engine/step-turn)
          final-pos (:fairground/pos (store/entity (engine/world-store g-after) (:engine/player-id g-after)))]
      (is (= [4 2] final-pos)))))

(deftest walk-stops-on-item-or-monster-test
  (testing "Walking stops upon stepping onto an item"
    (let [straight [[1 1] [2 1] [3 1] [4 1] [5 1]]
          potion {:fairground/id :corridor-pot
                  :fairground/kind :item
                  :fairground/level :corridor
                  :fairground/pos [3 1]
                  :item/true-kind :potion/healing
                  :item/unidentified-name "ruby potion"}
          g0 (corridor-game {:floor-coords straight :player-pos [1 1] :extra-tx [potion]})
          g-after (walk/run-walk g0 :east engine/view-model engine/step-turn)
          final-pos (:fairground/pos (store/entity (engine/world-store g-after) (:engine/player-id g-after)))]
      (is (= [3 1] final-pos))))

  (testing "Walking stops immediately when a hostile NPC is visible"
    (let [straight [[1 1] [2 1] [3 1] [4 1] [5 1] [6 1]]
          goblin {:fairground/id :corridor-goblin
                  :fairground/kind :npc
                  :fairground/name "Goblin"
                  :fairground/level :corridor
                  :fairground/pos [5 1]
                  :fairground/hp 8
                  :fairground/max-hp 8
                  :fairground/attack 1
                  :fairground/speed 100
                  :fairground/energy 999
                  :fairground/actor? true
                  :fairground/player? false
                  :fairground/alive? true
                  :fairground/blocks? true}
          g0 (corridor-game {:floor-coords straight :player-pos [1 1] :extra-tx [goblin]})
          g-after (walk/run-walk g0 :east engine/view-model engine/step-turn)]
      ;; Took only 1 step (first step always executes) and immediately stopped on seeing Goblin
      (is (= 1 (:engine/turn g-after))))))

(deftest tui-and-web-walk-integration-test
  (testing "TUI 'w east' follows the corridor and emits atomic moves; Web POST /game/walk does the same"
    (let [l-corridor [[1 1] [2 1] [3 1] [4 1] [4 2] [4 3]]
          g0 (corridor-game {:floor-coords l-corridor :player-pos [1 1]})
          in-rdr (BufferedReader. (StringReader. "w east\nq\n"))
          out-buf (StringWriter.)
          input-port (tui-input/terminal-input {:reader in-rdr :out out-buf})
          tui-final (engine/run-loop g0 {:input-port input-port})
          tui-pos (:fairground/pos (store/entity (engine/world-store tui-final) (:engine/player-id tui-final)))]
      (is (= [4 3] tui-pos))
      (is (= :quit (:engine/status tui-final))))

    (let [l-corridor [[1 1] [2 1] [3 1] [4 1] [4 2] [4 3]]
          g0 (corridor-game {:floor-coords l-corridor :player-pos [1 1]})
          state-atom (atom g0)
          handler (web-server/make-handler {:content-port (ports/map-content {})
                                            :save-port (ports/memory-save-store)
                                            :state-atom state-atom})
          resp (handler {:request-method :post :uri "/game/walk" :body "dir=east"})
          web-pos (:fairground/pos (store/entity (engine/world-store @state-atom) (:engine/player-id @state-atom)))]
      (is (= 200 (:status resp)))
      (is (= "fairground:world-changed" (get-in resp [:headers "HX-Trigger"])))
      (is (= [4 3] web-pos)))))
