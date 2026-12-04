(ns fairground.tui.tui-integration-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [fairground.engine.core :as engine]
            [fairground.engine.map :as fg-map]
            [fairground.engine.ports :as ports]
            [fairground.engine.store :as store]
            [fairground.server.content :as srv-content]
            [fairground.server.save :as srv-save]
            [fairground.tui.core :as tui]
            [fairground.tui.input :as tui-input]
            [fairground.tui.render :as tui-render])
  (:import [java.io BufferedReader StringReader StringWriter]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- temp-dir
  []
  (.toFile (Files/createTempDirectory "fairground-test-" (into-array FileAttribute []))))

(deftest dir-content-and-file-save-port-test
  (testing "dir-content loads content/reference deterministically and file-save-store round-trips replays"
    (let [c1 (srv-content/dir-content "content/reference")
          c2 (srv-content/dir-content "content/reference")
          loaded (ports/load-content c1)
          saves-dir (temp-dir)
          save-port (srv-save/file-save-store saves-dir)
          g0 (tui/start-game {:seed "ref-content-seed" :content-port c1})
          g2 (reduce engine/step-turn g0 [{:command/type :wait}
                                          {:command/type :move :command/dir :east}])
          replay (engine/export-replay g2)]
      (is (= (ports/content-hash c1) (ports/content-hash c2)))
      (is (= "Wanderer" (get-in loaded [:player :fairground/name])))
      (is (>= (count (:npcs loaded)) 4))
      (is (>= (count (:items loaded)) 4))
      (ports/save-game! save-port :slot-a replay)
      (is (= [:slot-a] (ports/list-saves save-port)))
      (let [resumed (tui/start-game {:content-port c1
                                     :save-port save-port
                                     :load-slot :slot-a})]
        (is (= (:engine/turn g2) (:engine/turn resumed)))
        (is (= (get-in g2 [:engine/rng :current-seed])
               (get-in resumed [:engine/rng :current-seed])))))))

(deftest pickup-use-identify-and-drop-workflow-test
  (testing "Picking up, using (identifying!), and dropping items works end-to-end"
    (let [g0 (engine/new-game {:seed "item-workflow" :content {}})
          st0 (engine/world-store g0)
          player-id (:engine/player-id g0)
          level-id (:engine/active-level g0)
          pos (:fairground/pos (store/entity st0 player-id))
          pot1 {:fairground/id :pot-1
                :fairground/kind :item
                :fairground/level level-id
                :fairground/pos pos
                :item/true-kind :potion/healing
                :item/true-name "potion of healing"
                :item/unidentified-name "bubbling ruby potion"
                :item/buc :uncursed
                :item/effects [[:heal {:amount 8}]]}
          pot2 {:fairground/id :pot-2
                :fairground/kind :item
                :fairground/level level-id
                :fairground/pos pos
                :item/true-kind :potion/healing
                :item/true-name "potion of healing"
                :item/unidentified-name "bubbling ruby potion"
                :item/buc :uncursed
                :item/effects [[:heal {:amount 8}]]}
          st1 (store/transact st0 0 [[:add player-id :fairground/hp 10]
                                     pot1
                                     pot2])
          g1 (assoc g0 :engine/backend (store/put-store (:engine/backend g0)
                                                        (:engine/world-store-id g0)
                                                        st1))
          ;; Pick up both potions
          g2 (engine/step-turn g1 {:command/type :pickup :command/item-id :pot-1})
          g3 (engine/step-turn g2 {:command/type :pickup :command/item-id :pot-2})
          vm3 (engine/view-model g3)
          ;; Before drinking, both appear unidentified
          _ (is (= ["bubbling ruby potion" "bubbling ruby potion"]
                   (mapv :item/display-name (:inventory vm3))))
          ;; Drink pot-1 -> heals 10 -> 18 AND identifies :potion/healing!
          g4 (engine/step-turn g3 {:command/type :use :command/item-id :pot-1})
          vm4 (engine/view-model g4)
          ;; Remaining pot-2 is now identified as "potion of healing"
          _ (is (= 18 (get-in vm4 [:player :fairground/hp])))
          _ (is (= ["potion of healing"] (mapv :item/display-name (:inventory vm4))))
          ;; Drop pot-2 back onto the floor
          g5 (engine/step-turn g4 {:command/type :drop :command/item-id :pot-2})
          vm5 (engine/view-model g5)]
      (is (empty? (:inventory vm5)))
      (is (= pos (:fairground/pos (store/entity (engine/world-store g5) :pot-2)))))))

(deftest stairs-descend-and-ascend-workflow-test
  (testing "Descending generates dungeon-2 with stairs-up, and ascending returns to dungeon-1"
    (let [c-port (srv-content/dir-content "content/reference")
          g0 (tui/start-game {:seed "stairs-seed" :content-port c-port})
          st0 (engine/world-store g0)
          player-id (:engine/player-id g0)
          l1-ent (store/entity st0 [:fairground/level-entity :dungeon-1])
          stairs-pos (:level/stairs-down-pos l1-ent)
          ;; Place player on stairs-down
          st1 (store/transact st0 0 [[:add player-id :fairground/pos stairs-pos]])
          g1 (assoc g0 :engine/backend (store/put-store (:engine/backend g0)
                                                        (:engine/world-store-id g0)
                                                        st1))
          g2 (engine/step-turn g1 {:command/type :descend})
          vm2 (engine/view-model g2)
          g3 (engine/step-turn g2 {:command/type :ascend})
          vm3 (engine/view-model g3)]
      (is (= :dungeon-2 (:level vm2)))
      (is (= 2 (:depth vm2)))
      (is (= :stairs-up (:tile/type (fg-map/tile-at (:map vm2) (get-in vm2 [:player :fairground/pos])))))
      (is (= :dungeon-1 (:level vm3)))
      (is (= 1 (:depth vm3))))))

(deftest tui-in-process-session-test
  (testing "Full in-process TUI session renders ASCII frames, saves to disk, and exits on q"
    (let [c-port (srv-content/dir-content "content/reference")
          saves-dir (temp-dir)
          save-port (srv-save/file-save-store saves-dir)
          initial (tui/start-game {:seed "tui-session" :content-port c-port})
          in-rdr (BufferedReader. (StringReader. ".\nl\nS\nq\n"))
          out-buf (StringWriter.)
          input-port (tui-input/terminal-input {:reader in-rdr
                                                :out out-buf
                                                :save-port save-port
                                                :save-id :session-1})
          output-port (tui-render/terminal-output {:ansi? false :out out-buf})
          final-state (engine/run-loop initial {:input-port input-port
                                                :output-port output-port})
          rendered (.toString out-buf)]
      (is (= :quit (:engine/status final-state)))
      (is (= 3 (:engine/turn final-state)))
      (is (str/includes? rendered "Fairground | Depth 1 (dungeon-1)"))
      (is (str/includes? rendered "@"))
      (is (str/includes? rendered "Saved game to slot session-1."))
      (is (str/includes? rendered "GAME ENDED"))
      (is (= [:session-1] (ports/list-saves save-port))))))

(deftest fixed-vs-randomized-potion-appearances-and-instance-buc-test
  (testing "Potion of water is always 'watery potion', healing/poison randomize across seeds, and B/U/C varies per instance"
    (let [c-port (srv-content/dir-content "reference")
          runs (mapv #(engine/new-game {:seed (str "pot-seed-" %) :content-port c-port})
                     (range 25))
          water-names (set (map #(get-in % [:engine/appearance-map :potion/water]) runs))
          healing-names (set (map #(get-in % [:engine/appearance-map :potion/healing]) runs))
          poison-names (set (map #(get-in % [:engine/appearance-map :potion/poison]) runs))
          all-bucs (->> runs
                        (mapcat (fn [g]
                                  (->> (store/entities (engine/world-store g))
                                       (filter #(= :item (:fairground/kind %)))
                                       (map :item/buc))))
                        set)]
      (is (= #{"watery potion"} water-names))
      (is (> (count healing-names) 1))
      (is (> (count poison-names) 1))
      ;; Within every single run, healing and poison never share the same appearance
      (is (every? (fn [g]
                    (not= (get-in g [:engine/appearance-map :potion/healing])
                          (get-in g [:engine/appearance-map :potion/poison])))
                  runs))
      ;; Per-instance B/U/C produces blessed, uncursed, and cursed instances across runs
      (is (= #{:blessed :uncursed :cursed} all-bucs)))))
