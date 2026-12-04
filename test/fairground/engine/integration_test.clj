(ns fairground.engine.integration-test
  (:require [clojure.test :refer [deftest is testing]]
            [fairground.engine.core :as engine]
            [fairground.engine.ports :as ports]
            [fairground.engine.store :as store]))

(def sample-content
  {:player {:fairground/name "Tester"
            :fairground/hp 25
            :fairground/max-hp 25
            :fairground/attack 5}
   :npcs [{:fairground/name "Goblin Scout"
           :fairground/hp 8
           :fairground/max-hp 8
           :fairground/attack 2}
          {:fairground/name "Cave Rat"
           :fairground/hp 4
           :fairground/max-hp 4
           :fairground/attack 1}]})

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
      ;; Initial render + 5 turn renders
      (is (= 6 (count @frames-atom)))
      (ports/save-game! save-port :slot-1 replay-data)
      (is (= [:slot-1] (ports/list-saves save-port)))
      (let [loaded (ports/load-game save-port :slot-1)
            verification (engine/verify-replay loaded {:content-port content-port})]
        (is (true? (:valid? verification)))
        (is (= (store/canonical-facts (:engine/store final-state))
               (store/canonical-facts (:engine/store (:game-state verification)))))
        ;; Verification fails if content changes
        (let [tampered-content (ports/map-content (assoc-in sample-content [:player :fairground/hp] 99))
              bad-check (engine/verify-replay loaded {:content-port tampered-content})]
          (is (false? (:valid? bad-check))))))))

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
          ;; Same commands from turn 2 -> identical final seed
          same-timeline (reduce engine/step-turn rewound (subvec cmds 2))
          ;; Different commands from turn 2 -> different final seed (provided state differs)
          alt-cmds [{:command/type :move :command/dir :south}
                    {:command/type :move :command/dir :east}]
          alt-timeline (reduce engine/step-turn rewound alt-cmds)]
      (is (= 2 (:engine/turn rewound)))
      (is (= (get-in g4 [:engine/rng :current-seed])
             (get-in same-timeline [:engine/rng :current-seed])))
      (is (= (store/canonical-facts (:engine/store g4))
             (store/canonical-facts (:engine/store same-timeline))))
      ;; If the alternative move actually changed state vs original timeline, seeds must differ
      (when (not= (store/canonical-facts (:engine/store g4))
                  (store/canonical-facts (:engine/store alt-timeline)))
        (is (not= (get-in g4 [:engine/rng :current-seed])
                  (get-in alt-timeline [:engine/rng :current-seed])))))))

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
