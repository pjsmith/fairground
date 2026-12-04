(ns fairground.engine.replay-and-errors-test
  (:require [clojure.test :refer [deftest is testing]]
            [fairground.engine.core :as engine]
            [fairground.engine.ports :as ports]))

(deftest tampered-replay-detection-test
  (testing "Tampering with :final-seed or :commands causes verify-replay to fail"
    (let [content-port (ports/map-content {:npcs [{:fairground/name "Goblin"}]})
          g0 (engine/new-game {:seed "tamper-seed" :content-port content-port})
          g3 (reduce engine/step-turn g0 [{:command/type :wait}
                                          {:command/type :move :command/dir :east}
                                          {:command/type :wait}])
          replay (engine/export-replay g3)]
      (is (true? (:valid? (engine/verify-replay replay {:content-port content-port}))))
      ;; Tampered final seed
      (let [bad-seed (assoc replay :final-seed "00000000000000000000000000000000")]
        (is (false? (:valid? (engine/verify-replay bad-seed {:content-port content-port})))))
      ;; Tampered command list (dropped a command)
      (let [bad-cmds (update replay :commands pop)]
        (is (false? (:valid? (engine/verify-replay bad-cmds {:content-port content-port})))))
      ;; Mismatched game-version changes the derived seed so verification fails
      (let [bad-ver (assoc replay :game-version "9.9.9")]
        (is (false? (:valid? (engine/verify-replay bad-ver {:content-port content-port}))))))))

(deftest invalid-rewind-and-unknown-commands-test
  (testing "Out-of-range rewind throws; unknown commands and directions are safely ignored"
    (let [g0 (engine/new-game {:seed "edge-cases" :content {}})
          g1 (engine/step-turn g0 {:command/type :telekinesis})
          g2 (engine/step-turn g1 {:command/type :move :command/dir :upwards})]
      (is (some #(and (= :ignored (:event/type %))
                      (= :unknown-command (:event/reason %)))
                (:engine/events g1)))
      (is (some #(and (= :ignored (:event/type %))
                      (= :unknown-direction (:event/reason %)))
                (:engine/events g2)))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"target-turn must be between"
                            (engine/rewind-to-turn g2 -1)))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"target-turn must be between"
                            (engine/rewind-to-turn g2 99))))))
