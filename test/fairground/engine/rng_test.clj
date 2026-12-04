(ns fairground.engine.rng-test
  (:require [clojure.test :refer [deftest is testing]]
            [fairground.engine.rng :as rng]
            [fairground.engine.store :as store]))

(deftest merkle-rng-determinism-and-divergence-test
  (testing "Same seed and store state produce identical next seeds; any state change diverges"
    (let [ctx {:seed "fairground-seed"
               :game-version "0.1.0"
               :content-hash "abc123"}
          r1 (rng/init-rng ctx)
          r2 (rng/init-rng ctx)
          [n1 r1'] (rng/next-int r1 1000)
          [n2 r2'] (rng/next-int r2 1000)
          s-a (store/transact (store/memory-store) 0 [[:add :player :fairground/pos [3 4]]])
          s-b (store/transact (store/memory-store) 0 [[:add :player :fairground/pos [3 5]]])
          next-a1 (rng/advance-seed r1' s-a)
          next-a2 (rng/advance-seed r2' s-a)
          next-b (rng/advance-seed r1' s-b)]
      (is (= n1 n2))
      (is (= (:current-seed next-a1) (:current-seed next-a2)))
      (is (not= (:current-seed next-a1) (:current-seed next-b))))))

(deftest rng-consistency-check-test
  (testing "begin-turn rejects mismatched game version or content hash"
    (let [r (rng/init-rng {:seed 42 :game-version "0.1.0" :content-hash "hash-1"})]
      (is (map? (rng/begin-turn r {:game-version "0.1.0" :content-hash "hash-1"})))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Game version mismatch"
                            (rng/begin-turn r {:game-version "0.2.0" :content-hash "hash-1"})))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Content hash mismatch"
                            (rng/begin-turn r {:game-version "0.1.0" :content-hash "hash-2"}))))))
