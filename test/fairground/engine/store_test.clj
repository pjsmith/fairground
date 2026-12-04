(ns fairground.engine.store-test
  (:require [clojure.test :refer [deftest is testing]]
            [fairground.engine.ecs :as ecs]
            [fairground.engine.store :as store]))

(deftest temporal-store-transact-and-as-of-test
  (testing "Facts evolve over tx and can be queried as-of any past tx"
    (let [e1 (java.util.UUID/fromString "00000000-0000-0000-0000-000000000001")
          s0 (-> (store/memory-store)
                 (store/transact 0 [{:fairground/id e1
                                     :fairground/name "Hero"
                                     :fairground/pos [1 1]
                                     :fairground/hp 20}]))
          s1 (store/transact s0 1 [[:add e1 :fairground/pos [2 1]]])
          s2 (store/transact s1 2 [[:add e1 :fairground/hp 15]
                                   [:retract e1 :fairground/name]])]
      (is (= 2 (store/latest-tx s2)))
      (is (= {:fairground/id e1 :fairground/pos [2 1] :fairground/hp 15}
             (store/entity s2 e1)))
      (is (= {:fairground/id e1 :fairground/name "Hero" :fairground/pos [1 1] :fairground/hp 20}
             (store/entity (store/as-of s2 0) e1)))
      (is (= [2 1] (:fairground/pos (store/entity (store/as-of s2 1) e1))))
      (is (= 20 (:fairground/hp (store/entity (store/as-of s2 1) e1))))
      (is (= 7 (count (store/entity-history s2 e1))))
      (is (= 1 (count (store/tx-datoms s2 1))))
      (is (= [[e1 :fairground/pos [2 1] true]]
             (store/canonical-tx-delta s2 1))))))

(deftest temporal-store-atomicity-and-monotonicity-test
  (testing "Invalid transaction fails atomically without altering existing store"
    (let [s0 (store/transact (store/memory-store) 0 [[:add :prefs :key/north "k"]])]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid :add"
                            (store/transact s0 1 [[:add :prefs :key/south "j"]
                                                  [:add :prefs "not-a-keyword" "x"]])))
      (is (= {:key/north "k"} (store/entity s0 :prefs)))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"monotonic"
                            (store/transact (store/transact s0 2 [[:add :prefs :key/south "j"]])
                                            1
                                            [[:add :prefs :key/east "l"]]))))))

(deftest logical-stores-on-physical-backend-test
  (testing "One StoreBackend isolates logical :world and :prefs stores with independent tx timelines"
    (let [b0 (store/memory-backend)
          b1 (store/transact-in-backend b0 [:world :run-1] 0 [[:add :hero :hp 20]])
          b2 (store/transact-in-backend b1 [:prefs :user-1] 0 [[:add :keys :north "k"]])
          b3 (store/transact-in-backend b2 [:prefs :user-1] 1 [[:add :keys :north "w"]])]
      (is (= [[:prefs :user-1] [:world :run-1]] (store/list-stores b3)))
      (is (= 0 (store/latest-tx (store/get-store b3 [:world :run-1]))))
      (is (= 1 (store/latest-tx (store/get-store b3 [:prefs :user-1]))))
      (is (= {:north "w"} (store/entity (store/get-store b3 [:prefs :user-1]) :keys))))))

(deftest ecs-component-queries-test
  (testing "ECS queries entities by single or multi-key components"
    (let [e1 (ecs/make-entity {:fairground/id (java.util.UUID/fromString "00000000-0000-0000-0000-000000000001")
                               :fairground/pos [1 1]
                               :fairground/hp 10})
          e2 (ecs/make-entity {:fairground/id (java.util.UUID/fromString "00000000-0000-0000-0000-000000000002")
                               :fairground/pos [2 2]})
          st (store/transact (store/memory-store) 0 [e1 e2])]
      (is (= 2 (count (ecs/entities-with st :fairground/pos))))
      (is (= [e1] (ecs/entities-with st [:fairground/pos :fairground/hp]))))))
