(ns fairground.engine.properties-test
  "Generative property-based tests (via clojure.test.check) verifying core Fairground
  invariants across randomized seeds, dungeon configs, store histories, and command streams."
  (:require [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.walk :as walk]
            [fairground.engine.core :as engine]
            [fairground.engine.map :as fg-map]
            [fairground.engine.ports :as ports]
            [fairground.engine.rng :as rng]
            [fairground.engine.store :as store]))

(def ^:private gen-seed
  (gen/one-of [gen/string-alphanumeric gen/small-integer]))

(def ^:private gen-direction
  (gen/elements [:north :south :east :west :ne :nw :se :sw]))

(def ^:private gen-command
  (gen/one-of [(gen/return {:command/type :wait})
               (gen/fmap (fn [dir] {:command/type :move :command/dir dir})
                         gen-direction)]))

(def ^:private prop-content
  {:player {:fairground/hp 60
            :fairground/max-hp 60
            :fairground/attack 4
            :fairground/speed 100}
   :npcs [{:fairground/name "Goblin"
           :fairground/hp 8
           :fairground/max-hp 8
           :fairground/attack 1
           :fairground/speed 100}
          {:fairground/name "Quickling"
           :fairground/hp 5
           :fairground/max-hp 5
           :fairground/attack 1
           :fairground/speed 200}]})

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

(defspec dungeon-generation-connectivity-and-bounds-prop 50
  (prop/for-all [seed gen-seed
                 width (gen/choose 14 38)
                 height (gen/choose 12 26)
                 max-rooms (gen/choose 2 9)]
                (let [r (rng/init-rng {:seed seed :game-version "0.1.0" :content-hash "prop"})
                      cfg {:width width :height height :max-rooms max-rooms}
                      [m1 {:keys [spawn-pos stairs-down-pos]} _] (fg-map/generate-rooms-dungeon r cfg)
                      [m2 _ _] (fg-map/generate-rooms-dungeon r cfg)]
                  (and (= m1 m2)
                       (fg-map/in-bounds? m1 spawn-pos)
                       (fg-map/in-bounds? m1 stairs-down-pos)
                       (fg-map/walkable? m1 spawn-pos)
                       (fg-map/walkable? m1 stairs-down-pos)
                       (reachable? m1 spawn-pos stairs-down-pos)))))

(defspec lossless-replay-determinism-prop 30
  (prop/for-all [seed gen-seed
                 commands (gen/vector gen-command 1 20)]
                (let [content-port (ports/map-content prop-content)
                      g0 (engine/new-game {:seed seed :content-port content-port})
                      final-state (reduce engine/step-turn g0 commands)
                      replay (engine/export-replay final-state)
                      check (engine/verify-replay replay {:content-port content-port})]
                  (and (true? (:valid? check))
                       (>= (:engine/tx final-state) (:engine/turn final-state))
                       (= (store/canonical-facts (engine/world-store final-state))
                          (store/canonical-facts (engine/world-store (:game-state check))))))))

(defspec time-travel-rewind-and-suffix-replay-prop 30
  (prop/for-all [seed gen-seed
                 commands (gen/vector gen-command 4 16)
                 rewind-idx (gen/choose 0 16)]
                (let [content-port (ports/map-content prop-content)
                      g0 (engine/new-game {:seed seed :content-port content-port})
                      g-with-prefs (engine/update-prefs g0 [[:add :ui :theme :solarized]])
                      final-state (reduce engine/step-turn g-with-prefs commands)
                      actual-turns (:engine/turn final-state)
                      target-turn (min rewind-idx actual-turns)
                      rewound (engine/rewind-to-turn final-state target-turn)
                      suffix (subvec (:engine/command-log final-state) target-turn)
                      replayed (reduce engine/step-turn rewound suffix)]
                  (and (= (get-in final-state [:engine/rng :current-seed])
                          (get-in replayed [:engine/rng :current-seed]))
                       (= (store/canonical-facts (engine/world-store final-state))
                          (store/canonical-facts (engine/world-store replayed)))
                       (= :solarized (:theme (store/entity (engine/prefs-store replayed) :ui)))))))

(defn- collect-all-tokens
  [data]
  (let [found (atom #{})]
    (walk/postwalk (fn [node]
                     (when-not (coll? node)
                       (swap! found conj node))
                     node)
                   data)
    @found))

(defspec zero-leak-view-model-invariant-prop 25
  (prop/for-all [seed gen-seed
                 commands (gen/vector gen-command 0 12)]
                (let [g0 (engine/new-game {:seed seed :content {}})
                      st0 (engine/world-store g0)
                      player-id (:engine/player-id g0)
                      level-id (:engine/active-level g0)
                      player-pos (:fairground/pos (store/entity st0 player-id))
                      secret-inv-potion {:fairground/id :prop-secret-potion
                                         :fairground/kind :item
                                         :item/true-kind :potion/healing
                                         :item/true-name "potion of healing"
                                         :item/unidentified-name "bubbling ruby potion"
                                         :item/buc :blessed
                                         :item/effects [[:heal {:dice "2d6"}]]}
                      invisible-stalker {:fairground/id :prop-secret-stalker
                                         :fairground/kind :npc
                                         :fairground/name "Invisible Stalker"
                                         :fairground/level level-id
                                         :fairground/pos player-pos
                                         :fairground/alive? true
                                         :fairground/invisible? true}
                      st1 (store/transact st0 0 [[:add player-id :fairground/inventory [:prop-secret-potion]]
                                                 secret-inv-potion
                                                 invisible-stalker])
                      g1 (assoc g0 :engine/backend (store/put-store (:engine/backend g0)
                                                                    (:engine/world-store-id g0)
                                                                    st1))
                      final-state (reduce engine/step-turn g1 commands)
                      vm (engine/view-model final-state)
                      tokens (collect-all-tokens vm)
                      hidden-tiles (filter (fn [[_ t]] (= :hidden (:tile/visibility t)))
                                           (get-in vm [:map :level/tiles]))]
                  (and (not (contains? tokens :item/true-kind))
                       (not (contains? tokens :potion/healing))
                       (not (contains? tokens :blessed))
                       (not (contains? tokens :item/effects))
                       (not (contains? tokens :prop-secret-stalker))
                       (not (contains? tokens "Invisible Stalker"))
                       (every? (fn [[_ t]]
                                 (= {:tile/type :unknown :tile/visibility :hidden} t))
                               hidden-tiles)))))

(def ^:private gen-tx-op
  (let [gen-e (gen/elements [:e1 :e2 :e3 :e4])
        gen-a (gen/elements [:a/x :a/y :a/z :a/flag])]
    (gen/one-of [(gen/tuple (gen/return :add) gen-e gen-a gen/small-integer)
                 (gen/tuple (gen/return :retract) gen-e gen-a)])))

(defspec temporal-store-as-of-matches-prefix-prop 50
  (prop/for-all [tx-batches (gen/vector (gen/vector gen-tx-op 1 4) 1 20)
                 query-idx (gen/choose 0 20)]
                (let [target-tx (min query-idx (dec (count tx-batches)))
                      full-store (reduce-kv (fn [st idx batch]
                                              (store/transact st idx batch))
                                            (store/memory-store)
                                            tx-batches)
                      prefix-store (reduce-kv (fn [st idx batch]
                                                (store/transact st idx batch))
                                              (store/memory-store)
                                              (subvec tx-batches 0 (inc target-tx)))]
                  (= (store/current-facts (store/as-of full-store target-tx))
                     (store/current-facts prefix-store)))))
