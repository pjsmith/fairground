(ns fairground.engine.perception
  "Zero-leak perception boundary for maps, entities, and items.

  Guarantees that no unknown truth (hidden tiles, unidentified item kinds,
  hidden traps, invisible actors, or private entity internals) ever crosses
  from engine world state to a client or an NPC controller."
  (:require [fairground.engine.map :as fg-map]
            [fairground.engine.rng :as rng]
            [fairground.engine.store :as store]))

(def ^:private hallucination-names
  ["dancing rainbow unicorn"
   "floating teapot"
   "giant marshmallow"
   "clockwork flamingo"
   "singing mushroom"
   "velvet jellyfish"
   "purple giraffe"
   "cosmic duck"])

(defn hallucinating?
  "Returns true if actor currently has an active :hallucinating status."
  [actor]
  (boolean
   (some #(= :hallucinating (:status/type %))
         (:fairground/statuses actor))))

(defn- hallucinated-name
  [seed-str entity-id]
  (let [digest (rng/sha256-hex (str seed-str ":" entity-id))
        idx (mod (Integer/parseInt (subs digest 0 6) 16) (count hallucination-names))]
    (nth hallucination-names idx)))

(defn project-item
  "Projects an item entity to only what observer knows about it.
  Unidentified items never expose :item/true-kind, :item/effects, :item/charges, or true :item/buc."
  [observer item]
  (let [known-kinds (or (:fairground/known-item-kinds observer) #{})
        identified? (boolean (or (:item/identified? item)
                                 (contains? known-kinds (:item/true-kind item))))
        buc-known? (boolean (or identified? (:item/buc-known? item)))
        equipped? (boolean (some #(= (:fairground/id item) %)
                                 (:fairground/equipped observer)))
        halluc? (hallucinating? observer)
        raw-display (if identified?
                      (or (:item/true-name item) (:fairground/name item) "item")
                      (or (:item/unidentified-name item) "mysterious item"))]
    (cond-> {:fairground/id (:fairground/id item)
             :fairground/kind :item
             :item/identified? identified?
             :item/display-name (if halluc?
                                  (hallucinated-name (str (:fairground/id observer) ":" (:fairground/pos observer))
                                                     (:fairground/id item))
                                  raw-display)
             :item/buc (if buc-known?
                         (or (:item/buc item) :uncursed)
                         :unknown)}
      (:item/category item) (assoc :item/category (:item/category item))
      (:item/wearable? item) (assoc :item/wearable? true)
      (:item/needs-dir? item) (assoc :item/needs-dir? true)
      equipped? (assoc :item/equipped? true)
      (and identified? (some? (:item/charges item))) (assoc :item/charges (:item/charges item))
      identified? (assoc :item/true-kind (:item/true-kind item))
      (some? (:fairground/pos item)) (assoc :fairground/pos (:fairground/pos item)))))

(defn can-see-entity?
  "Returns true if observer can perceive target entity (accounting for invisibility)."
  [observer target]
  (or (= (:fairground/id observer) (:fairground/id target))
      (not (:fairground/invisible? target))
      (boolean (:fairground/see-invisible? observer))))

(defn project-entity
  "Projects an entity to only the attributes observer is permitted to see."
  [observer entity]
  (cond
    (= :item (:fairground/kind entity))
    (project-item observer entity)

    (= (:fairground/id observer) (:fairground/id entity))
    {:fairground/id (:fairground/id entity)
     :fairground/kind (:fairground/kind entity)
     :fairground/name (:fairground/name entity)
     :fairground/level (:fairground/level entity)
     :fairground/pos (:fairground/pos entity)
     :fairground/hp (:fairground/hp entity)
     :fairground/max-hp (:fairground/max-hp entity)
     :fairground/speed (:fairground/speed entity)
     :fairground/energy (:fairground/energy entity)
     :fairground/alive? (:fairground/alive? entity)
     :fairground/player? (:fairground/player? entity)
     :fairground/statuses (vec (or (:fairground/statuses entity) []))}

    :else
    {:fairground/id (:fairground/id entity)
     :fairground/kind (:fairground/kind entity)
     :fairground/name (if (hallucinating? observer)
                        (hallucinated-name (str (:fairground/id observer) ":" (:fairground/pos observer))
                                           (:fairground/id entity))
                        (:fairground/name entity))
     :fairground/pos (:fairground/pos entity)
     :fairground/alive? (:fairground/alive? entity)
     :fairground/player? (boolean (:fairground/player? entity))}))

(defn- sanitize-tile
  "Strips any hidden truth from a composited tile."
  [observer tile]
  (case (:tile/visibility tile)
    :hidden
    {:tile/type :unknown
     :tile/visibility :hidden}

    :remembered
    {:tile/type (:tile/type tile)
     :tile/walkable? (:tile/walkable? tile)
     :tile/opaque? (:tile/opaque? tile)
     :tile/visibility :remembered}

    ;; :visible (or default)
    (let [visible-ents (->> (:tile/entities tile)
                            (filter #(can-see-entity? observer %))
                            (mapv #(project-entity observer %)))
          base (cond-> {:tile/type (:tile/type tile)
                        :tile/walkable? (:tile/walkable? tile)
                        :tile/opaque? (:tile/opaque? tile)
                        :tile/visibility :visible}
                 (some? (:tile/burning? tile)) (assoc :tile/burning? (:tile/burning? tile))
                 (some? (:tile/hallucinated? tile)) (assoc :tile/hallucinated? (:tile/hallucinated? tile))
                 (seq visible-ents) (assoc :tile/entities visible-ents))]
      ;; Only expose traps if they are not hidden (or observer has detect-traps)
      (if (and (:tile/trap tile)
               (or (not (:trap/hidden? (:tile/trap tile)))
                   (:fairground/detect-traps? observer)))
        (assoc base :tile/trap (dissoc (:tile/trap tile) :trap/hidden?))
        base))))

(defn perceived-inventory
  "Returns observer's inventory items projected through the zero-leak item perception layer."
  [world-store observer]
  (->> (or (:fairground/inventory observer) [])
       (keep #(store/entity world-store %))
       (mapv #(project-item observer %))))

(defn- hallucination-transform
  "Compositing transform applied when an actor is hallucinating: marks visible tiles
  as :tile/hallucinated? true so clients can render surreal visual distortions."
  []
  (fg-map/tile-remap-transform
   (fn [_pos tile]
     (if (= :visible (:tile/visibility tile))
       (assoc tile :tile/hallucinated? true)
       tile))))

(defn perceived-map
  "Builds the zero-leak composited map as perceived by observer:
  1. Materializes sparse tile-entity mutations onto base-map.
  2. Stacks visibility, memory, entity overlay, status effects (e.g. hallucination), and extra transforms.
  3. Strips all unknown truth from every tile and entity."
  ([world-store base-map observer level-entities]
   (perceived-map world-store base-map observer level-entities []))
  ([world-store base-map observer level-entities extra-transforms]
   (let [live-map (fg-map/materialize-map world-store base-map)
         pos (:fairground/pos observer)
         radius (if (:fairground/blind? observer)
                  0
                  (or (:fairground/vision-radius observer) 6))
         memory (or (:fairground/memory observer) {})
         transforms (cond-> [(fg-map/visibility-transform pos radius)]
                      (seq memory) (conj (fg-map/memory-transform memory))
                      (seq level-entities) (conj (fg-map/entity-overlay-transform level-entities))
                      (hallucinating? observer) (conj (hallucination-transform))
                      (seq extra-transforms) (into extra-transforms))
         composed (fg-map/compose-map live-map transforms)]
     (update composed :level/tiles
             (fn [tiles]
               (persistent!
                (reduce-kv (fn [acc p tile]
                             (assoc! acc p (sanitize-tile observer tile)))
                           (transient {})
                           tiles)))))))
