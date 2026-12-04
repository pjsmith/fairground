(ns fairground.engine.map
  "Tile-based maps, standard deterministic map generation, and map compositing.

  Maps are plain data structures:
  {:level/id :dungeon-1
   :level/kind :dungeon
   :level/width 40
   :level/height 20
   :level/tiles {[x y] {:tile/type :floor :tile/walkable? true :tile/opaque? false}}}"
  (:require [fairground.engine.rng :as rng]
            [fairground.engine.store :as store]))

(def wall-tile
  {:tile/type :wall
   :tile/walkable? false
   :tile/opaque? true})

(def floor-tile
  {:tile/type :floor
   :tile/walkable? true
   :tile/opaque? false})

(def stairs-down-tile
  {:tile/type :stairs-down
   :tile/walkable? true
   :tile/opaque? false})

(def stairs-up-tile
  {:tile/type :stairs-up
   :tile/walkable? true
   :tile/opaque? false})

(def unknown-tile
  {:tile/type :unknown
   :tile/walkable? false
   :tile/opaque? true
   :tile/visibility :hidden})

(defn make-filled-map
  "Creates a width x height map filled with default-tile."
  [{:keys [level-id level-kind width height default-tile]
    :or {level-kind :dungeon default-tile wall-tile}}]
  {:level/id level-id
   :level/kind level-kind
   :level/width width
   :level/height height
   :level/tiles (into {}
                      (for [x (range width)
                            y (range height)]
                        [[x y] default-tile]))})

(defn in-bounds?
  "Returns true if [x y] lies inside game-map."
  [{:level/keys [width height]} [x y]]
  (and (<= 0 x) (< x width)
       (<= 0 y) (< y height)))

(defn tile-at
  "Returns the tile map at pos, or nil if out of bounds."
  [game-map pos]
  (get-in game-map [:level/tiles pos]))

(defn walkable?
  "Returns true if pos is in bounds and its tile is walkable."
  [game-map pos]
  (boolean (:tile/walkable? (tile-at game-map pos))))

(defn opaque?
  "Returns true if pos is out of bounds or its tile blocks line of sight."
  [game-map pos]
  (if-let [tile (tile-at game-map pos)]
    (boolean (:tile/opaque? tile))
    true))

(defn- room-center
  [{:keys [x y w h]}]
  [(+ x (quot w 2)) (+ y (quot h 2))])

(defn- rooms-overlap?
  [a b]
  (and (<= (dec (:x a)) (+ (:x b) (:w b)))
       (>= (+ (:x a) (:w a)) (dec (:x b)))
       (<= (dec (:y a)) (+ (:y b) (:h b)))
       (>= (+ (:y a) (:h a)) (dec (:y b)))))

(defn- carve-room
  [tiles {:keys [x y w h]}]
  (reduce (fn [acc pos]
            (assoc acc pos floor-tile))
          tiles
          (for [rx (range x (+ x w))
                ry (range y (+ y h))]
            [rx ry])))

(defn- carve-h-tunnel
  [tiles x1 x2 y]
  (reduce (fn [acc x]
            (assoc acc [x y] floor-tile))
          tiles
          (range (min x1 x2) (inc (max x1 x2)))))

(defn- carve-v-tunnel
  [tiles y1 y2 x]
  (reduce (fn [acc y]
            (assoc acc [x y] floor-tile))
          tiles
          (range (min y1 y2) (inc (max y1 y2)))))

(defn generate-rooms-dungeon
  "Deterministic room-and-corridor dungeon generator using the engine RNG.
  Returns [level-map metadata next-rng]."
  [rng-state {:keys [level-id width height max-rooms min-room-size max-room-size]
              :or {level-id :dungeon-1
                   width 32
                   height 20
                   max-rooms 8
                   min-room-size 4
                   max-room-size 8}}]
  (let [base (make-filled-map {:level-id level-id
                               :level-kind :dungeon
                               :width width
                               :height height
                               :default-tile wall-tile})]
    (loop [attempts 0
           rooms []
           tiles (:level/tiles base)
           cur-rng rng-state]
      (if (or (>= (count rooms) max-rooms) (>= attempts (* 4 max-rooms)))
        (let [rooms (if (empty? rooms)
                      [{:x 1 :y 1 :w (max 3 (min min-room-size (- width 2)))
                        :h (max 3 (min min-room-size (- height 2)))}]
                      rooms)
              tiles (if (= tiles (:level/tiles base))
                      (carve-room tiles (first rooms))
                      tiles)
              spawn-pos (room-center (first rooms))
              stairs-pos (room-center (last rooms))
              final-tiles (if (not= spawn-pos stairs-pos)
                            (assoc tiles stairs-pos stairs-down-tile)
                            tiles)]
          [(assoc base :level/tiles final-tiles)
           {:rooms rooms
            :spawn-pos spawn-pos
            :stairs-down-pos stairs-pos}
           cur-rng])
        (let [[w r1] (rng/next-range cur-rng min-room-size (min max-room-size (- width 2)))
              [h r2] (rng/next-range r1 min-room-size (min max-room-size (- height 2)))
              [x r3] (rng/next-range r2 1 (- width w 1))
              [y r4] (rng/next-range r3 1 (- height h 1))
              candidate {:x x :y y :w w :h h}]
          (if (some #(rooms-overlap? candidate %) rooms)
            (recur (inc attempts) rooms tiles r4)
            (let [tiles-with-room (carve-room tiles candidate)
                  [tiles-connected r5]
                  (if-let [prev (peek rooms)]
                    (let [[px py] (room-center prev)
                          [cx cy] (room-center candidate)
                          [h-first? r-coin] (rng/next-int r4 2)
                          carved (if (zero? h-first?)
                                   (-> tiles-with-room
                                       (carve-h-tunnel px cx py)
                                       (carve-v-tunnel py cy cx))
                                   (-> tiles-with-room
                                       (carve-v-tunnel py cy px)
                                       (carve-h-tunnel px cx cy)))]
                      [carved r-coin])
                    [tiles-with-room r4])]
              (recur (inc attempts)
                     (conj rooms candidate)
                     tiles-connected
                     r5))))))))

;; --- Map Compositing ---

(defn bresenham-line
  "Returns a vector of [x y] grid coordinates from [x0 y0] to [x1 y1] inclusive."
  [[x0 y0] [x1 y1]]
  (let [dx (Math/abs (int (- x1 x0)))
        dy (- (Math/abs (int (- y1 y0))))
        sx (if (< x0 x1) 1 -1)
        sy (if (< y0 y1) 1 -1)]
    (loop [x x0
           y y0
           err (+ dx dy)
           pts []]
      (let [pts (conj pts [x y])]
        (if (and (= x x1) (= y y1))
          pts
          (let [e2 (* 2 err)
                [nx err1] (if (>= e2 dy) [(+ x sx) (+ err dy)] [x err])
                [ny err2] (if (<= e2 dx) [(+ y sy) (+ err1 dx)] [y err1])]
            (recur nx ny err2 pts)))))))

(defn line-of-sight?
  "Returns true if there is an unobstructed line of sight from origin to target.
  Checks opacity inline without allocating intermediate coordinate vectors."
  [game-map [x0 y0] [x1 y1]]
  (let [x0 (long x0)
        y0 (long y0)
        x1 (long x1)
        y1 (long y1)
        dx (Math/abs (- x1 x0))
        dy (- (Math/abs (- y1 y0)))
        sx (if (< x0 x1) 1 -1)
        sy (if (< y0 y1) 1 -1)
        tiles (:level/tiles game-map)]
    (if (and (= x0 x1) (= y0 y1))
      true
      (loop [x x0
             y y0
             err (+ dx dy)]
        (let [e2 (* 2 err)
              nx (if (>= e2 dy) (+ x sx) x)
              err1 (if (>= e2 dy) (+ err dy) err)
              ny (if (<= e2 dx) (+ y sy) y)
              err2 (if (<= e2 dx) (+ err1 dx) err1)]
          (if (and (= nx x1) (= ny y1))
            true
            (let [tile (get tiles [nx ny])]
              (if (or (nil? tile) (:tile/opaque? tile))
                false
                (recur nx ny err2)))))))))

(defn visible-positions
  "Computes the set of [x y] positions visible from origin within radius."
  [game-map [ox oy :as origin] radius]
  (let [ox (long ox)
        oy (long oy)
        r (long radius)
        r2 (* r r)
        w (long (:level/width game-map))
        h (long (:level/height game-map))
        min-x (max 0 (- ox r))
        max-x (min (dec w) (+ ox r))
        min-y (max 0 (- oy r))
        max-y (min (dec h) (+ oy r))]
    (loop [x min-x
           acc (transient #{})]
      (if (> x max-x)
        (persistent! acc)
        (let [dx (- x ox)
              dx2 (* dx dx)
              acc' (loop [y min-y
                          inner acc]
                     (if (> y max-y)
                       inner
                       (let [dy (- y oy)]
                         (if (and (<= (+ dx2 (* dy dy)) r2)
                                  (line-of-sight? game-map origin [x y]))
                           (recur (inc y) (conj! inner [x y]))
                           (recur (inc y) inner)))))]
          (recur (inc x) acc'))))))

(defn compose-map
  "Applies a sequence of map transforms to base-map in order.
  Each transform is a function (fn [game-map] -> transformed-map)."
  [base-map transforms]
  (reduce (fn [acc transform]
            (transform acc))
          base-map
          transforms))

(defn visibility-transform
  "Returns a compositing transform that applies line-of-sight visibility from origin
  within radius. Visible tiles are marked :visible; non-visible tiles become :unknown/:hidden."
  [origin radius]
  (fn [game-map]
    (let [vis (visible-positions game-map origin radius)]
      (update game-map :level/tiles
              (fn [tiles]
                (persistent!
                 (reduce-kv (fn [acc pos tile]
                              (if (contains? vis pos)
                                (assoc! acc pos (assoc tile :tile/visibility :visible))
                                (assoc! acc pos unknown-tile)))
                            (transient {})
                            tiles)))))))

(defn memory-transform
  "Returns a compositing transform that overlays remembered tiles (map of {[x y] tile})
  onto currently hidden tiles, marking them :remembered while preserving live :visible tiles."
  [remembered-tiles]
  (if (empty? remembered-tiles)
    identity
    (fn [game-map]
      (update game-map :level/tiles
              (fn [tiles]
                (persistent!
                 (reduce-kv (fn [acc pos tile]
                              (if (and (= :hidden (:tile/visibility tile))
                                       (contains? remembered-tiles pos))
                                (assoc! acc pos (assoc (get remembered-tiles pos)
                                                       :tile/visibility :remembered))
                                (assoc! acc pos tile)))
                            (transient {})
                            tiles)))))))

(defn entity-overlay-transform
  "Returns a compositing transform that attaches entities to their tile positions
  when the tile is currently visible (or when visibility has not been filtered)."
  [entities]
  (if (empty? entities)
    identity
    (let [by-pos (group-by :fairground/pos entities)]
      (fn [game-map]
        (update game-map :level/tiles
                (fn [tiles]
                  (persistent!
                   (reduce-kv (fn [acc pos ents]
                                (if-let [tile (get tiles pos)]
                                  (if (= :visible (:tile/visibility tile :visible))
                                    (assoc! acc pos (assoc tile :tile/entities ents))
                                    acc)
                                  acc))
                              (transient tiles)
                              by-pos))))))))

(defn tile-remap-transform
  "Returns a compositing transform that maps f over every [pos tile] pair.
  Useful for status effects such as hallucination or magical insight."
  [f]
  (fn [game-map]
    (update game-map :level/tiles
            (fn [tiles]
              (persistent!
               (reduce-kv (fn [acc pos tile]
                            (assoc! acc pos (f pos tile)))
                          (transient {})
                          tiles))))))

(defn update-memory
  "Merges currently visible tiles from a composited map into an actor's memory map."
  [memory composited-map]
  (persistent!
   (reduce-kv (fn [acc pos tile]
                (if (= :visible (:tile/visibility tile))
                  (assoc! acc pos (dissoc tile :tile/visibility :tile/entities))
                  acc))
              (transient (or memory {}))
              (:level/tiles composited-map))))

;; --- Copy-on-Write Tile Entities ---

(defn tile-entity-id
  "Returns the deterministic ECS entity ID for the tile at [x y] on level-id."
  [level-id [x y]]
  [:fairground/tile level-id x y])

(defn base-tile-entity
  "Constructs the default ECS entity map for a tile from the level's base map."
  [base-map pos]
  (when-let [tile (tile-at base-map pos)]
    (merge tile
           {:fairground/id (tile-entity-id (:level/id base-map) pos)
            :fairground/kind :tile
            :fairground/level (:level/id base-map)
            :fairground/pos pos})))

(defn tile-entity
  "Resolves the copy-on-write ECS entity for the tile at pos by merging
  any sparse mutations in world-store atop the level's base terrain."
  [world-store base-map pos]
  (when-let [base-ent (base-tile-entity base-map pos)]
    (if-let [overrides (store/entity world-store (:fairground/id base-ent))]
      (merge base-ent overrides)
      base-ent)))

(defn mutate-tile-tx
  "Produces sparse transaction operations mutating only the specified attributes
  of the tile entity at [x y] on level-id."
  [level-id pos attrs]
  (let [tid (tile-entity-id level-id pos)]
    (into [[:add tid :fairground/id tid]
           [:add tid :fairground/kind :tile]
           [:add tid :fairground/level level-id]
           [:add tid :fairground/pos pos]]
          (keep (fn [[k v]]
                  (when (some? v)
                    [:add tid k v])))
          attrs)))

(defn materialize-map
  "Applies all sparse tile-entity mutations from world-store onto base-map,
  producing the live reality map."
  [world-store base-map]
  (let [level-id (:level/id base-map)
        mutated-tiles (->> (store/entities world-store)
                           (filter (fn [ent]
                                     (and (= :tile (:fairground/kind ent))
                                          (= level-id (:fairground/level ent))
                                          (some? (:fairground/pos ent))))))]
    (if (empty? mutated-tiles)
      base-map
      (update base-map :level/tiles
              (fn [tiles]
                (reduce (fn [acc ent]
                          (let [pos (:fairground/pos ent)]
                            (if (contains? acc pos)
                              (update acc pos merge (dissoc ent
                                                            :fairground/id
                                                            :fairground/kind
                                                            :fairground/level
                                                            :fairground/pos))
                              acc)))
                        tiles
                        mutated-tiles))))))
