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

(defn- rooms-too-close?
  "Returns true if rooms a and b have fewer than 2 wall tiles separating them."
  [a b]
  (not (or (<= (+ (:x a) (:w a) 2) (:x b))
           (<= (+ (:x b) (:w b) 2) (:x a))
           (<= (+ (:y a) (:h a) 2) (:y b))
           (<= (+ (:y b) (:h b) 2) (:y a)))))

(defn- pos-in-room?
  [[px py] {:keys [x y w h]}]
  (and (<= x px) (< px (+ x w))
       (<= y py) (< py (+ y h))))

(defn- pos-in-any-room?
  [pos rooms]
  (boolean (some #(pos-in-room? pos %) rooms)))

(defn- room-clear-of-walkables?
  "Returns true if no tile inside candidate room or its 1-tile surrounding border is walkable."
  [tiles {:keys [x y w h]}]
  (not-any? (fn [pos]
              (:tile/walkable? (get tiles pos)))
            (for [rx (range (dec x) (+ x w 1))
                  ry (range (dec y) (+ y h 1))]
              [rx ry])))

(defn- carve-room
  [tiles {:keys [x y w h]}]
  (reduce (fn [acc pos]
            (assoc acc pos floor-tile))
          tiles
          (for [rx (range x (+ x w))
                ry (range y (+ y h))]
            [rx ry])))

(defn- tile-walkable-with-extra?
  [tiles extra-pos pos]
  (or (= pos extra-pos)
      (boolean (:tile/walkable? (get tiles pos)))))

(defn- creates-illegal-2x2?
  "Returns true if making pos (outside all rooms) walkable would complete any 2x2
  block of walkable tiles (preventing 2-wide corridors and corridors stuck to rooms)."
  [tiles extra-pos [x y]]
  (let [x (long x)
        y (long y)]
    (boolean
     (or (and (tile-walkable-with-extra? tiles extra-pos [(dec x) (dec y)])
              (tile-walkable-with-extra? tiles extra-pos [x (dec y)])
              (tile-walkable-with-extra? tiles extra-pos [(dec x) y]))
         (and (tile-walkable-with-extra? tiles extra-pos [x (dec y)])
              (tile-walkable-with-extra? tiles extra-pos [(inc x) (dec y)])
              (tile-walkable-with-extra? tiles extra-pos [(inc x) y]))
         (and (tile-walkable-with-extra? tiles extra-pos [(dec x) y])
              (tile-walkable-with-extra? tiles extra-pos [(dec x) (inc y)])
              (tile-walkable-with-extra? tiles extra-pos [x (inc y)]))
         (and (tile-walkable-with-extra? tiles extra-pos [(inc x) y])
              (tile-walkable-with-extra? tiles extra-pos [x (inc y)])
              (tile-walkable-with-extra? tiles extra-pos [(inc x) (inc y)]))))))

(defn- room-doorway-candidates
  "Returns legal perimeter doorway positions immediately outside room's walls."
  [tiles width height {:keys [x y w h]}]
  (let [candidates (concat (for [rx (range x (+ x w))] [rx (dec y)])
                           (for [rx (range x (+ x w))] [rx (+ y h)])
                           (for [ry (range y (+ y h))] [(dec x) ry])
                           (for [ry (range y (+ y h))] [(+ x w) ry]))]
    (vec
     (filter (fn [[px py :as pos]]
               (and (<= 1 px (- width 2))
                    (<= 1 py (- height 2))
                    (not (creates-illegal-2x2? tiles nil pos))))
             candidates))))

(defn- reconstruct-path
  [came-from end-pos]
  (loop [cur end-pos
         acc (list end-pos)]
    (if-let [prev (get came-from cur)]
      (recur prev (conj acc prev))
      (vec acc))))

(defn- find-clean-corridor
  "Finds a 1-tile-wide corridor path between room-a and room-b using Dijkstra's
  algorithm, forbidding any step that creates an illegal 2x2 walkable block."
  [tiles rooms width height room-a room-b]
  (let [starts (room-doorway-candidates tiles width height room-a)
        goals (set (room-doorway-candidates tiles width height room-b))]
    (when (and (seq starts) (seq goals))
      (let [init-queue (into (sorted-set)
                             (map-indexed (fn [idx pos] [0 idx pos nil]) starts))
            init-dist (into {} (map (fn [pos] [pos 0]) starts))]
        (loop [queue init-queue
               dist init-dist
               came-from {}
               seq-id (count starts)]
          (if (empty? queue)
            nil
            (let [[cost _ cur-pos prev-dir :as entry] (first queue)
                  rest-q (disj queue entry)]
              (if (contains? goals cur-pos)
                (reconstruct-path came-from cur-pos)
                (if (> cost (get dist cur-pos Long/MAX_VALUE))
                  (recur rest-q dist came-from seq-id)
                  (let [[cx cy] cur-pos
                        prev-pos (get came-from cur-pos)
                        nbrs [[(inc cx) cy :east]
                              [(dec cx) cy :west]
                              [cx (inc cy) :south]
                              [cx (dec cy) :north]]
                        {:keys [q d cf sid]}
                        (reduce
                         (fn [{:keys [q d cf sid] :as acc} [nx ny ndir]]
                           (let [npos [nx ny]]
                             (if (and (<= 1 nx (- width 2))
                                      (<= 1 ny (- height 2))
                                      (not= npos prev-pos)
                                      (not (pos-in-any-room? npos rooms))
                                      (not (creates-illegal-2x2? tiles cur-pos npos)))
                               (let [existing-floor? (:tile/walkable? (get tiles npos))
                                     step-cost (cond
                                                 existing-floor? 1
                                                 (or (nil? prev-dir) (= prev-dir ndir)) 3
                                                 :else 5)
                                     ncost (+ cost step-cost)]
                                 (if (< ncost (get d npos Long/MAX_VALUE))
                                   {:q (conj q [ncost sid npos ndir])
                                    :d (assoc d npos ncost)
                                    :cf (assoc cf npos cur-pos)
                                    :sid (inc sid)}
                                   acc))
                               acc)))
                         {:q rest-q :d dist :cf came-from :sid seq-id}
                         nbrs)]
                    (recur q d cf sid)))))))))))

(defn- carve-validated-corridor
  "Carves path into tiles, verifying sequentially that no illegal 2x2 walkable
  block is introduced. Returns updated tiles or nil if invalid."
  [tiles path]
  (reduce (fn [acc pos]
            (if (:tile/walkable? (get acc pos))
              acc
              (if (creates-illegal-2x2? acc nil pos)
                (reduced nil)
                (assoc acc pos floor-tile))))
          tiles
          path))

(defn- manhattan-dist
  [[x1 y1] [x2 y2]]
  (+ (Math/abs (long (- x1 x2)))
     (Math/abs (long (- y1 y2)))))

(defn- nearest-room
  [candidate rooms]
  (let [c-center (room-center candidate)]
    (apply min-key #(manhattan-dist c-center (room-center %)) rooms)))

(defn generate-rooms-dungeon
  "Deterministic ADOM-inspired room-and-corridor dungeon generator using the engine RNG.
  Guarantees rooms are separated by at least 2 wall tiles and all corridors are strictly
  1 tile wide without grazing room walls. Returns [level-map metadata next-rng]."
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
                               :default-tile wall-tile})
        eff-min-w (min min-room-size (max 3 (- width 2)))
        eff-min-h (min min-room-size (max 3 (- height 2)))
        eff-max-w (max eff-min-w (min max-room-size (- width 2)))
        eff-max-h (max eff-min-h (min max-room-size (- height 2)))]
    (loop [attempts 0
           rooms []
           tiles (:level/tiles base)
           cur-rng rng-state]
      (if (or (>= (count rooms) max-rooms) (>= attempts (* 8 max-rooms)))
        (let [rooms (if (empty? rooms)
                      [{:x 1 :y 1 :w eff-min-w :h eff-min-h}]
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
        (let [[w r1] (rng/next-range cur-rng eff-min-w eff-max-w)
              [h r2] (rng/next-range r1 eff-min-h eff-max-h)
              [x r3] (rng/next-range r2 1 (- width w 1))
              [y r4] (rng/next-range r3 1 (- height h 1))
              candidate {:x x :y y :w w :h h}]
          (if (or (some #(rooms-too-close? candidate %) rooms)
                  (not (room-clear-of-walkables? tiles candidate)))
            (recur (inc attempts) rooms tiles r4)
            (let [tiles-with-room (carve-room tiles candidate)
                  next-rooms (conj rooms candidate)]
              (if (empty? rooms)
                (recur (inc attempts) next-rooms tiles-with-room r4)
                (let [target-room (nearest-room candidate rooms)
                      path (find-clean-corridor tiles-with-room next-rooms width height target-room candidate)
                      carved (when path (carve-validated-corridor tiles-with-room path))]
                  (if carved
                    (recur (inc attempts) next-rooms carved r4)
                    (recur (inc attempts) rooms tiles r4)))))))))))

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
