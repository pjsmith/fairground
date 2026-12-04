(ns fairground.client.walk
  "ADOM-inspired 'walk until something happens' (auto-run) helper.

  Operates strictly on the engine's zero-leak view-model and emits ordinary
  atomic {:command/type :move :command/dir ...} commands, preserving client-composed
  command parity and lossless replay."
  (:require [fairground.engine.command :as cmd]))

(def ^:private cardinal-dirs
  [:north :south :east :west])

(defn- add-pos
  [[x y] [dx dy]]
  [(+ x dx) (+ y dy)])

(defn- walkable-in-view?
  [game-map pos]
  (let [tile (get-in game-map [:level/tiles pos])]
    (boolean (and tile
                  (= :visible (:tile/visibility tile))
                  (:tile/walkable? tile)))))

(defn- visible-npc?
  [game-map]
  (boolean
   (some (fn [[_ tile]]
           (and (= :visible (:tile/visibility tile))
                (some #(= :npc (:fairground/kind %)) (:tile/entities tile))))
         (:level/tiles game-map))))

(defn- interesting-tile?
  [game-map pos]
  (let [tile (get-in game-map [:level/tiles pos])]
    (boolean
     (or (#{:stairs-down :stairs-up} (:tile/type tile))
         (some #(= :item (:fairground/kind %)) (:tile/entities tile))))))

(defn- perpendicular-dirs
  [dir]
  (case dir
    (:north :south) [:east :west]
    (:east :west) [:north :south]
    []))

(defn- side-open-signature
  "Returns a vector of booleans indicating whether each perpendicular side of pos
  is walkable, used to detect doorways, corridor junctions, and room transitions."
  [game-map pos dir]
  (mapv (fn [side-dir]
          (walkable-in-view? game-map (add-pos pos (get cmd/direction-deltas side-dir))))
        (perpendicular-dirs dir)))

(defn- side-opened?
  "Returns true if any perpendicular side changed from blocked to walkable
  (e.g. reaching a corridor junction or entering a room)."
  [prev-sides cur-sides]
  (boolean
   (some (fn [[was-open? now-open?]]
           (and (not was-open?) now-open?))
         (map vector prev-sides cur-sides))))

(defn- cardinal-exits
  "Returns walkable cardinal [dir pos] pairs from cur-pos, excluding exclude-pos."
  [game-map cur-pos exclude-pos]
  (keep (fn [d]
          (let [p (add-pos cur-pos (get cmd/direction-deltas d))]
            (when (and (not= p exclude-pos)
                       (walkable-in-view? game-map p))
              [d p])))
        cardinal-dirs))

(defn start-walk
  "Initializes walk-mode state from the current view-model and desired direction."
  [view-model dir]
  (let [player (:player view-model)
        pos (:fairground/pos player)]
    {:dir dir
     :prev-pos nil
     :last-pos pos
     :start-hp (:fairground/hp player)
     :prev-sides (side-open-signature (:map view-model) pos dir)
     :steps 0}))

(defn next-walk-step
  "Determines the next atomic :move command for an active walk-mode session,
  or returns nil when the player should stop.

  Returns {:command {:command/type :move :command/dir next-dir}
           :walk-state updated-walk-state}
  or nil."
  [view-model {:keys [dir last-pos start-hp prev-sides steps] :as walk-state}
   {:keys [max-steps] :or {max-steps 100}}]
  (let [status (:status view-model)
        player (:player view-model)
        cur-pos (:fairground/pos player)
        cur-hp (:fairground/hp player)
        game-map (:map view-model)]
    (cond
      (not= :running status) nil
      (>= steps max-steps) nil
      (nil? (get cmd/direction-deltas dir)) nil

      ;; First step: always attempt moving in the requested direction
      (zero? steps)
      {:command {:command/type :move :command/dir dir}
       :walk-state (assoc walk-state
                          :prev-pos cur-pos
                          :last-pos cur-pos
                          :prev-sides (side-open-signature game-map cur-pos dir)
                          :steps 1)}

      ;; Stop if previous move didn't move us (wall, bump-attack, etc.)
      (= cur-pos last-pos) nil

      ;; Stop if we took damage, spotted a monster, or stepped onto stairs/item
      (< cur-hp start-hp) nil
      (visible-npc? game-map) nil
      (interesting-tile? game-map cur-pos) nil

      :else
      (let [forward-pos (add-pos cur-pos (get cmd/direction-deltas dir))
            forward-open? (walkable-in-view? game-map forward-pos)]
        (if forward-open?
          ;; Can continue straight: stop if a perpendicular passage opened (junction / room entry)
          (let [cur-sides (side-open-signature game-map cur-pos dir)]
            (if (and (seq cur-sides) (side-opened? prev-sides cur-sides))
              nil
              {:command {:command/type :move :command/dir dir}
               :walk-state (assoc walk-state
                                  :prev-pos last-pos
                                  :last-pos cur-pos
                                  :prev-sides cur-sides
                                  :steps (inc steps))}))
          ;; Blocked ahead: ADOM corner-turning rule — if there is exactly one other
          ;; cardinal exit besides where we came from, turn and keep going!
          (let [exits (vec (cardinal-exits game-map cur-pos last-pos))]
            (if (= 1 (count exits))
              (let [[new-dir _] (first exits)]
                {:command {:command/type :move :command/dir new-dir}
                 :walk-state (assoc walk-state
                                    :dir new-dir
                                    :prev-pos last-pos
                                    :last-pos cur-pos
                                    :prev-sides (side-open-signature game-map cur-pos new-dir)
                                    :steps (inc steps))})
              nil)))))))

(defn run-walk
  "Executes an ADOM-style walk in dir by repeatedly calling step-fn with atomic
  {:command/type :move ...} commands until something happens or max-steps is reached.
  Returns the final game-state."
  ([game-state dir view-model-fn step-fn]
   (run-walk game-state dir view-model-fn step-fn {:max-steps 100}))
  ([game-state dir view-model-fn step-fn opts]
   (loop [state game-state
          ws (start-walk (view-model-fn state) dir)]
     (if-let [{:keys [command walk-state]} (next-walk-step (view-model-fn state) ws opts)]
       (let [next-state (step-fn state command)]
         (recur next-state walk-state))
       state))))
