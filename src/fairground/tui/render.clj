(ns fairground.tui.render
  "Pure ANSI/ASCII frame renderer and OutputPort for the in-process TUI."
  (:require [clojure.string :as str]
            [fairground.engine.core :as engine]
            [fairground.engine.ports :as ports]))

(def ^:private ansi-reset "\u001b[0m")
(def ^:private ansi-dim "\u001b[90m")
(def ^:private ansi-cyan "\u001b[96m")
(def ^:private ansi-red "\u001b[91m")
(def ^:private ansi-magenta "\u001b[95m")
(def ^:private ansi-yellow "\u001b[93m")
(def ^:private ansi-clear "\u001b[2J\u001b[H")

(defn- colorize
  [ansi? code s]
  (if ansi?
    (str code s ansi-reset)
    s))

(defn- tile->glyph
  [tile ansi?]
  (let [vis (:tile/visibility tile)
        ents (:tile/entities tile)]
    (cond
      (= :hidden vis)
      " "

      (and (= :visible vis) (seq ents))
      (let [player (first (filter :fairground/player? ents))
            npc (first (filter #(= :npc (:fairground/kind %)) ents))
            item (first (filter #(= :item (:fairground/kind %)) ents))]
        (cond
          player (colorize ansi? ansi-cyan "@")
          npc (let [ch (str (Character/toUpperCase ^char (first (or (:fairground/name npc) "M"))))]
                (colorize ansi? ansi-red ch))
          item (colorize ansi? ansi-magenta "!")
          :else "?"))

      :else
      (let [ch (case (:tile/type tile)
                 :wall "#"
                 :floor "."
                 :stairs-down ">"
                 :stairs-up "<"
                 " ")]
        (cond
          (= :remembered vis) (colorize ansi? ansi-dim ch)
          (#{:stairs-down :stairs-up} (:tile/type tile)) (colorize ansi? ansi-yellow ch)
          :else ch)))))

(defn- format-event
  [ev]
  (case (:event/type ev)
    :game-started "Welcome to Fairground! Explore the dungeon."
    :attack (format "Hit for %d damage (target HP: %d)."
                    (:event/damage ev) (:event/remaining-hp ev))
    :attack-cancelled (format "Attack negated (%s)." (name (or (:event/reason ev) :resisted)))
    :death "An actor falls!"
    :life-saved "Your amulet flares brightly and saves your life before crumbling to dust!"
    :pickup "Picked up an item."
    :drop "Dropped an item."
    :equip "Equipped an item."
    :unequip "Removed an equipped item."
    :use (format "Used %s." (or (:event/item-name ev) "an item"))
    :wand-exhausted "The wand crumbles to dust as its last charge is spent."
    :beam-fired (format "A beam of destruction tears %s!" (name (or (:event/dir ev) :forward)))
    :status-applied (if (= :hallucinating (:event/status ev))
                      "Whoa! Reality warps into swirling colors!"
                      (format "Gained status %s." (name (:event/status ev))))
    :heal (format "Healed %d HP (now %d)." (:event/amount ev) (:event/hp ev))
    :damage (format "Took %d damage (now %d HP)." (:event/amount ev) (:event/hp ev))
    :level-entered (format "Entered %s%s."
                           (name (:event/level ev))
                           (if (pos? (or (:event/catchup-ticks ev) 0))
                             (format " (%d ticks elapsed while away)" (:event/catchup-ticks ev))
                             ""))
    :quit "Farewell, adventurer."
    :dev/possess (format "Switched control to %s." (or (:event/target-name ev) "another actor"))
    :ignored (case (:event/reason ev)
               :nothing-to-pickup "Nothing here to pick up."
               :item-not-in-inventory "No such item in inventory."
               :item-not-wearable "You cannot wear that item."
               :item-not-equipped "That item is not equipped."
               :direction-required "Specify a direction (e.g. e1 east)."
               :no-stairs-down "No downward stairs here."
               :no-stairs-up "No upward stairs here."
               nil)
    nil))

(defn render-frame
  "Renders a pure-data view-model into a displayable multi-line TUI string."
  [view-model {:keys [ansi?] :or {ansi? true}}]
  (let [{:keys [turn tick level depth status seed player inventory events]
         game-map :map} view-model
        width (:level/width game-map)
        height (:level/height game-map)
        tiles (:level/tiles game-map)
        header (format "Fairground | Depth %d (%s) | HP: %d/%d | Turn: %d | Tick: %d | Seed: %s"
                       (or depth 1)
                       (name (or level :dungeon-1))
                       (or (:fairground/hp player) 0)
                       (or (:fairground/max-hp player) 0)
                       (or turn 0)
                       (or tick 0)
                       (subs (or seed "--------") 0 (min 8 (count (or seed "")))))
        border (apply str (repeat width "-"))
        map-rows (for [y (range height)]
                   (apply str
                          (for [x (range width)]
                            (tile->glyph (get tiles [x y]) ansi?))))
        inv-line (if (seq inventory)
                   (str "Inventory: "
                        (str/join ", "
                                  (map-indexed (fn [idx item]
                                                 (format "%d) %s"
                                                         (inc idx)
                                                         (:item/display-name item)))
                                               inventory)))
                   "Inventory: (empty)")
        messages (->> events
                      (keep format-event)
                      (take-last 3)
                      vec)
        msg-block (if (seq messages)
                    (str/join "\n" (map #(str "  * " %) messages))
                    "  * ...")
        status-banner (case status
                        :lost "\n*** YOU HAVE DIED! ***"
                        :won "\n*** VICTORY! ***"
                        :quit "\n*** GAME ENDED ***"
                        "")
        controls (str "Keys: [h/j/k/l or w/a/s/d] move | [w <dir>] walk | [y/u/b/n] diag | [.] wait | [g] get | [e/eN] use | [xN] drop | [>/<] stairs | [S] save | [q] quit"
                      (when (engine/dev-mode?)
                        " | [~] dev"))]
    (str header "\n"
         border "\n"
         (str/join "\n" map-rows) "\n"
         border "\n"
         inv-line "\n"
         "Log:\n" msg-block
         status-banner "\n"
         controls "\n")))

(defn terminal-output
  "Creates an OutputPort that renders frames to out (defaults to *out*)."
  [{:keys [ansi? out] :or {ansi? true}}]
  (reify ports/OutputPort
    (render! [_ view-model]
      (let [writer (or out *out*)
            frame (render-frame view-model {:ansi? ansi?})]
        (binding [*out* writer]
          (when ansi?
            (print ansi-clear))
          (print frame)
          (flush))
        frame))))
