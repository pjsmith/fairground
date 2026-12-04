(ns fairground.engine.ports
  "Host server abstractions (protocols) for input, output, content loading, and save persistence.

  The Fairground engine depends only on these protocols; concrete servers (TUI, web, test harnesses)
  provide implementations."
  (:require [fairground.engine.rng :as rng]))

(defprotocol InputPort
  "Supplies commands for the player actor."
  (next-command [this game-state]
    "Returns the next command map for the player, or nil to pause/stop the loop."))

(defprotocol OutputPort
  "Receives rendered view models from the engine."
  (render! [this view-model]
    "Presents or records the pure-data view-model for the current turn."))

(defprotocol ContentPort
  "Loads plugin game content (entity prototypes, rules, story text, etc.) separately from the engine."
  (load-content [this]
    "Returns the loaded content data map.")
  (content-hash [this]
    "Returns a deterministic SHA-256 hex digest of the loaded content."))

(defprotocol SavePort
  "Persists and retrieves lossless save/replay data."
  (save-game! [this save-id save-data]
    "Persists save-data under save-id.")
  (load-game [this save-id]
    "Loads save-data for save-id, or nil if not found.")
  (list-saves [this]
    "Returns a collection of available save IDs."))

;; --- Lightweight in-memory / data-driven adapters (useful for hosts and tests) ---

(defn queue-input
  "Creates an InputPort backed by an atom holding a sequence of commands."
  [commands]
  (let [q (atom (vec commands))]
    (reify InputPort
      (next-command [_ _game-state]
        (let [[old _] (swap-vals! q (fn [v] (if (seq v) (subvec v 1) v)))]
          (first old))))))

(defn recording-output
  "Creates an OutputPort that records every rendered view-model into an atom.
  Access recorded frames via (:frames output) or (deref (:frames-atom output))."
  []
  (let [frames (atom [])]
    {:frames-atom frames
     :port (reify OutputPort
             (render! [_ view-model]
               (swap! frames conj view-model)
               view-model))}))

(defn map-content
  "Creates a ContentPort backed by an in-memory Clojure map."
  [content-map]
  (let [digest (rng/sha256-hex (rng/canonical-str content-map))]
    (reify ContentPort
      (load-content [_] content-map)
      (content-hash [_] digest))))

(defn memory-save-store
  "Creates an in-memory SavePort backed by an atom."
  []
  (let [saves (atom {})]
    (reify SavePort
      (save-game! [_ save-id save-data]
        (swap! saves assoc save-id save-data)
        save-id)
      (load-game [_ save-id]
        (get @saves save-id))
      (list-saves [_]
        (vec (sort (keys @saves)))))))
