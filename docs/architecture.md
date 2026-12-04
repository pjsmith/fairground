# Architecture

## What is Fairground for?

Fairground is a game engine designed for building turn-based roguelike games. The roguelike that most inspired me is ADOM.

## What does a Fairground game consist of?

A Fairground game consists of:

* The Fairground engine, which provides a game loop, command handling, random number generation, etc.
* A host server, which provides input, output, content management and save game persistence capabilities
* A suite of content, which includes entity definitions, scripts and rules, display assets, etc.
* An input client and output client.

The Fairground engine is a library and the server is an application importing the library. The Fairground engine has abstractions for input, output, content loading and management, and save game persistence. But the server implements these concrete capabilities.

The server, input client and output client might be one process, two processes (server and input/output) or three processes (server, input process, output process). Fairground is designed to support all these models.

## Inside the game engine

The game engine has several distinguishing features.

### ECS

Game entities are modeled using an entity-component system. A game entity is a map of data. It has various keys, including an identifier (a UUID for dynamic entities, or a deterministic ID for terrain tiles). Keys are namespaced, with an internal namespace (`:fairground/*`) identifying keys defined by the engine.

A 'component' is a key or combination of keys possessed by an entity.

Tiles and terrain elements are also treated as first-class entities in the ECS. Underneath the ECS abstraction, levels store a generated base terrain plus sparse mutations in the triple store (copy-on-write): unmodified tiles generate no datoms, and mutating a tile (opening a door, digging a wall, scorching a floor) transacts only the changed attributes for that tile entity.

### Temporal triple store

Persistence underneath the ECS is implemented using a triple store, with a temporal dimension. The triple store is similar in design to Datomic. It stores `(entity, attribute, value, transaction, added?)` tuples. An entity, attribute, value defines a fact. The transaction value `tx` models evolution of facts over time and increases monotonically.

The triple store is transactional. Game state updates are all applied or none are applied.

The triple store is also used for preferences, keymappings, and other mutable data relevant to the engine or the game. To keep game state isolated from client/user state, Fairground uses **multiple logical triple stores backed by a single physical store** (for example, `[:world run-id]` for a game run and `[:prefs profile-id]` for user preferences and keymappings):

* Only the `:world` logical store is hashed by the RNG or rewound during time-travel.
* The `:prefs` logical store persists across runs and maintains its own independent `tx` sequence, enabling undo/redo for preference and keybinding changes without affecting game state or RNG.

The triple store possesses an abstract surface area (protocols) in the engine so it can be backed by different types of physical back-end, e.g. in-memory, file-system, or a relational DB.

### Time, speed, and scheduling

Fairground models variable actor speed and action costs (inspired by ADOM) using an energy/tick scheduler. Each actor has a speed and energy balance, and each action has an energy cost.

* **`tx` (action transaction count):** Increments monotonically on every individual actor action (player or NPC), preserving strict player/NPC parity and allowing temporal inspection between rapid consecutive actions.
* **`:world/tick` (in-game clock):** Tracks elapsed game time separately from `tx`, governing spell durations, timed effects, hunger, weather, and off-level simulation.

When the player leaves a level (or travels across the overworld) and later returns, the engine runs **catch-up simulation** on that level based on the elapsed `:world/tick` since it was last active.

### Random numbers

The RNG in the game is inspired by Merkle trees (a hashed-delta hash chain). A game is seeded with a seed number or string. Before each action, the engine verifies consistency and seeds the action's PRNG from the current seed. After the action commits its atomic transaction to the `:world` store, the RNG hashes the previous seed, `tx`, game version, content hash, and the canonical transaction delta (only the datoms committed in that `tx`), and uses that hash as the new seed.

Hashing the transaction delta rather than the entire world database keeps every step $O(\text{delta})$ while cryptographically chaining the entire history of state transitions. Preferences and other non-`:world` logical stores are never hashed.

This means that the game is random but entirely deterministic, and any difference in commands that affect the game state (e.g. the player moving to a different square) will produce a different seed and hence different future outcomes.

Consistent results require that the game version be the same and the loaded content be the same. The RNG checks these for consistency before each action.

This has various implications:
* A game can be stored losslessly as a seed and a sequence of player commands. The game state can be reconstructed from this data (NPC actions are deterministically reproduced).
* A game state can be validated: there is no way to fake a high score, for instance.
* Save-scumming is not possible. You can't reload a save and try the same thing again and again until you get a good result. You'll always get the same result.
* Time-travel can be modeled in the game. The player character can go back in time and try something different. If they do exactly the same thing, the same thing will happen. But if they try something different, they'll create a different timeline.

### NPC, player, and client parity

NPCs and players are treated the same as one another. A player issues an atomic command and the game responds. NPCs also issue atomic commands through the same scheduler and command pipeline, and the game responds. There is no fundamental difference between the two other than the player having a broader range of actions, and the consequence of player actions possibly leading to the player dying or winning.

Commands are **client-composed and atomic**. Clients (TUI, GUI, web/HTMX, MCP agents) query perceived state from the engine, own their own UI modes (inventory grids, scrollable lists, targeting cursors), and send complete atomic commands to the engine. This keeps coupling between engine and client minimal.

### Map generation

The engine includes some standard map generation algorithms. Game content can include further map generation algorithms, but they are not required.

### Plugin content and rules

Content (story text, entity prototypes, rules, display assets, etc.) is kept completely separate from the game engine.

Content is distributed as a collection of EDN files and other resource files, loaded from a directory configured in the server.

Rules and effects start as **declarative EDN** paired with an **event/interceptor pipeline** (e.g. `:before-damage`, `:after-move`, `:on-drink`, `:before-item-damage`) dispatched through a pure op registry. This keeps content inspectable and hashable while allowing emergent interactions without hardcoding pairs in the engine, and provides a clean extension point to add sandboxed Clojure scripting (e.g. via SCI) later as a registered op.

### Perception, compositing, and zero-leak boundary

The game map is treated using an abstraction that starts with a base map representing reality, then stacks transforms atop that reality ('compositing') to present the map as it is understood by an actor: the player, an NPC, etc.

Transforms include:
* Line-of-sight and lighting/darkness filters
* Actor memory (the map might have changed, but the character doesn't know that an area out-of-sight has changed)
* Senses and insight (telepathy, detect monster/trap, see invisible, scent/noise trails)
* Status effects (hallucinations, blindness, or other distortions of reality)

The same reality-to-perception model extends to **items and entities** (e.g. unidentified items appearing as "bubbling ruby potion" with unknown B/U/C status until identified).

**Zero-leak guarantee:** The perception layer is a strict information boundary. The engine must never pass information to a client (or an NPC controller) that the actor does not know — hidden tiles, unidentified true item kinds, hidden traps, and unobserved stats are stripped before any view data leaves the engine.

Transforms are applied for both game logic calculations (NPCs) and display (clients).

### What is common to all games

The common features of all games built with Fairground are the features of classical roguelikes:

* Tile-based maps, split into levels, including an overworld
* Turn-based gameplay with variable actor speed, where actors issue atomic commands
* Random generation

## Reference implementations

Fairground includes two standard reference implementations.

The first is a fully in-process TUI implementation. The server, input client and output client are all in one process.

The second is a browser-based implementation. The server is a web server, which can be hosted locally or in the cloud, and the client is a web front-end, served from the same host or from another host. The reference implementation defaults to serving front-end code and assets from the same web server, but allows them to be served separately via configuration.

Both reference implementations include content containing: a randomized dungeon with basic levels, a handful of hostile monsters, and a player inventory.
