# Architecture

## What is Fairground for?

Fairground is a game engine designed for building turn-based roguelike games. The roguelike that most inspired me is ADOM.

## What does a Fairground game consist of?

A Fairground game consists of:

* The Fairground engine, which provides a game loop, command handling, random number generation, etc.
* A host server, which provides input, output, content management and save game persistence capabilities
* A suite of content, which includes entity definitions, scripts and rules, display assets, etc..
* An input client and output client.

The Fairground engine is a library and the server is an application importing the library. The Fairground engine has abstractions for input, output, content loading and management, and save game persistence. But the server implements these concrete capabilities.

The server, input client and output client might be one process, two processes (server and input/output) or three processes (server, input process, output process). Fairground is designed to support all these models.

## Inside the game engine

The game engine has several distinguishing features.

### ECS

Game entities are modeled using a entity-component system. A game entity is a map of data. It has various keys, including a UUID, which identifies the entity. Keys are namespaced, with an internal namespace identifying keys defined by the engine.

A 'component' is a key or combination of keys possessed by an entity

### Temporal triple store

Persistence underneath the ECS is implemented using a triple store, with a temporal dimension. The triple store is similar in design to Datomic. It stores (entity, attribute, value, transaction) tuples. An entity, attribute, value defines a fact. The transaction value models evolution of facts over time. The transaction value is the turn count, because that increases monotonically and characterises time in the engine.

The triple store is transactional. Game state updates are all applied or none are applied.

The triple store is also used for preferences, keymappings, and any other mutable data relevant to the engine or the game.

The triple store should possess an abstract surface area (e.g. a protocol) in the engine and it should be possible to back it with different types of back-end, e.g. in-memory, file-system, or backed with a relational DB.

### Random numbers

The RNG in the game is inspired by Merkle trees. A game is seeded with a seed number or string. Each turn, the game seeds the RNG, performs all the game logic of the turn including any random number generation, then the random number generator hashes the state of the game database (the game data in the triple store) and the previous seed, and uses that hash as the new seed.

This means that the game is random but entirely deterministic, and any difference in commands that affect the game state (e.g. the player moving to a different square) will produce a different seed and hence different future outcomes.

Consistent results require that the game version be the same and the loaded content be the same. The RNG checks these for consistency at each turn.

This has various implications.
* A game can be stored losslessly as a seed, and a sequence of user commands. The game state can be reconstructed from this data.
* A game state can be validated: there is no way to fake a high score, for instance.
* Save-scumming is not possible. You can't reload a save and try the same thing again and again until you get a good result. You'll always get the same result. 
* Time-travel can be modeled in the game. The player character can go back in time and try something different. If they do exactly the same thing, the same thing will happen. But if they try something different, they'll create a different timeline.

### NPC and player parity

NPCs and players are treated the same as one another. A player issues a command and the game responds. NPCs also issue commands and the game responds. There should be no fundamental difference between the two other than the player having a broader range of actions, and the consequence of player actions possibly leading to the player dying or winning.

### Map generation

The engine includes some standard map generation algorithms. Game content can include further map generation algorithms but they are not required.

### Plugin content

Content (story text, entity prototypes, etc.) is kept completely separate from the game engine.

Content is distributed as a collection of EDN files and other resource files. They are loaded from a directory configured in the server.

### Map compositing

The game map is treated using an abstraction that starts with a base map representing reality, then stacks transforms atop that reality ('compositing'), to present the map as it is understood by an actor: the player, an NPC, etc.

Transforms might include: filters to represent line-of-sight, transforms representing an actor's memory (the map might have changed, but the character doesn't know that an area out-of-sight has changed), spells causing hallucinations or other distortions of reality, spells providing insight beyond normal, etc.

Transforms are applied for game logic calculations, and for display. 

### What is common to all games

The common features of all games built with Fairground are the features of classical roguelikes:

* Tile-based maps, split into levels, including an overworld
* Turn-based gameplay, where a player issues a command each turn
* Random generation

## Reference implementations

Fairground includes two standard reference implementations.

The first is a fully in-process TUI implementation. The server, input client and output client are all in one process.

The second is a browser-based implementation. The server is a web server, which can be hosted locally or in the cloud, and the client is a web front-end, served from the same host or from another host. The reference implementation defaults to serving front-end code and assets from the same web server, but allows them to be served separately via configuration.

Both reference implementations include content containing: a randomized dungeon with basic levels, a handful of hostile monsters, and a player inventory.
