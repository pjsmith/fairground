(ns fairground.engine.rng
  "Merkle-tree inspired deterministic RNG.

  Each turn:
  1. Verifies game-version and content-hash consistency.
  2. Seeds a pure functional SplitMix64 PRNG from the current turn seed.
  3. After turn logic completes, hashes the canonical game store state together
     with the previous seed to produce the next turn's seed."
  (:require [fairground.engine.store :as store])
  (:import [java.nio.charset StandardCharsets]
           [java.security MessageDigest]
           [java.util UUID]))

(defn sha256-hex
  "Returns the lowercase SHA-256 hex digest of string s."
  [^String s]
  (let [digest (MessageDigest/getInstance "SHA-256")
        bytes (.digest digest (.getBytes s StandardCharsets/UTF_8))
        sb (StringBuilder. (* 2 (alength bytes)))]
    (dotimes [i (alength bytes)]
      (.append sb (format "%02x" (bit-and 0xff (aget bytes i)))))
    (.toString sb)))

(defn- write-canonical!
  [^StringBuilder sb x]
  (cond
    (nil? x) (.append sb "nil")

    (map? x)
    (let [entries (sort-by first
                           (map (fn [[k v]]
                                  [(let [ksb (StringBuilder.)]
                                     (write-canonical! ksb k)
                                     (.toString ksb))
                                   v])
                                x))]
      (.append sb \{)
      (loop [rem entries
             first? true]
        (when (seq rem)
          (when-not first? (.append sb ", "))
          (let [[kstr v] (first rem)]
            (.append sb ^String kstr)
            (.append sb \space)
            (write-canonical! sb v))
          (recur (rest rem) false)))
      (.append sb \}))

    (set? x)
    (let [items (sort (map (fn [item]
                             (let [isb (StringBuilder.)]
                               (write-canonical! isb item)
                               (.toString isb)))
                           x))]
      (.append sb "#{")
      (loop [rem items
             first? true]
        (when (seq rem)
          (when-not first? (.append sb \space))
          (.append sb ^String (first rem))
          (recur (rest rem) false)))
      (.append sb \}))

    (vector? x)
    (do
      (.append sb \[)
      (let [n (count x)]
        (dotimes [i n]
          (when (pos? i) (.append sb \space))
          (write-canonical! sb (nth x i))))
      (.append sb \]))

    (sequential? x)
    (do
      (.append sb \()
      (loop [rem x
             first? true]
        (when (seq rem)
          (when-not first? (.append sb \space))
          (write-canonical! sb (first rem))
          (recur (rest rem) false)))
      (.append sb \)))

    :else
    (.append sb (pr-str x))))

(defn canonical-str
  "Produces a deterministic EDN-like string for Clojure data, sorting map keys
  and set elements so hashes are independent of collection iteration order."
  [x]
  (let [sb (StringBuilder.)]
    (write-canonical! sb x)
    (.toString sb)))

(defn- hex->long
  "Extracts a 64-bit signed long from the first 16 hex characters of a digest."
  [^String hex]
  (Long/parseUnsignedLong (subs hex 0 16) 16))

(defn- splitmix64-step
  "Pure SplitMix64 transition. Returns [output-long next-state-long]."
  [^long state]
  (let [next-state (unchecked-add state -7046029254386353131) ; 0x9e3779b97f4a7c15
        z next-state
        z (unchecked-multiply (bit-xor z (unsigned-bit-shift-right z 30))
                              -4658895280553007687) ; 0xbf58476d1ce4e5b9
        z (unchecked-multiply (bit-xor z (unsigned-bit-shift-right z 27))
                              -7723592293110705685) ; 0x94d049bb133111eb
        out (bit-xor z (unsigned-bit-shift-right z 31))]
    [out next-state]))

(defn init-rng
  "Initializes an RNG state map from an initial seed, game-version, and content-hash."
  [{:keys [seed game-version content-hash]}]
  (when (nil? seed)
    (throw (ex-info "RNG requires a non-nil :seed" {:seed seed})))
  (let [initial-seed (str seed)
        current-seed (sha256-hex (canonical-str {:initial-seed initial-seed
                                                 :game-version game-version
                                                 :content-hash content-hash}))]
    {:initial-seed initial-seed
     :current-seed current-seed
     :game-version game-version
     :content-hash content-hash
     :prng-state (hex->long current-seed)
     :draws 0}))

(defn verify-consistency!
  "Verifies that game-version and content-hash match the RNG's recorded values."
  [rng {:keys [game-version content-hash]}]
  (when (not= (:game-version rng) game-version)
    (throw (ex-info "Game version mismatch during RNG consistency check"
                    {:expected (:game-version rng)
                     :actual game-version})))
  (when (not= (:content-hash rng) content-hash)
    (throw (ex-info "Content hash mismatch during RNG consistency check"
                    {:expected (:content-hash rng)
                     :actual content-hash})))
  rng)

(defn begin-turn
  "Checks version/content consistency and seeds the turn PRNG from :current-seed."
  [rng context]
  (verify-consistency! rng context)
  (assoc rng
         :prng-state (hex->long (:current-seed rng))
         :draws 0))

(defn advance-seed
  "Hashes the canonical transaction delta for tx-id together with the previous seed,
  tx-id, game-version, and content-hash to derive the next action's seed in O(delta)."
  ([rng world-store]
   (advance-seed rng world-store (or (store/latest-tx world-store) 0)))
  ([rng world-store tx-id]
   (let [delta (store/canonical-tx-delta world-store tx-id)
         next-seed (sha256-hex (canonical-str {:prev-seed (:current-seed rng)
                                               :tx tx-id
                                               :game-version (:game-version rng)
                                               :content-hash (:content-hash rng)
                                               :delta delta}))]
     (assoc rng
            :current-seed next-seed
            :prng-state (hex->long next-seed)
            :draws 0))))

(defn next-long
  "Generates the next deterministic 64-bit long. Returns [value next-rng]."
  [rng]
  (let [[out next-state] (splitmix64-step (:prng-state rng))]
    [out (-> rng
             (assoc :prng-state next-state)
             (update :draws inc))]))

(defn next-int
  "Generates a deterministic integer in [0, bound). Returns [value next-rng]."
  [rng bound]
  (when-not (and (integer? bound) (pos? bound))
    (throw (ex-info "bound must be a positive integer" {:bound bound})))
  (let [[raw next-rng] (next-long rng)
        non-neg (bit-and raw Long/MAX_VALUE)]
    [(int (mod non-neg bound)) next-rng]))

(defn next-range
  "Generates a deterministic integer in [low, high] inclusive. Returns [value next-rng]."
  [rng low high]
  (when (> low high)
    (throw (ex-info "low must be <= high" {:low low :high high})))
  (let [[offset next-rng] (next-int rng (inc (- high low)))]
    [(+ low offset) next-rng]))

(defn next-double
  "Generates a deterministic double in [0.0, 1.0). Returns [value next-rng]."
  [rng]
  (let [[raw next-rng] (next-long rng)
        ;; Use top 53 bits for uniform IEEE-754 double precision
        mantissa (unsigned-bit-shift-right raw 11)]
    [(/ (double mantissa) (double (bit-shift-left 1 53))) next-rng]))

(defn next-choice
  "Selects a deterministic element from a non-empty collection. Returns [elem next-rng]."
  [rng coll]
  (let [v (vec coll)]
    (when (empty? v)
      (throw (ex-info "Cannot choose from an empty collection" {})))
    (let [[idx next-rng] (next-int rng (count v))]
      [(nth v idx) next-rng])))

(defn next-uuid
  "Generates a deterministic UUID from the RNG stream. Returns [uuid next-rng]."
  [rng]
  (let [[msb rng1] (next-long rng)
        [lsb rng2] (next-long rng1)]
    [(UUID. msb lsb) rng2]))
