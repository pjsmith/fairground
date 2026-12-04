(ns fairground.tui.input
  "Client-composed atomic command parser and InputPort for the in-process TUI."
  (:require [clojure.string :as str]
            [fairground.client.walk :as walk]
            [fairground.engine.core :as engine]
            [fairground.engine.ports :as ports])
  (:import [java.io BufferedReader]))

(def ^:private move-keys
  {"h" :west
   "a" :west
   "j" :south
   "s" :south
   "k" :north
   "w" :north
   "l" :east
   "d" :east
   "y" :nw
   "u" :ne
   "b" :sw
   "n" :se})

(defn- parse-indexed-item-id
  [s prefix inventory]
  (let [suffix (subs s (count prefix))]
    (if (str/blank? suffix)
      (:fairground/id (first inventory))
      (try
        (let [idx (dec (Integer/parseInt suffix))]
          (when (and (<= 0 idx) (< idx (count inventory)))
            (:fairground/id (nth inventory idx))))
        (catch NumberFormatException _
          nil)))))

(def ^:private walk-dir-aliases
  (merge move-keys
         {"left" :west
          "right" :east
          "up" :north
          "down" :south
          "north" :north
          "south" :south
          "east" :east
          "west" :west
          "nw" :nw
          "ne" :ne
          "sw" :sw
          "se" :se}))

(defn- parse-walk-dir
  [trimmed]
  (let [lower (str/lower-case trimmed)]
    (cond
      ;; e.g. "w left", "w h", "walk east"
      (or (str/starts-with? lower "w ")
          (str/starts-with? lower "walk "))
      (get walk-dir-aliases (str/trim (second (str/split lower #"\s+" 2))))

      ;; e.g. "Wh", "Wl", "Wj", "Wk"
      (and (= 2 (count trimmed))
           (= \W (first trimmed)))
      (get walk-dir-aliases (str/lower-case (subs trimmed 1)))

      :else nil)))

(defn parse-input
  "Parses a TUI input line into a client-composed atomic engine command
  (or {:tui/action ...} for host/client actions like :save, :walk, :dev-tools)."
  [raw-line view-model]
  (let [trimmed (str/trim (or raw-line ""))
        inventory (:inventory view-model)]
    (cond
      (str/blank? trimmed) nil
      (= trimmed "S") {:tui/action :save}
      (and (engine/dev-mode?) (or (= trimmed "~") (= trimmed "D"))) {:tui/action :dev-tools}
      (parse-walk-dir trimmed) {:tui/action :walk :dir (parse-walk-dir trimmed)}
      (= trimmed "q") {:command/type :quit}
      (or (= trimmed ".") (= trimmed "wait")) {:command/type :wait}
      (or (= trimmed "g") (= trimmed ",")) {:command/type :pickup}
      (= trimmed ">") {:command/type :descend}
      (= trimmed "<") {:command/type :ascend}
      (contains? move-keys trimmed) {:command/type :move :command/dir (get move-keys trimmed)}
      (or (str/starts-with? trimmed "e") (str/starts-with? trimmed "z"))
      (let [[head dir-tok] (str/split trimmed #"\s+" 2)
            prefix (subs head 0 1)
            dir (when dir-tok (get walk-dir-aliases (str/lower-case (str/trim dir-tok))))]
        (cond-> {:command/type :use
                 :command/item-id (parse-indexed-item-id head prefix inventory)}
          dir (assoc :command/dir dir)))
      (str/starts-with? trimmed "E") {:command/type :equip
                                      :command/item-id (parse-indexed-item-id trimmed "E" inventory)}
      (str/starts-with? trimmed "R") {:command/type :unequip
                                      :command/item-id (parse-indexed-item-id trimmed "R" inventory)}
      (str/starts-with? trimmed "x") {:command/type :drop
                                      :command/item-id (parse-indexed-item-id trimmed "x" inventory)}
      :else nil)))

(defn terminal-input
  "Creates an InputPort reading line-oriented commands from reader (defaults to *in*).
  Handles host-level :save, client-side ADOM :walk, and optional :dev-tools actions."
  [{:keys [reader out save-port save-id on-dev-tools] :or {save-id :quicksave}}]
  (let [rdr (or reader (BufferedReader. *in*))
        walk-atom (atom nil)]
    (reify ports/InputPort
      (next-command [_ game-state]
        (let [vm (engine/view-model game-state)]
          (loop []
            ;; If an ADOM walk is in progress, emit the next atomic :move or stop
            (if-let [ws @walk-atom]
              (if-let [{:keys [command walk-state]} (walk/next-walk-step vm ws {})]
                (do
                  (reset! walk-atom walk-state)
                  command)
                (do
                  (reset! walk-atom nil)
                  (recur)))
              (do
                (binding [*out* (or out *out*)]
                  (print "> ")
                  (flush))
                (if-let [line (.readLine ^BufferedReader rdr)]
                  (let [parsed (parse-input line vm)]
                    (cond
                      (nil? parsed)
                      (recur)

                      (= :walk (:tui/action parsed))
                      (let [ws (walk/start-walk vm (:dir parsed))]
                        (if-let [{:keys [command walk-state]} (walk/next-walk-step vm ws {})]
                          (do
                            (reset! walk-atom walk-state)
                            command)
                          (recur)))

                      (= :save (:tui/action parsed))
                      (do
                        (when save-port
                          (ports/save-game! save-port save-id (engine/export-replay game-state))
                          (binding [*out* (or out *out*)]
                            (println (str "Saved game to slot " (name save-id) "."))
                            (flush)))
                        (recur))

                      (= :dev-tools (:tui/action parsed))
                      (do
                        (let [msg (when on-dev-tools (on-dev-tools))]
                          (binding [*out* (or out *out*)]
                            (println (or msg "Dev tools unavailable."))
                            (flush)))
                        (recur))

                      :else
                      parsed))
                  nil)))))))))
