(ns fairground.dev.logging
  "Verbose structured logging helpers for development mode."
  (:require [clojure.pprint :as pprint]))

(defonce ^:private log-atom
  (atom {:enabled? true
         :level :debug
         :entries []}))

(def ^:private level-order
  {:trace 0
   :debug 1
   :info 2
   :warn 3
   :error 4})

(defn set-level!
  "Sets the active dev log level (:trace, :debug, :info, :warn, :error)."
  [level]
  (swap! log-atom assoc :level level))

(defn set-enabled!
  "Enables or disables dev logging output."
  [enabled?]
  (swap! log-atom assoc :enabled? (boolean enabled?)))

(defn entries
  "Returns all captured dev log entries as data."
  []
  (:entries @log-atom))

(defn clear!
  "Clears captured dev log entries."
  []
  (swap! log-atom assoc :entries []))

(defn log!
  "Records a structured log entry and prints it when dev logging is enabled."
  [entry-level event data]
  (let [{:keys [enabled? level]} @log-atom
        entry {:timestamp (java.time.Instant/now)
               :level entry-level
               :event event
               :data data}]
    (swap! log-atom update :entries conj entry)
    (when (and enabled?
               (>= (get level-order entry-level 1)
                   (get level-order level 1)))
      (println (format "[%s] %s" (name entry-level) (name event)))
      (when (seq data)
        (pprint/pprint data)))
    entry))
