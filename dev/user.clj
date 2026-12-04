(ns user
  "Development entry point loaded automatically when using the :dev alias."
  (:require [clojure.pprint :as pprint]
            [fairground.dev.logging :as dev-log]))

(defn dump
  "Pretty-prints any data structure and returns it unchanged for pipeline inspection."
  [x]
  (pprint/pprint x)
  x)

(defn dev-log-entries
  "Returns captured dev log entries."
  []
  (dev-log/entries))

(defn clear-dev-logs!
  "Clears captured dev log entries."
  []
  (dev-log/clear!))

(comment
  (dev-log/log! :info :repl/ready {:message "Fairground dev REPL initialized"}))
