(ns user
  "Development entry point loaded automatically when using the :dev alias."
  (:require [clojure.pprint :as pprint]
            [clojure.test :as test]
            [fairground.dev.logging :as dev-log]))

(def ^:private test-namespaces
  '[fairground.engine.store-test
    fairground.engine.rng-test
    fairground.engine.map-test
    fairground.engine.combat-and-scheduler-test
    fairground.engine.perception-and-compositing-test
    fairground.engine.replay-and-errors-test
    fairground.engine.integration-test
    fairground.engine.mechanics-test
    fairground.engine.properties-test
    fairground.content.reference-content-test
    fairground.tui.tui-integration-test
    fairground.web.web-integration-test
    fairground.client.walk-test
    fairground.dev-tools-test])

(defn dump
  "Pretty-prints any data structure and returns it unchanged for pipeline inspection."
  [x]
  (pprint/pprint x)
  x)

(defn run-tests!
  "Reloads and runs all Fairground test namespaces in a warm REPL (zero JVM startup cost).
  Pass :fast? true to skip generative property tests for instant feedback."
  ([]
   (run-tests! {}))
  ([{:keys [fast?] :or {fast? false}}]
   (let [nses (if fast?
                (remove #(= % 'fairground.engine.properties-test) test-namespaces)
                test-namespaces)]
     (doseq [ns-sym nses]
       (require ns-sym :reload))
     (apply test/run-tests nses))))

(defn dev-log-entries
  "Returns captured dev log entries."
  []
  (dev-log/entries))

(defn clear-dev-logs!
  "Clears captured dev log entries."
  []
  (dev-log/clear!))

(comment
  (dev-log/log! :info :repl/ready {:message "Fairground dev REPL initialized"})
  (run-tests!)
  (run-tests! {:fast? true}))
