(ns fairground.engine.events
  "Declarative event/interceptor pipeline dispatched through a pure op registry.

  Entities, items, and statuses attach data-driven interceptors such as:
  {:on :before-damage
   :when {:event/element :fire}
   :op :cancel-event}

  New ops (including future sandboxed SCI script hooks) plug into the op registry
  without changing the engine core.")

(defn matches-when?
  "Returns true if event satisfies all key-value constraints in when-clause."
  [event when-clause]
  (if (empty? when-clause)
    true
    (every? (fn [[k expected]]
              (= expected (get event k)))
            when-clause)))

(def default-ops
  "Built-in pure interceptor op handlers: (fn [event interceptor] -> updated-event)."
  {:cancel-event
   (fn [event interceptor]
     (assoc event
            :event/cancelled? true
            :event/cancel-reason (or (:reason interceptor) :intercepted)))

   :modify-damage
   (fn [event {:keys [delta multiplier]}]
     (let [base (or (:event/damage event) 0)
           scaled (if multiplier
                    (long (Math/floor (* base (double multiplier))))
                    base)
           adjusted (if delta (+ scaled delta) scaled)]
       (assoc event :event/damage (max 0 adjusted))))

   :add-note
   (fn [event {:keys [note]}]
     (update event :event/notes (fnil conj []) note))

   :save-life
   (fn [event interceptor]
     (assoc event
            :event/cancelled? true
            :event/life-saved? true
            :event/saved-by-item (:source-item-id interceptor)))})

(defn run-interceptors
  "Applies matching declarative interceptors to a proposed event in order.
  Stops early if the event is cancelled."
  ([event interceptors]
   (run-interceptors event interceptors default-ops))
  ([event interceptors op-registry]
   (let [event-type (:event/type event)]
     (reduce (fn [ev {:keys [on op] when-clause :when :as interceptor}]
               (cond
                 (:event/cancelled? ev)
                 (reduced ev)

                 (and (= on event-type) (matches-when? ev when-clause))
                 (if-let [handler (get op-registry op)]
                   (handler ev interceptor)
                   (throw (ex-info "Unknown interceptor op"
                                   {:op op :interceptor interceptor})))

                 :else
                 ev))
             event
             interceptors))))

(defn collect-actor-interceptors
  "Collects all active interceptors from an actor and its equipped items,
  tagging item-sourced interceptors with :source-item-id."
  [world-store actor entity-fn]
  (let [own (or (:fairground/interceptors actor) [])
        equipped-ids (or (:fairground/equipped actor) [])
        item-interceptors (->> equipped-ids
                               (keep #(entity-fn world-store %))
                               (mapcat (fn [item]
                                         (map #(assoc % :source-item-id (:fairground/id item))
                                              (:fairground/interceptors item)))))]
    (vec (concat own item-interceptors))))
