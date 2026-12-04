(ns fairground.engine.scheduler
  "ADOM-inspired variable-speed energy/tick scheduler.

  Every living actor on the active level accumulates energy proportional to its
  :fairground/speed each world tick until reaching action-threshold (1000).
  Every individual actor action commits one atomic tx in :world."
  (:refer-clojure :exclude []))

(def action-threshold 1000)
(def default-speed 100)

(def default-action-costs
  {:move 1000
   :attack 1000
   :wait 1000
   :pickup 500
   :drop 500
   :use 800
   :equip 500
   :unequip 500
   :descend 1000
   :ascend 1000
   :quit 0})

(defn action-cost
  "Returns the energy cost for command, allowing command or actor overrides."
  [command]
  (or (:command/cost command)
      (get default-action-costs (:command/type command) action-threshold)))

(defn- ticks-until-ready
  [actor]
  (let [energy (or (:fairground/energy actor) 0)
        speed (max 1 (or (:fairground/speed actor) default-speed))]
    (if (>= energy action-threshold)
      0
      (long (Math/ceil (/ (double (- action-threshold energy))
                          (double speed)))))))

(defn- pick-highest-energy
  [actors-with-energy]
  (->> actors-with-energy
       (sort-by (fn [{:keys [id energy]}]
                  [(- energy) (str id)]))
       first
       :id))

(defn next-ready-actor
  "Advances world ticks minimally until at least one actor reaches action-threshold.
  Returns nil if actors is empty, otherwise:
  {:actor-id uuid
   :ticks-elapsed non-neg-int
   :energy-updates {actor-id new-energy}}"
  [actors]
  (when (seq actors)
    (let [dt (reduce min (map ticks-until-ready actors))
          updated (mapv (fn [actor]
                          (let [id (:fairground/id actor)
                                energy (or (:fairground/energy actor) 0)
                                speed (max 1 (or (:fairground/speed actor) default-speed))]
                            {:id id
                             :energy (+ energy (* dt speed))}))
                        actors)]
      {:actor-id (pick-highest-energy updated)
       :ticks-elapsed dt
       :energy-updates (into {} (map (fn [{:keys [id energy]}] [id energy]) updated))})))

(defn spend-energy
  "Subtracts cost from energy."
  [energy cost]
  (- energy cost))
