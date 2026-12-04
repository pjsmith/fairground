(ns fairground.web.views
  "Semantic HTML + HTMX 4 views for the browser-based Fairground reference client.

  All rendered HTML derives strictly from the engine's zero-leak view-model."
  (:require [clojure.string :as str]
            [hiccup2.core :as h]))

(defn- join-origin
  [origin path]
  (if (str/blank? origin)
    path
    (str (str/replace origin #"/+$" "") path)))

(defn- tile-cell
  [tile]
  (let [vis (:tile/visibility tile)
        ents (:tile/entities tile)]
    (cond
      (= :hidden vis)
      [:span.tile.tile-hidden " "]

      (and (= :visible vis) (seq ents))
      (let [player (first (filter :fairground/player? ents))
            npc (first (filter #(= :npc (:fairground/kind %)) ents))
            item (first (filter #(= :item (:fairground/kind %)) ents))]
        (cond
          player [:span.tile.tile-player {:title (:fairground/name player)} "@"]
          npc (let [ch (str (Character/toUpperCase ^char (first (or (:fairground/name npc) "M"))))]
                [:span.tile.tile-npc {:title (:fairground/name npc)} ch])
          item [:span.tile.tile-item {:title (:item/display-name item)} "!"]
          :else [:span.tile.tile-visible "?"]))

      :else
      (let [tile-type (:tile/type tile)
            ch (case tile-type
                 :wall "#"
                 :floor "."
                 :stairs-down ">"
                 :stairs-up "<"
                 " ")
            cls (cond
                  (= :remembered vis) "tile tile-remembered"
                  (:tile/hallucinated? tile) "tile tile-hallucinated"
                  (#{:stairs-down :stairs-up} tile-type) "tile tile-stairs"
                  (= :wall tile-type) "tile tile-wall"
                  :else "tile tile-floor")]
        [:span {:class cls} ch]))))

(defn- format-event
  [ev]
  (case (:event/type ev)
    :game-started "Welcome to Fairground! Explore the dungeon."
    :attack (format "Hit for %d damage (target HP: %d)."
                    (:event/damage ev) (:event/remaining-hp ev))
    :attack-cancelled (format "Attack negated (%s)." (name (or (:event/reason ev) :resisted)))
    :death "An actor falls!"
    :life-saved "Your amulet flares brightly and saves your life before crumbling to dust!"
    :pickup "Picked up an item."
    :drop "Dropped an item."
    :equip "Equipped an item."
    :unequip "Removed an equipped item."
    :use (format "Used %s." (or (:event/item-name ev) "an item"))
    :wand-exhausted "The wand crumbles to dust as its last charge is spent."
    :beam-fired (format "A beam of destruction tears %s!" (name (or (:event/dir ev) :forward)))
    :status-applied (if (= :hallucinating (:event/status ev))
                      "Whoa! Reality warps into swirling colors!"
                      (format "Gained status %s." (name (:event/status ev))))
    :heal (format "Healed %d HP (now %d)." (:event/amount ev) (:event/hp ev))
    :damage (format "Took %d damage (now %d HP)." (:event/amount ev) (:event/hp ev))
    :level-entered (format "Entered %s%s."
                           (name (:event/level ev))
                           (if (pos? (or (:event/catchup-ticks ev) 0))
                             (format " (%d ticks elapsed while away)" (:event/catchup-ticks ev))
                             ""))
    :quit "Game session ended."
    :dev/possess (format "Switched control to %s." (or (:event/target-name ev) "another actor"))
    :ignored (case (:event/reason ev)
               :nothing-to-pickup "Nothing here to pick up."
               :item-not-in-inventory "No such item in inventory."
               :item-not-wearable "You cannot wear that item."
               :item-not-equipped "That item is not equipped."
               :direction-required "Choose a direction to fire that item."
               :no-stairs-down "No downward stairs here."
               :no-stairs-up "No upward stairs here."
               nil)
    nil))

(defn- cmd-button
  [api-origin label attrs]
  [:button (merge {:type "button"
                   :hx-post (join-origin api-origin "/game/command")
                   :hx-target "#game-viewport"
                   :hx-swap "outerHTML"}
                  attrs)
   label])

(defn viewport-fragment
  "Renders the swappable #game-viewport semantic HTML fragment from view-model."
  [view-model {:keys [api-origin saves notice] :or {api-origin "" saves []}}]
  (let [{:keys [turn tick level depth status seed player inventory events]
         game-map :map} view-model
        width (:level/width game-map)
        height (:level/height game-map)
        tiles (:level/tiles game-map)
        hp (or (:fairground/hp player) 0)
        max-hp (max 1 (or (:fairground/max-hp player) 1))
        short-seed (subs (or seed "--------") 0 (min 10 (count (or seed ""))))
        messages (->> events (keep format-event) (take-last 5) vec)]
    (str
     (h/html
      [:section#game-viewport {:data-api-origin api-origin
                               :data-status (name (or status :running))
                               :hx-get (join-origin api-origin "/game/state")
                               :hx-trigger "fairground:dev-changed from:body"
                               :hx-swap "outerHTML"}
       [:header.hud
        [:dl.stats
         [:div.stat [:dt "Depth"] [:dd (str (or depth 1) " (" (name (or level :dungeon-1)) ")")]]
         [:div.stat [:dt "HP"] [:dd [:meter {:min 0 :max max-hp :value hp} (str hp "/" max-hp)]
                                [:span.hp-text (str " " hp "/" max-hp)]]]
         [:div.stat [:dt "Turn"] [:dd (str (or turn 0))]]
         [:div.stat [:dt "Tick"] [:dd (str (or tick 0))]]
         [:div.stat [:dt "Seed"] [:dd [:code short-seed]]]]]

       [:div.notice-slot {:aria-live "polite"}
        (when notice
          [:p.notice {:role "status"} notice])]

       [:div.workspace
        [:article.map-panel {:aria-label "Dungeon map"}
         [:pre.dungeon-grid
          (for [y (range height)]
            [:div.map-row
             (for [x (range width)]
               (tile-cell (get tiles [x y])))])]
         (when (not= :running status)
           (let [new-run-link [:a.banner-link {:href (join-origin api-origin "/game/new")
                                               :hx-post (join-origin api-origin "/game/new")
                                               :hx-target "#game-viewport"
                                               :hx-swap "outerHTML"}
                               "Start a new run"]]
             [:div.status-overlay
              [:p.status-banner {:role "alert"}
               (case status
                 :lost [:span "You have died! " new-run-link " or load a save."]
                 :won [:span "Victory! " new-run-link "."]
                 :quit [:span "Session ended. " new-run-link " or load a save."]
                 (name status))]]))]

        [:aside.sidebar
         [:section.panel
          [:h2 "Controls"]
          [:nav.dpad {:aria-label "Movement controls"}
           (cmd-button api-origin "NW" {:hx-vals "{\"type\":\"move\",\"dir\":\"nw\"}" :data-key "y"})
           (cmd-button api-origin "N" {:hx-vals "{\"type\":\"move\",\"dir\":\"north\"}" :data-key "k"})
           (cmd-button api-origin "NE" {:hx-vals "{\"type\":\"move\",\"dir\":\"ne\"}" :data-key "u"})
           (cmd-button api-origin "W" {:hx-vals "{\"type\":\"move\",\"dir\":\"west\"}" :data-key "h"})
           (cmd-button api-origin "." {:hx-vals "{\"type\":\"wait\"}" :data-key "." :title "Wait"})
           (cmd-button api-origin "E" {:hx-vals "{\"type\":\"move\",\"dir\":\"east\"}" :data-key "l"})
           (cmd-button api-origin "SW" {:hx-vals "{\"type\":\"move\",\"dir\":\"sw\"}" :data-key "b"})
           (cmd-button api-origin "S" {:hx-vals "{\"type\":\"move\",\"dir\":\"south\"}" :data-key "j"})
           (cmd-button api-origin "SE" {:hx-vals "{\"type\":\"move\",\"dir\":\"se\"}" :data-key "n"})]
          [:div.action-row
           (cmd-button api-origin "Get (g)" {:hx-vals "{\"type\":\"pickup\"}" :data-key "g"})
           (cmd-button api-origin "Down (>)" {:hx-vals "{\"type\":\"descend\"}" :data-key ">"})
           (cmd-button api-origin "Up (<)" {:hx-vals "{\"type\":\"ascend\"}" :data-key "<"})]
          [:p.muted.walk-hint "Walk: Shift+dir or W then dir"]]

         [:section.panel
          [:h2 "Inventory"]
          (if (seq inventory)
            [:ul.inventory-list
             (for [item inventory]
               (let [iid (str (:fairground/id item))
                     charges (:item/charges item)
                     label (str (:item/display-name item)
                                (when (:item/equipped? item) " [worn]")
                                (when (some? charges) (str " (" charges ")")))
                     wearable? (:item/wearable? item)
                     equipped? (:item/equipped? item)
                     needs-dir? (:item/needs-dir? item)]
                 [:li.inv-item
                  [:span.inv-name label]
                  [:span.inv-actions
                   (cond
                     wearable?
                     (if equipped?
                       (cmd-button api-origin "Remove"
                                   {:hx-vals (str "{\"type\":\"unequip\",\"item-id\":\"" iid "\"}")})
                       (cmd-button api-origin "Wear"
                                   {:hx-vals (str "{\"type\":\"equip\",\"item-id\":\"" iid "\"}")}))

                     needs-dir?
                     [:span.zap-dirs
                      (cmd-button api-origin "N" {:hx-vals (str "{\"type\":\"use\",\"item-id\":\"" iid "\",\"dir\":\"north\"}") :title "Zap north"})
                      (cmd-button api-origin "S" {:hx-vals (str "{\"type\":\"use\",\"item-id\":\"" iid "\",\"dir\":\"south\"}") :title "Zap south"})
                      (cmd-button api-origin "W" {:hx-vals (str "{\"type\":\"use\",\"item-id\":\"" iid "\",\"dir\":\"west\"}") :title "Zap west"})
                      (cmd-button api-origin "E" {:hx-vals (str "{\"type\":\"use\",\"item-id\":\"" iid "\",\"dir\":\"east\"}") :title "Zap east"})]

                     :else
                     (cmd-button api-origin "Use"
                                 {:hx-vals (str "{\"type\":\"use\",\"item-id\":\"" iid "\"}")}))
                   (cmd-button api-origin "Drop"
                               {:hx-vals (str "{\"type\":\"drop\",\"item-id\":\"" iid "\"}")})]]))]
            [:p.muted "(empty)"])]

         [:section.panel
          [:h2 "Saves & New Run"]
          [:form.inline-form {:hx-post (join-origin api-origin "/game/save")
                              :hx-target "#game-viewport"
                              :hx-swap "outerHTML"}
           [:input {:type "text" :name "slot" :value "quicksave" :aria-label "Save slot"}]
           [:button {:type "submit"} "Save"]]
          (when (seq saves)
            [:ul.save-list
             (for [slot saves]
               [:li
                [:button {:type "button"
                          :hx-post (join-origin api-origin "/game/load")
                          :hx-vals (str "{\"slot\":\"" (name slot) "\"}")
                          :hx-target "#game-viewport"
                          :hx-swap "outerHTML"}
                 (str "Load " (name slot))]])])
          [:form.inline-form {:hx-post (join-origin api-origin "/game/new")
                              :hx-target "#game-viewport"
                              :hx-swap "outerHTML"}
           [:input {:type "text" :name "seed" :placeholder "Optional seed" :aria-label "New game seed"}]
           [:button {:type "submit"} "New Game"]]]]]

       [:section.panel.log-panel {:aria-label "Event log"}
        [:h2 "Log"]
        [:ul.event-log
         (if (seq messages)
           (for [m messages]
             [:li m])
           [:li.muted "..."])]]]))))

(defn index-page
  "Renders the full semantic HTML5 page with HTMX 4 and vanilla JS keyboard bindings."
  [view-model {:keys [asset-origin api-origin saves notice dev-mode?]
               :or {asset-origin "" api-origin "" saves [] dev-mode? false}}]
  (str
   "<!DOCTYPE html>\n"
   (h/html
    [:html {:lang "en"}
     [:head
      [:meta {:charset "utf-8"}]
      [:meta {:name "viewport" :content "width=device-width, initial-scale=1"}]
      [:title "Fairground — Roguelike Engine"]
      [:link {:rel "stylesheet" :href (join-origin asset-origin "/assets/style.css")}]
      [:script {:src "https://cdn.jsdelivr.net/npm/htmx.org@4/dist/htmx.min.js" :defer true}]
      [:script {:src (join-origin asset-origin "/assets/game.js") :defer true}]]
     [:body
      [:main.app-shell
       [:header.app-title
        [:h1 "Fairground"]
        [:p.subtitle "Deterministic Roguelike Engine · HTMX 4 Reference Client"]
        (when dev-mode?
          [:div.dev-toolbar
           [:button.dev-tools-btn {:type "button"
                                   :hx-get (join-origin api-origin "/dev/panel")
                                   :hx-target "#dev-drawer"
                                   :hx-swap "innerHTML"}
            "Dev Tools"]
           [:button.dev-tools-btn {:type "button"
                                   :hx-get (join-origin api-origin "/dev/content/panel")
                                   :hx-target "#dev-drawer"
                                   :hx-swap "innerHTML"}
            "Content Pack"]
           [:a.dev-tools-link {:href (join-origin api-origin "/dev")
                               :target "_blank"
                               :rel "noopener"}
            "Open /dev"]])]
       (h/raw (viewport-fragment view-model {:api-origin api-origin
                                             :saves saves
                                             :notice notice}))
       (when dev-mode?
         [:div#dev-drawer])]]])))
