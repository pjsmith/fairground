(ns fairground.dev.web
  "Shared HTMX 4 Dev Tools UI and embedded HTTP server for both Web (:dev:web)
  and TUI (:dev:tui) hosts."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.pprint :as pprint]
            [clojure.string :as str]
            [fairground.dev.logging :as dev-log]
            [fairground.dev.tools :as dev-tools]
            [fairground.engine.core :as engine]
            [hiccup2.core :as h]
            [org.httpkit.server :as http-kit])
  (:import [java.net URLDecoder]
           [java.nio.charset StandardCharsets]
           [java.util UUID]))

(defn- parse-form-body
  [body]
  (let [s (cond
            (nil? body) ""
            (string? body) body
            :else (slurp body))]
    (if (str/blank? s)
      {}
      (into {}
            (keep (fn [pair]
                    (let [[k v] (str/split pair #"=" 2)
                          ^String k-str k
                          ^String v-str (or v "")]
                      (when-not (str/blank? k-str)
                        [(URLDecoder/decode k-str StandardCharsets/UTF_8)
                         (URLDecoder/decode v-str StandardCharsets/UTF_8)]))))
            (str/split s #"&")))))

(defn parse-entity-id
  "Parses a string entity ID from a dev form into a UUID, keyword, or EDN value."
  [s]
  (let [trimmed (str/trim (or s ""))]
    (when-not (str/blank? trimmed)
      (try
        (UUID/fromString trimmed)
        (catch IllegalArgumentException _
          (edn/read-string trimmed))))))

(def ^:private known-dev-attributes
  [:fairground/hp
   :fairground/max-hp
   :fairground/attack
   :fairground/speed
   :fairground/energy
   :fairground/pos
   :fairground/vision-radius
   :fairground/alive?
   :fairground/blocks?
   :fairground/blind?
   :fairground/invisible?
   :fairground/see-invisible?
   :fairground/detect-traps?
   :fairground/known-item-kinds
   :item/identified?
   :item/buc
   :item/buc-known?
   :item/true-kind
   :item/true-name
   :item/unidentified-name])

(defn- entity-dom-id
  [eid]
  (str "dev-entity-" (str/replace (str eid) #"[^a-zA-Z0-9_-]" "_")))

(defn- map-cell-dom-id
  [[x y]]
  (str "dev-map-cell-" x "-" y))

(defn- pretty-edn-str
  [data]
  (str/trim-newline (with-out-str (pprint/pprint data))))

(defn- edn-toggle
  "Renders an EDN value with a client-side Compact/Pretty toggle button."
  [data]
  [:div.edn-box {:data-edn-mode "compact"}
   [:button.edn-toggle-btn {:type "button"
                            :data-edn-toggle "true"
                            :title "Toggle pretty-printed EDN"}
    "Pretty"]
   [:code.edn-compact (pr-str data)]
   [:pre.edn-pretty {:hidden true} (pretty-edn-str data)]])

(defn- dev-tabs
  [active-tab]
  [:nav.dev-tabs {:aria-label "Dev Tools Views"}
   [:button {:type "button"
             :class (if (= active-tab :world) "dev-tab dev-tab-active" "dev-tab")
             :hx-get "/dev/panel"
             :hx-target "#dev-tools-panel"
             :hx-swap "outerHTML"}
    "World Inspector"]
   [:button {:type "button"
             :class (if (= active-tab :content) "dev-tab dev-tab-active" "dev-tab")
             :hx-get "/dev/content/panel"
             :hx-target "#dev-tools-panel"
             :hx-swap "outerHTML"}
    "Content Pack"]
   [:a.dev-tools-link {:href "/dev/content" :target "_blank" :rel "noopener"}
    "Open /dev/content"]])

(def ^:private dev-tools-js
  "if (!window.__fgDevToolsBound) {
     window.__fgDevToolsBound = true;
     const clearHighlights = () => {
       document.querySelectorAll('.tile-highlight').forEach((el) => el.classList.remove('tile-highlight'));
       document.querySelectorAll('.dev-row-highlight').forEach((el) => el.classList.remove('dev-row-highlight'));
     };
     const selectEntityInEditor = (eid) => {
       const sel = document.getElementById('dev-edit-entity');
       if (sel && eid) {
         sel.value = eid;
       }
     };
     document.addEventListener('mouseover', (e) => {
       const cell = e.target.closest('#dev-tools-panel [data-pos]');
       if (!cell) return;
       const readout = document.getElementById('dev-map-coords');
       if (readout) {
         readout.textContent = cell.title || ('[' + cell.dataset.x + ', ' + cell.dataset.y + ']');
       }
     });
     document.addEventListener('mouseleave', (e) => {
       if (e.target && e.target.matches && e.target.matches('#dev-tools-panel .dungeon-grid')) {
         const readout = document.getElementById('dev-map-coords');
         const active = document.querySelector('#dev-tools-panel .tile-highlight');
         if (readout) {
           readout.textContent = active ? active.title : 'Hover map for coords';
         }
       }
     }, true);
     document.addEventListener('click', (e) => {
       const ednBtn = e.target.closest('#dev-tools-panel [data-edn-toggle]');
       if (ednBtn) {
         const box = ednBtn.closest('.edn-box');
         if (!box) return;
         const isPretty = box.dataset.ednMode === 'pretty';
         box.dataset.ednMode = isPretty ? 'compact' : 'pretty';
         const compactEl = box.querySelector('.edn-compact');
         const prettyEl = box.querySelector('.edn-pretty');
         if (compactEl) compactEl.hidden = !isPretty;
         if (prettyEl) prettyEl.hidden = isPretty;
         ednBtn.textContent = isPretty ? 'Pretty' : 'Compact';
         return;
       }
       const idLink = e.target.closest('#dev-tools-panel .dev-id-link');
       if (idLink) {
         e.preventDefault();
         clearHighlights();
         const row = idLink.closest('tr');
         if (row) row.classList.add('dev-row-highlight');
         selectEntityInEditor(idLink.dataset.entityId);
         const pos = idLink.dataset.highlightPos;
         if (pos) {
           const [x, y] = pos.split(',');
           const cell = document.getElementById('dev-map-cell-' + x + '-' + y);
           if (cell) {
             cell.classList.add('tile-highlight');
             cell.scrollIntoView({ behavior: 'smooth', block: 'center', inline: 'center' });
             const readout = document.getElementById('dev-map-coords');
             if (readout) readout.textContent = cell.title;
           }
         }
         return;
       }
       const tileLink = e.target.closest('#dev-tools-panel .tile-link');
       if (tileLink) {
         e.preventDefault();
         clearHighlights();
         tileLink.classList.add('tile-highlight');
         const eid = tileLink.dataset.entityId;
         selectEntityInEditor(eid);
         const href = tileLink.getAttribute('href');
         const targetId = href && href.startsWith('#') ? href.slice(1) : null;
         const row = targetId ? document.getElementById(targetId) : null;
         if (row) {
           row.classList.add('dev-row-highlight');
           row.scrollIntoView({ behavior: 'smooth', block: 'center' });
         }
       }
     });
   }")

(defn- omniscient-tile-cell
  [[x y] tile ents]
  (let [player (first (filter :fairground/player? ents))
        npc (first (filter #(= :npc (:fairground/kind %)) ents))
        item (first (filter #(= :item (:fairground/kind %)) ents))
        trap (:tile/trap tile)
        prefix (str "[" x ", " y "] ")
        base-attrs {:id (map-cell-dom-id [x y])
                    :data-x x
                    :data-y y
                    :data-pos (str x "," y)}]
    (cond
      player
      (let [eid (:fairground/id player)]
        [:a.tile.tile-link.tile-player
         (assoc base-attrs
                :href (str "#" (entity-dom-id eid))
                :data-entity-id (str eid)
                :title (str prefix "Player: " (:fairground/name player)
                            " HP " (:fairground/hp player)))
         "@"])

      npc
      (let [eid (:fairground/id npc)
            ch (str (Character/toUpperCase ^char (first (or (:fairground/name npc) "M"))))]
        [:a.tile.tile-link.tile-npc
         (assoc base-attrs
                :href (str "#" (entity-dom-id eid))
                :data-entity-id (str eid)
                :title (str prefix (:fairground/name npc)
                            (when (:fairground/invisible? npc) " [INVISIBLE]")
                            " HP " (:fairground/hp npc)
                            " Spd " (:fairground/speed npc)))
         ch])

      item
      (let [eid (:fairground/id item)]
        [:a.tile.tile-link.tile-item
         (assoc base-attrs
                :href (str "#" (entity-dom-id eid))
                :data-entity-id (str eid)
                :title (str prefix (or (:item/true-name item) (:item/true-kind item))
                            " (" (:item/unidentified-name item) ", "
                            (name (or (:item/buc item) :uncursed)) ")"))
         "!"])

      trap
      [:span.tile.tile-stairs
       (assoc base-attrs
              :title (str prefix "Trap: " (:trap/type trap)
                          (when (:trap/hidden? trap) " [hidden]")))
       "^"]

      :else
      (case (:tile/type tile)
        :wall [:span.tile.tile-wall (assoc base-attrs :title (str prefix "Wall")) "#"]
        :floor [:span.tile.tile-floor (assoc base-attrs :title (str prefix "Floor")) "."]
        :stairs-down [:span.tile.tile-stairs (assoc base-attrs :title (str prefix "Stairs down")) ">"]
        :stairs-up [:span.tile.tile-stairs (assoc base-attrs :title (str prefix "Stairs up")) "<"]
        [:span.tile (assoc base-attrs :title (str prefix "Unknown")) "?"]))))

(defn- collect-attribute-options
  [all-entities]
  (->> (concat known-dev-attributes (mapcat keys all-entities))
       (filter keyword?)
       distinct
       (sort-by str)
       vec))

(defn dev-panel-fragment
  "Renders the swappable #dev-tools-panel semantic HTML + HTMX 4 fragment."
  [game-state {:keys [notice]}]
  (let [{:keys [meta level-map level-entities all-entities appearance-truth logs]}
        (dev-tools/omniscient-snapshot game-state)
        active-level (:level meta)
        width (:level/width level-map)
        height (:level/height level-map)
        tiles (:level/tiles level-map)
        by-pos (group-by :fairground/pos level-entities)
        attr-options (collect-attribute-options all-entities)
        short-seed (subs (or (:seed meta) "") 0 (min 12 (count (or (:seed meta) ""))))]
    (str
     (h/html
      [:section#dev-tools-panel.dev-panel {:hx-get "/dev/panel"
                                           :hx-trigger "fairground:world-changed from:body"
                                           :hx-swap "outerHTML"}
       [:header.dev-header
        [:h2 "Fairground Dev Tools"]
        (when (:dev-tainted? meta)
          [:span.dev-badge "DEV TAINTED (Merkle-logged)"])
        (dev-tabs :world)
        [:div.dev-actions
         [:button {:type "button"
                   :hx-post "/dev/command"
                   :hx-vals "{\"type\":\"dev/identify-all\"}"
                   :hx-target "#dev-tools-panel"
                   :hx-swap "outerHTML"}
          "Identify All Items"]
         [:button {:type "button"
                   :hx-post "/dev/command"
                   :hx-vals "{\"type\":\"dev/heal\"}"
                   :hx-target "#dev-tools-panel"
                   :hx-swap "outerHTML"}
          "Full Heal"]
         [:button {:type "button"
                   :hx-get "/dev/panel"
                   :hx-target "#dev-tools-panel"
                   :hx-swap "outerHTML"}
          "Refresh"]]]

       (when notice
         [:p.notice {:role "status"} notice])

       [:dl.stats.dev-meta
        [:div.stat [:dt "Version"] [:dd [:code (:version meta)]]]
        [:div.stat [:dt "Content"] [:dd [:code (subs (or (:content-hash meta) "") 0 10)]]]
        [:div.stat [:dt "Turn/Tx/Tick"] [:dd (str (:turn meta) " / " (:tx meta) " / " (:tick meta))]]
        [:div.stat [:dt "Seed"] [:dd [:code short-seed]]]]

       [:div.dev-grid
        [:section.panel
         [:div.dev-map-header
          [:h3 "Omniscient Reality Map (" (name active-level) ")"]
          [:div#dev-map-coords.dev-coords "Hover map for coords"]]
         [:pre.dungeon-grid
          (for [y (range height)]
            [:div.map-row
             (for [x (range width)]
               (omniscient-tile-cell [x y] (get tiles [x y]) (get by-pos [x y])))])]]

        [:section.panel
         [:h3 "Item Appearance Truth"]
         (if (seq appearance-truth)
           [:table.dev-table
            [:thead [:tr [:th "Appearance"] [:th "True Name"] [:th "Kind"] [:th "Mode"]]]
            [:tbody
             (for [{:keys [appearance true-name true-kind fixed?]} appearance-truth]
               [:tr
                [:td appearance]
                [:td true-name]
                [:td [:code (pr-str true-kind)]]
                [:td (if fixed? "fixed" "randomized")]])]]
           [:p.muted "No item appearances in this run."])]]

       [:section.panel
        [:h3 "Edit Entity Property (Merkle-Chained :dev/set-attr)"]
        [:form.inline-form {:hx-post "/dev/command"
                            :hx-target "#dev-tools-panel"
                            :hx-swap "outerHTML"}
         [:input {:type "hidden" :name "type" :value "dev/set-attr"}]
         [:select#dev-edit-entity {:name "entity" :aria-label "Entity"}
          (for [ent all-entities]
            (let [eid (:fairground/id ent)
                  label (str (name (or (:fairground/kind ent) :entity))
                             " - "
                             (or (:fairground/name ent) (:item/true-name ent) (pr-str eid)))]
              [:option {:value (str eid)} label]))]
         [:input#dev-edit-attr {:type "text"
                                :name "attr"
                                :list "dev-attr-options"
                                :autocomplete "off"
                                :placeholder ":fairground/hp"
                                :value ":fairground/hp"
                                :aria-label "Attribute"}]
         [:datalist#dev-attr-options
          (for [attr-kw attr-options]
            [:option {:value (pr-str attr-kw)}])]
         [:input#dev-edit-value {:type "text" :name "value" :placeholder "99" :aria-label "EDN value"}]
         [:button {:type "submit"} "Apply"]]

        [:h3 "All World Entities (" (count all-entities) ")"]
        [:table.dev-table
         [:thead [:tr [:th "ID"] [:th "Kind"] [:th "Name"] [:th "Control"] [:th "Pos"] [:th "HP"] [:th "Speed"] [:th "Attributes"]]]
         [:tbody
          (for [ent all-entities]
            (let [eid (:fairground/id ent)
                  pos (:fairground/pos ent)
                  is-player? (boolean (:fairground/player? ent))
                  can-possess? (and (:fairground/actor? ent)
                                    (:fairground/alive? ent)
                                    (not is-player?))
                  on-active-map? (and (vector? pos)
                                      (= 2 (count pos))
                                      (or (= active-level (:fairground/level ent))
                                          (= :tile (:fairground/kind ent))))]
              [:tr {:id (entity-dom-id eid)
                    :data-entity-id (str eid)}
               [:td
                (if on-active-map?
                  (let [[px py] pos]
                    [:a.dev-id-link {:href (str "#" (map-cell-dom-id pos))
                                     :data-highlight-pos (str px "," py)
                                     :data-entity-id (str eid)
                                     :title (str "Highlight at [" px ", " py "] on map")}
                     [:code (str eid)]])
                  [:a.dev-id-link {:href "#dev-edit-entity"
                                   :data-entity-id (str eid)
                                   :title "Select in property editor"}
                   [:code (str eid)]])]
               [:td (pr-str (:fairground/kind ent))]
               [:td (or (:fairground/name ent) (:item/true-name ent) (:item/unidentified-name ent) "-")]
               [:td
                (cond
                  is-player?
                  [:span.dev-playing-badge "Playing"]

                  can-possess?
                  [:a.dev-possess-link {:href "#"
                                        :hx-post "/dev/command"
                                        :hx-vals (str "{\"type\":\"dev/possess\",\"entity\":\"" (str eid) "\"}")
                                        :hx-target "#dev-tools-panel"
                                        :hx-swap "outerHTML"
                                        :title (str "Switch control to " (or (:fairground/name ent) eid))}
                   "Play as"]

                  :else "-")]
               [:td (pr-str pos)]
               [:td (if (:fairground/hp ent)
                      (str (:fairground/hp ent) "/" (:fairground/max-hp ent))
                      "-")]
               [:td (or (:fairground/speed ent) "-")]
               [:td (edn-toggle (dissoc ent :fairground/memory :fairground/id))]]))]]]

       [:section.panel
        [:div.dev-log-header
         [:h3 "Verbose Dev Log (" (count logs) ")"]
         [:button {:type "button"
                   :hx-post "/dev/logs/clear"
                   :hx-target "#dev-tools-panel"
                   :hx-swap "outerHTML"}
          "Clear Logs"]]
        [:ul.dev-logs
         (if (seq logs)
           (for [{:keys [timestamp level event data]} (reverse logs)]
             [:li
              [:span.log-time (str timestamp)]
              " "
              [:strong (str "[" (name level) "] " (name event))]
              " "
              (edn-toggle data)])
           [:li.muted "No log entries captured yet."])]]
       [:script (h/raw dev-tools-js)]]))))

(defn dev-content-fragment
  "Renders the Content Pack Browser inside #dev-tools-panel so it can be toggled
  seamlessly alongside the game or opened standalone at /dev/content."
  [game-state]
  (let [content (or (:engine/content game-state) {})
        c-hash (:engine/content-hash game-state)
        npcs (or (:npcs content) [])
        items (or (:items content) [])
        pools (or (:appearance-pools content) {})]
    (str
     (h/html
      [:section#dev-tools-panel.dev-panel
       [:header.dev-header
        [:h2 "Fairground Dev Tools"]
        (dev-tabs :content)]

       [:dl.stats.dev-meta
        [:div.stat [:dt "Content Hash"] [:dd [:code (or c-hash "-")]]]
        [:div.stat [:dt "NPCs"] [:dd (str (count npcs))]]
        [:div.stat [:dt "Items"] [:dd (str (count items))]]
        [:div.stat [:dt "Appearance Pools"] [:dd (str (count pools))]]]

       [:div.dev-grid
        [:section.panel
         [:h3 "Player Defaults"]
         (if-let [player-def (:player content)]
           (edn-toggle player-def)
           [:p.muted "(none)"])]

        [:section.panel
         [:h3 "Level Config"]
         (if-let [lvl-cfg (:level-config content)]
           (edn-toggle lvl-cfg)
           [:p.muted "(default)"])]]

       [:section.panel
        [:h3 "Appearance Pools"]
        (if (seq pools)
          [:table.dev-table
           [:thead [:tr [:th "Pool"] [:th "Appearances"]]]
           [:tbody
            (for [[pool-k vals] (sort-by (comp str key) pools)]
              [:tr
               [:td [:code (pr-str pool-k)]]
               [:td (edn-toggle vals)]])]]
          [:p.muted "No appearance pools defined."])]

       [:section.panel
        [:h3 "NPC Prototypes (" (count npcs) ")"]
        (if (seq npcs)
          [:table.dev-table
           [:thead [:tr [:th "Name"] [:th "HP"] [:th "Atk"] [:th "Speed"] [:th "Vision"] [:th "EDN"]]]
           [:tbody
            (for [npc npcs]
              [:tr
               [:td (or (:fairground/name npc) "-")]
               [:td (or (:fairground/hp npc) "-")]
               [:td (or (:fairground/attack npc) "-")]
               [:td (or (:fairground/speed npc) "-")]
               [:td (or (:fairground/vision-radius npc) "-")]
               [:td (edn-toggle npc)]])]]
          [:p.muted "No NPC prototypes defined."])]

       [:section.panel
        [:h3 "Item Prototypes (" (count items) ")"]
        (if (seq items)
          [:table.dev-table
           [:thead [:tr [:th "True Name"] [:th "Kind"] [:th "Appearance"] [:th "Effects"] [:th "EDN"]]]
           [:tbody
            (for [item items]
              [:tr
               [:td (or (:item/true-name item) "-")]
               [:td [:code (pr-str (:item/true-kind item))]]
               [:td (cond
                      (:item/fixed-appearance item) (str "fixed: " (:item/fixed-appearance item))
                      (:item/appearance-pool item) (str "pool: " (pr-str (:item/appearance-pool item)))
                      :else "default")]
               [:td [:code (pr-str (:item/effects item))]]
               [:td (edn-toggle item)]])]]
          [:p.muted "No item prototypes defined."])]

       [:section.panel
        [:h3 "Raw Merged Content EDN"]
        (edn-toggle content)]

       [:script (h/raw dev-tools-js)]]))))

(defn dev-content-page
  "Standalone semantic HTML5 Content Pack Browser page at /dev/content."
  [game-state]
  (str
   "<!DOCTYPE html>\n"
   (h/html
    [:html {:lang "en"}
     [:head
      [:meta {:charset "utf-8"}]
      [:meta {:name "viewport" :content "width=device-width, initial-scale=1"}]
      [:title "Fairground — Content Pack Browser"]
      [:link {:rel "stylesheet" :href "/assets/style.css"}]
      [:script {:src "https://cdn.jsdelivr.net/npm/htmx.org@4/dist/htmx.min.js" :defer true}]]
     [:body
      [:main.app-shell
       [:header.app-title
        [:h1 "Fairground Content Pack Browser"]
        [:p.subtitle "Inspect Loaded EDN Prototypes, Appearance Pools & Raw Content"]]
       (h/raw (dev-content-fragment game-state))]]])))

(defn dev-page
  "Standalone semantic HTML5 Dev Tools page (used by /dev in Web and the embedded TUI dev server)."
  [game-state opts]
  (str
   "<!DOCTYPE html>\n"
   (h/html
    [:html {:lang "en"}
     [:head
      [:meta {:charset "utf-8"}]
      [:meta {:name "viewport" :content "width=device-width, initial-scale=1"}]
      [:title "Fairground — Dev Tools"]
      [:link {:rel "stylesheet" :href "/assets/style.css"}]
      [:script {:src "https://cdn.jsdelivr.net/npm/htmx.org@4/dist/htmx.min.js" :defer true}]]
     [:body
      [:main.app-shell
       [:header.app-title
        [:h1 "Fairground Dev Tools"]
        [:p.subtitle "Omniscient Inspector · Merkle-Integrated Tweaks · Verbose Logs"]]
       (h/raw (dev-panel-fragment game-state opts))]]])))

(defn- html-response
  [status body]
  {:status status
   :headers {"Content-Type" "text/html; charset=utf-8"
             "Cache-Control" "no-store"}
   :body body})

(defn make-dev-handler
  "Creates a Ring handler for /dev endpoints backed by game-atom.
  Returns nil for URIs outside /dev so host routers can compose it cleanly."
  [game-atom]
  (fn [{:keys [request-method uri body]}]
    (cond
      (and (= :get request-method) (= "/dev" uri))
      (html-response 200 (dev-page @game-atom {}))

      (and (= :get request-method) (= "/dev/panel" uri))
      (html-response 200 (dev-panel-fragment @game-atom {}))

      (and (= :get request-method) (= "/dev/content" uri))
      (html-response 200 (dev-content-page @game-atom))

      (and (= :get request-method) (= "/dev/content/panel" uri))
      (html-response 200 (dev-content-fragment @game-atom))

      (and (= :post request-method) (= "/dev/command" uri))
      (let [params (parse-form-body body)
            cmd-type (keyword (get params "type"))
            entity-id (parse-entity-id (get params "entity"))
            attr-str (str/trim (or (get params "attr") ""))
            attr-kw (when-not (str/blank? attr-str)
                      (let [parsed (edn/read-string attr-str)]
                        (if (keyword? parsed) parsed (keyword attr-str))))
            val-str (str/trim (or (get params "value") ""))
            val-edn (when-not (str/blank? val-str) (edn/read-string val-str))
            command (cond-> {:command/type cmd-type}
                      entity-id (assoc :command/entity entity-id)
                      attr-kw (assoc :command/attr attr-kw)
                      (some? val-edn) (assoc :command/value val-edn))
            _ (dev-log/log! :info :dev/command {:command command})
            updated (swap! game-atom engine/step-turn command)]
        (assoc-in (html-response 200 (dev-panel-fragment updated {:notice (str "Executed " cmd-type)}))
                  [:headers "HX-Trigger"]
                  "fairground:dev-changed"))

      (and (= :post request-method) (= "/dev/logs/clear" uri))
      (do
        (dev-log/clear!)
        (html-response 200 (dev-panel-fragment @game-atom {:notice "Dev logs cleared."})))

      :else
      nil)))

(defn start-embedded-dev-server!
  "Starts an embedded http-kit Dev Tools server bound to host:port for TUI :dev sessions.
  Returns {:url string :port int :stop-fn fn}."
  [game-atom {:keys [host port] :or {host "127.0.0.1" port 8089}}]
  (let [dev-handler (make-dev-handler game-atom)
        handler (fn [{:keys [request-method uri] :as req}]
                  (or (dev-handler req)
                      (when (and (= :get request-method) (= "/" uri))
                        {:status 302
                         :headers {"Location" "/dev"}
                         :body ""})
                      (when (and (= :get request-method) (= "/assets/style.css" uri))
                        {:status 200
                         :headers {"Content-Type" "text/css; charset=utf-8"}
                         :body (slurp (io/resource "public/style.css"))})
                      {:status 404
                       :headers {"Content-Type" "text/plain; charset=utf-8"}
                       :body "Not found"}))
        server (http-kit/run-server handler {:ip host :port port :legacy-return-value? false})
        actual-port (http-kit/server-port server)]
    (dev-log/log! :info :dev/embedded-server-started {:host host :port actual-port})
    {:url (format "http://%s:%d/dev" host actual-port)
     :port actual-port
     :stop-fn (fn [] (http-kit/server-stop! server))}))
