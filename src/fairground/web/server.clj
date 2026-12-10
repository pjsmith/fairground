(ns fairground.web.server
  "HTTP/HTMX 4 Ring handler for the browser-based Fairground reference server.

  Supports serving front-end HTML/CSS/JS from the same host by default, or
  serving only the API/HTMX endpoints with CORS headers when front-end assets
  are hosted separately."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [fairground.client.walk :as walk]
            [fairground.engine.core :as engine]
            [fairground.engine.ports :as ports]
            [fairground.web.views :as views])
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

(defn- parse-item-id
  [s]
  (when-not (str/blank? s)
    (try
      (UUID/fromString s)
      (catch IllegalArgumentException _
        (if (str/starts-with? s ":")
          (keyword (subs s 1))
          (keyword s))))))

(defn- params->command
  [params]
  (let [cmd-type (when-let [t (get params "type")]
                   (when-not (str/blank? t) (keyword t)))
        dir (when-let [d (get params "dir")]
              (when-not (str/blank? d) (keyword d)))
        item-id (parse-item-id (get params "item-id"))]
    (cond-> {:command/type cmd-type}
      dir (assoc :command/dir dir)
      item-id (assoc :command/item-id item-id))))

(defn- cors-headers
  [cors-origin]
  (if (str/blank? cors-origin)
    {}
    {"Access-Control-Allow-Origin" cors-origin
     "Access-Control-Allow-Methods" "GET, POST, OPTIONS"
     "Access-Control-Allow-Headers" "Content-Type, HX-Request, HX-Target, HX-Current-URL, HX-Trigger, HX-Trigger-Name, HX-Boosted, HX-Prompt"
     "Access-Control-Expose-Headers" "HX-Trigger"}))

(defn- html-response
  ([status body cors-origin]
   (html-response status body cors-origin nil))
  ([status body cors-origin extra-headers]
   {:status status
    :headers (merge {"Content-Type" "text/html; charset=utf-8"
                     "Cache-Control" "no-store"}
                    (cors-headers cors-origin)
                    extra-headers)
    :body body}))

(defn- asset-response
  [resource-path content-type cors-origin]
  (if-let [res (io/resource resource-path)]
    {:status 200
     :headers (merge {"Content-Type" content-type}
                     (cors-headers cors-origin))
     :body (slurp res)}
    {:status 404
     :headers (merge {"Content-Type" "text/plain; charset=utf-8"}
                     (cors-headers cors-origin))
     :body "Not found"}))

(defn- new-run-state
  [content-port seed]
  (let [loaded (ports/load-content content-port)
        level-config (or (:level-config loaded)
                         {:level-id :dungeon-1 :width 36 :height 18 :max-rooms 7})]
    (engine/new-game {:seed (if (str/blank? seed)
                              (str (System/currentTimeMillis))
                              seed)
                      :content-port content-port
                      :level-config level-config})))

(defn make-handler
  "Creates a Ring handler hosting Fairground over HTTP + HTMX 4.

  Options:
  - :content-port  (required) ContentPort implementation
  - :save-port     (required) SavePort implementation
  - :seed          optional initial seed
  - :serve-assets? serve HTML index & CSS/JS assets from this server (default true)
  - :asset-origin  optional origin prefix for static assets (default \"\")
  - :api-origin    optional origin prefix for HTMX API calls (default \"\")
  - :cors-origin   optional Access-Control-Allow-Origin value (default nil)
  - :state-atom    optional atom holding current game-state (for testing/inspection)"
  [{:keys [content-port save-port seed serve-assets? asset-origin api-origin cors-origin state-atom]
    :or {serve-assets? true
         asset-origin ""
         api-origin ""}}]
  (let [game-atom (or state-atom (atom (new-run-state content-port seed)))
        make-dev-handler (engine/dev-resolve 'fairground.dev.web/make-dev-handler)
        dev-mode? (boolean make-dev-handler)
        dev-handler (when make-dev-handler (make-dev-handler game-atom))]
    (fn [{:keys [request-method uri body] :as req}]
      (engine/dev-log! :info :web/request {:method request-method :uri uri})
      (or
       (when dev-handler
         (dev-handler req))
       (cond
         (= :options request-method)
         {:status 204
          :headers (cors-headers cors-origin)
          :body ""}

         (and (= :get request-method) (= "/health" uri))
         {:status 200
          :headers (merge {"Content-Type" "text/plain; charset=utf-8"
                           "Cache-Control" "no-store"}
                          (cors-headers cors-origin))
          :body "ok"}

         (and (= :get request-method) (= "/" uri))
         (if serve-assets?
           (let [vm (engine/view-model @game-atom)
                 saves (ports/list-saves save-port)]
             (html-response 200
                            (views/index-page vm {:asset-origin asset-origin
                                                  :api-origin api-origin
                                                  :saves saves
                                                  :dev-mode? dev-mode?})
                            cors-origin))
           {:status 404
            :headers (merge {"Content-Type" "text/plain; charset=utf-8"}
                            (cors-headers cors-origin))
            :body "Front-end assets are disabled on this server (--serve-assets false)."})

         (and (= :get request-method) (= "/assets/style.css" uri))
         (if serve-assets?
           (asset-response "public/style.css" "text/css; charset=utf-8" cors-origin)
           {:status 404 :headers (cors-headers cors-origin) :body "Not found"})

         (and (= :get request-method) (= "/assets/game.js" uri))
         (if serve-assets?
           (asset-response "public/game.js" "application/javascript; charset=utf-8" cors-origin)
           {:status 404 :headers (cors-headers cors-origin) :body "Not found"})

         (and (= :get request-method) (= "/game/state" uri))
         (let [vm (engine/view-model @game-atom)
               saves (ports/list-saves save-port)]
           (html-response 200
                          (views/viewport-fragment vm {:api-origin api-origin
                                                       :saves saves})
                          cors-origin))

         (and (= :get request-method) (= "/api/view-model" uri))
         {:status 200
          :headers (merge {"Content-Type" "application/edn; charset=utf-8"
                           "Cache-Control" "no-store"}
                          (cors-headers cors-origin))
          :body (pr-str (engine/view-model @game-atom))}

         (and (= :post request-method) (= "/game/command" uri))
         (let [params (parse-form-body body)
               command (params->command params)
               updated (if (:command/type command)
                         (swap! game-atom engine/step-turn command)
                         @game-atom)
               vm (engine/view-model updated)
               saves (ports/list-saves save-port)]
           (html-response 200
                          (views/viewport-fragment vm {:api-origin api-origin
                                                       :saves saves})
                          cors-origin
                          {"HX-Trigger" "fairground:world-changed"}))

         (and (= :post request-method) (= "/game/walk" uri))
         (let [params (parse-form-body body)
               dir (when-let [d (get params "dir")]
                     (when-not (str/blank? d) (keyword d)))
               updated (if dir
                         (swap! game-atom walk/run-walk dir engine/view-model engine/step-turn)
                         @game-atom)
               vm (engine/view-model updated)
               saves (ports/list-saves save-port)]
           (html-response 200
                          (views/viewport-fragment vm {:api-origin api-origin
                                                       :saves saves})
                          cors-origin
                          {"HX-Trigger" "fairground:world-changed"}))

         (and (= :post request-method) (= "/game/new" uri))
         (let [params (parse-form-body body)
               fresh (new-run-state content-port (get params "seed"))
               _ (reset! game-atom fresh)
               vm (engine/view-model fresh)
               saves (ports/list-saves save-port)]
           (html-response 200
                          (views/viewport-fragment vm {:api-origin api-origin
                                                       :saves saves
                                                       :notice "Started a new run."})
                          cors-origin
                          {"HX-Trigger" "fairground:world-changed"}))

         (and (= :post request-method) (= "/game/save" uri))
         (let [params (parse-form-body body)
               slot-str (str/trim (or (get params "slot") "quicksave"))
               slot (keyword (if (str/blank? slot-str) "quicksave" slot-str))
               state @game-atom
               _ (ports/save-game! save-port slot (engine/export-replay state))
               vm (engine/view-model state)
               saves (ports/list-saves save-port)]
           (html-response 200
                          (views/viewport-fragment vm {:api-origin api-origin
                                                       :saves saves
                                                       :notice (str "Saved game to slot '" (name slot) "'.")})
                          cors-origin))

         (and (= :post request-method) (= "/game/load" uri))
         (let [params (parse-form-body body)
               slot-str (str/trim (or (get params "slot") ""))
               slot (when-not (str/blank? slot-str) (keyword slot-str))
               replay (when slot (ports/load-game save-port slot))]
           (if replay
             (let [{:keys [valid? game-state]} (engine/verify-replay replay {:content-port content-port})]
               (if valid?
                 (do
                   (reset! game-atom game-state)
                   (html-response 200
                                  (views/viewport-fragment (engine/view-model game-state)
                                                           {:api-origin api-origin
                                                            :saves (ports/list-saves save-port)
                                                            :notice (str "Loaded and verified slot '" (name slot) "'.")})
                                  cors-origin
                                  {"HX-Trigger" "fairground:world-changed"}))
                 (html-response 409
                                (views/viewport-fragment (engine/view-model @game-atom)
                                                         {:api-origin api-origin
                                                          :saves (ports/list-saves save-port)
                                                          :notice "Save failed verification (content/version mismatch)."})
                                cors-origin)))
             (html-response 404
                            (views/viewport-fragment (engine/view-model @game-atom)
                                                     {:api-origin api-origin
                                                      :saves (ports/list-saves save-port)
                                                      :notice "Save slot not found."})
                            cors-origin)))

         :else
         {:status 404
          :headers (merge {"Content-Type" "text/plain; charset=utf-8"}
                          (cors-headers cors-origin))
          :body "Not found"})))))
