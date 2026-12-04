(ns fairground.dev-tools-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [fairground.engine.core :as engine]
            [fairground.engine.ports :as ports]
            [fairground.engine.store :as store]
            [fairground.server.content :as srv-content]
            [fairground.web.server :as web-server]))

(deftest engine-version-fingerprint-and-content-shorthand-test
  (testing "engine-version automatically embeds a 12-hex code fingerprint"
    (is (re-matches #"^0\.1\.0\+[0-9a-f]{12}$" engine/engine-version))
    (is (= 64 (count engine/engine-code-hash))))

  (testing "dir-content resolves shorthand pack name under content/ identically to full path"
    (let [full-port (srv-content/dir-content "content/reference")
          short-port (srv-content/dir-content "reference")]
      (is (= (ports/content-hash full-port) (ports/content-hash short-port)))
      (is (= (ports/load-content full-port) (ports/load-content short-port))))))

(deftest dev-mode-gating-and-capabilities-test
  (let [c-port (srv-content/dir-content "reference")
        save-port (ports/memory-save-store)
        dev-on-classpath? (boolean (io/resource "fairground/dev/tools.clj"))]
    (is (= dev-on-classpath? (engine/dev-mode?)))
    (if dev-on-classpath?
      (testing "With :dev active, dev commands integrate with Merkle RNG, taint replays, and expose Dev Tools UI & logs"
        (let [log-clear! (engine/dev-resolve 'fairground.dev.logging/clear!)
              log-entries (engine/dev-resolve 'fairground.dev.logging/entries)
              set-enabled! (engine/dev-resolve 'fairground.dev.logging/set-enabled!)
              start-dev-srv! (engine/dev-resolve 'fairground.dev.web/start-embedded-dev-server!)]
          (set-enabled! false)
          (log-clear!)
          (let [g0 (engine/new-game {:seed "dev-mode-seed" :content-port c-port})
                player-id (:engine/player-id g0)
                g1 (engine/step-turn g0 {:command/type :dev/set-attr
                                         :command/entity player-id
                                         :command/attr :fairground/hp
                                         :command/value 99})
                g2 (engine/step-turn g1 {:command/type :dev/identify-all})
                replay (engine/export-replay g2)
                verified (engine/verify-replay replay {:content-port c-port})]
            (is (= 99 (:fairground/hp (store/entity (engine/world-store g2) player-id))))
            (is (true? (:engine/dev-tainted? g2)))
            (is (not= (get-in g0 [:engine/rng :current-seed])
                      (get-in g1 [:engine/rng :current-seed])))
            (is (true? (:valid? verified)))
            (is (true? (:dev-tainted? verified)))
            (is (false? (:legitimate? verified)))
            (is (contains? (:fairground/known-item-kinds (store/entity (engine/world-store g2) player-id))
                           :potion/healing))
            ;; Web Dev Tools UI & verbose logs
            (let [state-atom (atom g0)
                  handler (web-server/make-handler {:content-port c-port
                                                    :save-port save-port
                                                    :state-atom state-atom})
                  index-resp (handler {:request-method :get :uri "/"})
                  dev-resp (handler {:request-method :get :uri "/dev"})
                  panel-resp (handler {:request-method :get :uri "/dev/panel"})
                  content-page-resp (handler {:request-method :get :uri "/dev/content"})
                  content-panel-resp (handler {:request-method :get :uri "/dev/content/panel"})
                  post-resp (handler {:request-method :post
                                      :uri "/dev/command"
                                      :body (str "type=dev/set-attr&entity=" player-id "&attr=:fairground/hp&value=77")})
                  hp-after-dev (:fairground/hp (store/entity (engine/world-store @state-atom) player-id))
                  cmd-resp (handler {:request-method :post
                                     :uri "/game/command"
                                     :body "type=wait"})]
              (is (= 200 (:status index-resp)))
              (is (str/includes? (:body index-resp) "Dev Tools"))
              (is (str/includes? (:body index-resp) "fairground:dev-changed from:body"))
              (is (= 200 (:status dev-resp)))
              (is (= 200 (:status panel-resp)))
              (is (str/includes? (:body panel-resp) "fairground:world-changed from:body"))
              (is (str/includes? (:body panel-resp) "potion of healing"))
              (is (str/includes? (:body panel-resp) "watery potion"))
              (is (str/includes? (:body panel-resp) "<td>fixed</td>"))
              (is (str/includes? (:body panel-resp) "<td>randomized</td>"))
              (is (not (str/includes? (:body panel-resp) "<th>B/U/C</th>")))
              (is (str/includes? (:body panel-resp) "Omniscient Reality Map"))
              (is (str/includes? (:body panel-resp) "data-pos=\""))
              (is (str/includes? (:body panel-resp) "id=\"dev-map-cell-"))
              (is (str/includes? (:body panel-resp) "class=\"tile tile-link"))
              (is (str/includes? (:body panel-resp) "class=\"dev-id-link\""))
              (is (str/includes? (:body panel-resp) "data-highlight-pos=\""))
              (is (str/includes? (:body panel-resp) "list=\"dev-attr-options\""))
              (is (str/includes? (:body panel-resp) "<datalist id=\"dev-attr-options\">"))
              (is (str/includes? (:body panel-resp) "value=\":item/buc\""))
              (is (str/includes? (:body panel-resp) "data-edn-toggle=\"true\""))
              (is (str/includes? (:body panel-resp) "class=\"edn-pretty\""))
              (is (= 200 (:status content-page-resp)))
              (is (= 200 (:status content-panel-resp)))
              (is (str/includes? (:body content-panel-resp) "NPC Prototypes"))
              (is (str/includes? (:body content-panel-resp) "Item Prototypes"))
              (is (str/includes? (:body content-panel-resp) "Appearance Pools"))
              (is (str/includes? (:body content-panel-resp) "Goblin Scout"))
              (is (str/includes? (:body content-panel-resp) "watery potion"))
              (is (str/includes? (:body content-panel-resp) "data-edn-toggle=\"true\""))
              (is (= 200 (:status post-resp)))
              (is (= "fairground:dev-changed" (get-in post-resp [:headers "HX-Trigger"])))
              (is (= "fairground:world-changed" (get-in cmd-resp [:headers "HX-Trigger"])))
              (is (= 77 hp-after-dev))
              (is (some #(= :web/request (:event %)) (log-entries)))
              ;; Possess an NPC via Dev Tools link & POST /dev/command, play as it, then rewind back
              (let [npc (->> (store/entities (engine/world-store @state-atom))
                             (filter #(and (= :npc (:fairground/kind %)) (:fairground/alive? %)))
                             first)
                    npc-id (:fairground/id npc)
                    possess-resp (handler {:request-method :post
                                           :uri "/dev/command"
                                           :body (str "type=dev/possess&entity=" npc-id)})
                    after-possess @state-atom
                    vm-as-npc (engine/view-model after-possess)
                    rewound-to-0 (engine/rewind-to-turn after-possess 0)]
                (is (str/includes? (:body panel-resp) "class=\"dev-possess-link\""))
                (is (str/includes? (:body panel-resp) ">Play as</a>"))
                (is (= 200 (:status possess-resp)))
                (is (= npc-id (:engine/player-id after-possess)))
                (is (= npc-id (get-in vm-as-npc [:player :fairground/id])))
                (is (true? (:fairground/player? (store/entity (engine/world-store after-possess) npc-id))))
                (is (false? (:fairground/player? (store/entity (engine/world-store after-possess) player-id))))
                ;; Rewinding back to turn 0 restores original player body
                (is (= player-id (:engine/player-id rewound-to-0)))))
            ;; Embedded dev server for TUI
            (let [srv (start-dev-srv! (atom g0) {:port 0})]
              (try
                (is (pos? (:port srv)))
                (is (str/ends-with? (:url srv) "/dev"))
                (finally
                  ((:stop-fn srv)))))
            (set-enabled! true))))

      (testing "Without :dev, dev commands are blocked and /dev UI endpoints return 404"
        (let [g0 (engine/new-game {:seed "prod-mode-seed" :content-port c-port})
              player-id (:engine/player-id g0)
              orig-hp (:fairground/hp (store/entity (engine/world-store g0) player-id))
              g1 (engine/step-turn g0 {:command/type :dev/set-attr
                                       :command/entity player-id
                                       :command/attr :fairground/hp
                                       :command/value 99})
              handler (web-server/make-handler {:content-port c-port
                                                :save-port save-port
                                                :seed "prod-web"})
              index-resp (handler {:request-method :get :uri "/"})
              dev-resp (handler {:request-method :get :uri "/dev"})]
          (is (= orig-hp (:fairground/hp (store/entity (engine/world-store g1) player-id))))
          (is (false? (:engine/dev-tainted? g1)))
          (is (some #(= :dev-mode-disabled (:event/reason %)) (:engine/events g1)))
          (is (= 200 (:status index-resp)))
          (is (not (str/includes? (:body index-resp) "Dev Tools")))
          (is (= 404 (:status dev-resp))))))))
