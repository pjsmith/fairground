(ns fairground.web.web-integration-test
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [fairground.engine.ports :as ports]
            [fairground.server.content :as srv-content]
            [fairground.server.save :as srv-save]
            [fairground.web.core :as web-core]
            [fairground.web.server :as web-server])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- temp-dir
  []
  (.toFile (Files/createTempDirectory "fairground-web-test-" (into-array FileAttribute []))))

(deftest web-same-host-htmx-workflow-test
  (testing "Same-host web server serves HTML/assets, steps turns via HTMX POSTs, and saves/loads replays"
    (let [c-port (srv-content/dir-content "content/reference")
          save-port (srv-save/file-save-store (temp-dir))
          handler (web-server/make-handler {:content-port c-port
                                            :save-port save-port
                                            :seed "web-workflow-seed"})
          index-resp (handler {:request-method :get :uri "/"})
          css-resp (handler {:request-method :get :uri "/assets/style.css"})
          js-resp (handler {:request-method :get :uri "/assets/game.js"})]
      (is (= 200 (:status index-resp)))
      (is (str/includes? (:body index-resp) "htmx.org@4"))
      (is (str/includes? (:body index-resp) "/assets/style.css"))
      (is (str/includes? (:body index-resp) "/assets/game.js"))
      (is (str/includes? (:body index-resp) "id=\"game-viewport\""))
      (is (= 200 (:status css-resp)))
      (is (= 200 (:status js-resp)))

      ;; Execute two HTMX commands
      (let [r1 (handler {:request-method :post :uri "/game/command" :body "type=wait"})
            r2 (handler {:request-method :post :uri "/game/command" :body "type=move&dir=east"})
            vm2 (edn/read-string (:body (handler {:request-method :get :uri "/api/view-model"})))]
        (is (= 200 (:status r1)))
        (is (= 200 (:status r2)))
        (is (= 2 (:turn vm2)))
        ;; Save, start a new run, then load and verify exact seed restoration
        (let [save-resp (handler {:request-method :post :uri "/game/save" :body "slot=web-1"})
              _ (is (= 200 (:status save-resp)))
              _ (is (= [:web-1] (ports/list-saves save-port)))
              new-resp (handler {:request-method :post :uri "/game/new" :body "seed=other-run"})
              vm-new (edn/read-string (:body (handler {:request-method :get :uri "/api/view-model"})))
              _ (is (= 200 (:status new-resp)))
              _ (is (= 0 (:turn vm-new)))
              load-resp (handler {:request-method :post :uri "/game/load" :body "slot=web-1"})
              vm-loaded (edn/read-string (:body (handler {:request-method :get :uri "/api/view-model"})))
              quit-resp (handler {:request-method :post :uri "/game/command" :body "type=quit"})]
          (is (= 200 (:status load-resp)))
          (is (= (:turn vm2) (:turn vm-loaded)))
          (is (= (:seed vm2) (:seed vm-loaded)))
          (is (str/includes? (:body quit-resp) "hx-post=\"/game/new\""))
          (is (str/includes? (:body quit-resp) ">Start a new run</a>")))))))

(deftest web-separate-host-and-cors-config-test
  (testing "When serve-assets? is false, server disables static HTML/assets and serves CORS-enabled API/HTMX endpoints"
    (let [c-port (srv-content/dir-content "content/reference")
          save-port (ports/memory-save-store)
          api-only (web-server/make-handler {:content-port c-port
                                             :save-port save-port
                                             :seed "cors-seed"
                                             :serve-assets? false
                                             :cors-origin "https://client.example.com"})
          preflight (api-only {:request-method :options :uri "/game/command"})
          index-resp (api-only {:request-method :get :uri "/"})
          css-resp (api-only {:request-method :get :uri "/assets/style.css"})
          state-resp (api-only {:request-method :get :uri "/game/state"})]
      (is (= 204 (:status preflight)))
      (is (= "https://client.example.com" (get-in preflight [:headers "Access-Control-Allow-Origin"])))
      (is (= "HX-Trigger" (get-in preflight [:headers "Access-Control-Expose-Headers"])))
      (is (str/includes? (get-in preflight [:headers "Access-Control-Allow-Headers"]) "HX-Trigger"))
      (is (= 404 (:status index-resp)))
      (is (= 404 (:status css-resp)))
      (is (= 200 (:status state-resp)))
      (is (= "https://client.example.com" (get-in state-resp [:headers "Access-Control-Allow-Origin"])))
      (let [health-resp (api-only {:request-method :get :uri "/health"})]
        (is (= 200 (:status health-resp)))
        (is (= "ok" (:body health-resp)))
        (is (= "no-store" (get-in health-resp [:headers "Cache-Control"])))
        (is (= "https://client.example.com" (get-in health-resp [:headers "Access-Control-Allow-Origin"])))))

    ;; Verify asset-origin and api-origin prefixing in rendered HTML
    (let [c-port (srv-content/dir-content "content/reference")
          handler (web-server/make-handler {:content-port c-port
                                            :save-port (ports/memory-save-store)
                                            :seed "origin-seed"
                                            :asset-origin "https://cdn.example.com"
                                            :api-origin "https://api.example.com"})
          body (:body (handler {:request-method :get :uri "/"}))]
      (is (str/includes? body "https://cdn.example.com/assets/style.css"))
      (is (str/includes? body "https://cdn.example.com/assets/game.js"))
      (is (str/includes? body "https://api.example.com/game/command")))))

(deftest web-zero-leak-html-and-edn-audit-test
  (testing "Rendered HTML and /api/view-model never leak unidentified potion true kinds or B/U/C"
    (let [c-port (srv-content/dir-content "content/reference")
          handler (web-server/make-handler {:content-port c-port
                                            :save-port (ports/memory-save-store)
                                            :seed "web-zero-leak"})
          html-body (:body (handler {:request-method :get :uri "/"}))
          edn-body (:body (handler {:request-method :get :uri "/api/view-model"}))]
      (is (not (str/includes? html-body "potion of healing")))
      (is (not (str/includes? html-body "potion of poison")))
      (is (not (str/includes? edn-body ":item/true-kind")))
      (is (not (str/includes? edn-body ":potion/healing")))
      (is (not (str/includes? edn-body ":potion/poison")))
      (is (not (str/includes? edn-body ":blessed")))
      (is (not (str/includes? edn-body ":cursed"))))))

(deftest web-cli-arg-parsing-test
  (testing "parse-cli-args parses host, port, serve-assets, and origin flags"
    (let [opts (web-core/parse-cli-args ["--host" "0.0.0.0"
                                         "--port" "9090"
                                         "--serve-assets" "false"
                                         "--cors-origin" "https://ui.example.com"
                                         "--asset-origin" "https://cdn.example.com"
                                         "--api-origin" "https://api.example.com"])]
      (is (= "0.0.0.0" (:host opts)))
      (is (= 9090 (:port opts)))
      (is (false? (:serve-assets? opts)))
      (is (= "https://ui.example.com" (:cors-origin opts)))
      (is (= "https://cdn.example.com" (:asset-origin opts)))
      (is (= "https://api.example.com" (:api-origin opts)))))
  (testing "parse-cli-args falls back to environment variables and lets CLI flags override"
    (let [fake-env {"FAIRGROUND_HOST" "0.0.0.0"
                    "PORT" "8081"
                    "FAIRGROUND_SERVE_ASSETS" "false"
                    "FAIRGROUND_API_ORIGIN" "https://api.example.com"
                    "FAIRGROUND_CORS_ORIGIN" "https://ui.example.com"}
          from-env (web-core/parse-cli-args [] fake-env)
          overridden (web-core/parse-cli-args ["--port" "9090" "--serve-assets" "true"] fake-env)]
      (is (= "0.0.0.0" (:host from-env)))
      (is (= 8081 (:port from-env)))
      (is (false? (:serve-assets? from-env)))
      (is (= "https://api.example.com" (:api-origin from-env)))
      (is (= "https://ui.example.com" (:cors-origin from-env)))
      (is (= 9090 (:port overridden)))
      (is (true? (:serve-assets? overridden))))))
