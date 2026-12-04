(ns fairground.tui.core
  "In-process TUI reference implementation combining host server capabilities,
  input client, output client, and the Fairground engine in a single process."
  (:require [fairground.engine.core :as engine]
            [fairground.engine.ports :as ports]
            [fairground.server.content :as srv-content]
            [fairground.server.save :as srv-save]
            [fairground.tui.input :as tui-input]
            [fairground.tui.render :as tui-render]))

(defn parse-cli-args
  "Parses CLI flags for the TUI host."
  [args]
  (loop [rem args
         opts {:seed (str (System/currentTimeMillis))
               :content-dir "content/reference"
               :saves-dir "saves"
               :load-slot nil
               :ansi? true}]
    (if (empty? rem)
      opts
      (let [[flag val & more] rem]
        (case flag
          "--seed" (recur more (assoc opts :seed val))
          "--content" (recur more (assoc opts :content-dir val))
          "--saves" (recur more (assoc opts :saves-dir val))
          "--load" (recur more (assoc opts :load-slot (keyword val)))
          "--no-ansi" (recur (rest rem) (assoc opts :ansi? false))
          (recur (rest rem) opts))))))

(defn start-game
  "Initializes (or loads and verifies) a game state using the host's ContentPort and SavePort."
  [{:keys [seed content-port save-port load-slot]}]
  (let [loaded-content (ports/load-content content-port)
        level-config (or (:level-config loaded-content)
                         {:level-id :dungeon-1 :width 36 :height 18 :max-rooms 7})]
    (if load-slot
      (if-let [replay-data (ports/load-game save-port load-slot)]
        (let [{:keys [valid? game-state]} (engine/verify-replay replay-data {:content-port content-port})]
          (when-not valid?
            (throw (ex-info "Save file failed replay verification (content or version mismatch)"
                            {:load-slot load-slot})))
          game-state)
        (throw (ex-info "Save slot not found" {:load-slot load-slot})))
      (engine/new-game {:seed seed
                        :content-port content-port
                        :level-config level-config}))))

(defn- ensure-dev-server!
  [state-atom dev-server-atom dev-port]
  (if-let [existing @dev-server-atom]
    (str "Dev tools already running at " (:url existing))
    (if-let [start-fn (engine/dev-resolve 'fairground.dev.web/start-embedded-dev-server!)]
      (let [started (start-fn state-atom {:port (or dev-port 8089)})]
        (reset! dev-server-atom started)
        (str "Dev tools available at " (:url started)))
      "Dev tools are only available when running with the :dev alias.")))

(defn -main
  "Entry point for the in-process TUI reference implementation."
  [& args]
  (let [{:keys [seed content-dir saves-dir load-slot ansi?]} (parse-cli-args args)
        content-port (srv-content/dir-content content-dir)
        save-port (srv-save/file-save-store saves-dir)
        initial-state (start-game {:seed seed
                                   :content-port content-port
                                   :save-port save-port
                                   :load-slot load-slot})
        state-atom (atom initial-state)
        dev-server-atom (atom nil)
        input-port (tui-input/terminal-input {:save-port save-port
                                              :save-id (or load-slot :quicksave)
                                              :on-dev-tools #(ensure-dev-server! state-atom dev-server-atom 8089)})
        output-port (tui-render/terminal-output {:ansi? ansi?})]
    (try
      (engine/run-loop initial-state {:input-port input-port
                                      :output-port output-port
                                      :state-atom state-atom})
      (finally
        (when-let [srv @dev-server-atom]
          ((:stop-fn srv)))))))
