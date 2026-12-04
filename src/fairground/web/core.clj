(ns fairground.web.core
  "Browser-based Fairground reference server entry point powered by http-kit."
  (:require [fairground.server.content :as srv-content]
            [fairground.server.save :as srv-save]
            [fairground.web.server :as web-server]
            [org.httpkit.server :as http-kit]))

(defn parse-cli-args
  "Parses CLI flags for the Fairground web reference server."
  [args]
  (loop [rem args
         opts {:host "127.0.0.1"
               :port 8080
               :seed nil
               :content-dir "content/reference"
               :saves-dir "saves"
               :serve-assets? true
               :asset-origin ""
               :api-origin ""
               :cors-origin nil}]
    (if (empty? rem)
      opts
      (let [[flag val & more] rem]
        (case flag
          "--host" (recur more (assoc opts :host val))
          "--port" (recur more (assoc opts :port (Integer/parseInt val)))
          "--seed" (recur more (assoc opts :seed val))
          "--content" (recur more (assoc opts :content-dir val))
          "--saves" (recur more (assoc opts :saves-dir val))
          "--serve-assets" (recur more (assoc opts :serve-assets? (not= "false" val)))
          "--asset-origin" (recur more (assoc opts :asset-origin val))
          "--api-origin" (recur more (assoc opts :api-origin val))
          "--cors-origin" (recur more (assoc opts :cors-origin val))
          (recur (rest rem) opts))))))

(defn start-server!
  "Starts the Fairground http-kit web server. Returns a stop function."
  [{:keys [host port seed content-dir saves-dir serve-assets? asset-origin api-origin cors-origin]
    :or {host "127.0.0.1"
         port 8080
         content-dir "content/reference"
         saves-dir "saves"
         serve-assets? true
         asset-origin ""
         api-origin ""}}]
  (let [content-port (srv-content/dir-content content-dir)
        save-port (srv-save/file-save-store saves-dir)
        handler (web-server/make-handler {:content-port content-port
                                          :save-port save-port
                                          :seed seed
                                          :serve-assets? serve-assets?
                                          :asset-origin asset-origin
                                          :api-origin api-origin
                                          :cors-origin cors-origin})]
    (http-kit/run-server handler {:ip host :port port})))

(defn -main
  "Entry point for the browser-based Fairground web reference server."
  [& args]
  (let [opts (parse-cli-args args)
        stop-fn (start-server! opts)]
    (println (format "Fairground web server listening on http://%s:%d (serve-assets=%s)"
                     (:host opts) (:port opts) (:serve-assets? opts)))
    (.addShutdownHook (Runtime/getRuntime)
                      (Thread. ^Runnable (fn [] (stop-fn :timeout 100))))
    @(promise)))
