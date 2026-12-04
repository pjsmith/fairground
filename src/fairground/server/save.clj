(ns fairground.server.save
  "Filesystem EDN SavePort implementation for Fairground host servers.

  Persists lossless replay data as EDN files in a configured saves directory."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [fairground.engine.ports :as ports])
  (:import [java.io File]))

(defn- sanitize-save-id
  [save-id]
  (let [raw (if (keyword? save-id) (name save-id) (str save-id))
        cleaned (str/replace raw #"[^a-zA-Z0-9_-]" "_")]
    (when (str/blank? cleaned)
      (throw (ex-info "Invalid save-id" {:save-id save-id})))
    cleaned))

(defn- save-file
  ^File [dir save-id]
  (io/file dir (str (sanitize-save-id save-id) ".edn")))

(defn file-save-store
  "Creates a SavePort backed by EDN files in saves-dir."
  [saves-dir]
  (let [dir (io/file saves-dir)]
    (reify ports/SavePort
      (save-game! [_ save-id save-data]
        (.mkdirs dir)
        (let [f (save-file dir save-id)]
          (spit f (pr-str save-data))
          save-id))

      (load-game [_ save-id]
        (let [f (save-file dir save-id)]
          (when (.exists f)
            (edn/read-string (slurp f)))))

      (list-saves [_]
        (if (.exists dir)
          (->> (.listFiles dir)
               (filter (fn [^File f]
                         (and (.isFile f) (.endsWith (.getName f) ".edn"))))
               (map (fn [^File f]
                      (let [n (.getName f)]
                        (keyword (subs n 0 (- (count n) 4))))))
               sort
               vec)
          [])))))
