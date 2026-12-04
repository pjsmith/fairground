(ns fairground.server.content
  "Filesystem EDN ContentPort implementation for Fairground host servers.

  Loads all .edn files from a configured directory in deterministic path order
  and computes a SHA-256 content-hash over their raw contents."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [fairground.engine.ports :as ports]
            [fairground.engine.rng :as rng])
  (:import [java.io File]))

(defn- edn-files-in-dir
  [^File dir]
  (when-not (and (.exists dir) (.isDirectory dir))
    (throw (ex-info "Content directory does not exist or is not a directory"
                    {:path (.getPath dir)})))
  (let [base-path (.toPath (.getCanonicalFile dir))]
    (->> (file-seq dir)
         (filter (fn [^File f]
                   (and (.isFile f)
                        (.endsWith (.getName f) ".edn"))))
         (map (fn [^File f]
                [(.toString (.relativize base-path (.toPath (.getCanonicalFile f))))
                 f]))
         (sort-by first)
         vec)))

(defn- merge-content-maps
  [a b]
  (merge-with (fn [v1 v2]
                (cond
                  (and (vector? v1) (vector? v2)) (into v1 v2)
                  (and (map? v1) (map? v2)) (merge v1 v2)
                  :else v2))
              a
              b))

(defn resolve-content-dir
  "Resolves dir-or-name as a direct directory path, or falls back to content/<name>."
  ^File [dir-or-name]
  (let [direct (io/file dir-or-name)
        nested (io/file "content" (str dir-or-name))]
    (cond
      (and (.exists direct) (.isDirectory direct)) direct
      (and (.exists nested) (.isDirectory nested)) nested
      :else (throw (ex-info "Content directory does not exist or is not a directory"
                            {:requested dir-or-name
                             :tried [(.getPath direct) (.getPath nested)]})))))

(defn dir-content
  "Creates a ContentPort backed by a directory of EDN files (or pack name under content/)."
  [dir-or-name]
  (let [dir (resolve-content-dir dir-or-name)
        files (edn-files-in-dir dir)
        raw-entries (mapv (fn [[rel-path ^File f]]
                            [rel-path (slurp f)])
                          files)
        merged (reduce (fn [acc [_ raw]]
                         (let [parsed (edn/read-string raw)]
                           (if (map? parsed)
                             (merge-content-maps acc parsed)
                             acc)))
                       {}
                       raw-entries)
        digest (rng/sha256-hex (rng/canonical-str raw-entries))]
    (reify ports/ContentPort
      (load-content [_] merged)
      (content-hash [_] digest))))
