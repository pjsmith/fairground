(ns build
  "Build tasks for Fairground (e.g. AOT uberjar for container deployment)."
  (:require [clojure.tools.build.api :as b]))

(def ^:private class-dir "target/classes")
(def ^:private uber-file "target/fairground-web.jar")

(defn clean
  "Deletes build output in target/."
  [_]
  (b/delete {:path "target"}))

(defn uber
  "Builds an AOT-compiled uberjar for the Fairground web server."
  [_]
  (let [basis (b/create-basis {:project "deps.edn" :aliases [:web]})]
    (clean nil)
    (b/copy-dir {:src-dirs ["src" "resources"]
                 :target-dir class-dir})
    (b/compile-clj {:basis basis
                    :ns-compile ['fairground.web.core]
                    :class-dir class-dir})
    (b/uber {:class-dir class-dir
             :uber-file uber-file
             :basis basis
             :main 'fairground.web.core})))
