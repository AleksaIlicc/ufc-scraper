(ns scraper.archive
  (:require [clojure.java.io :as io]))

(def events-dir "data/raw/events")

(defn json-file
  [dir id]
  (io/file dir (str id ".json")))

(defn archived?
  [dir id]
  (.exists (json-file dir id)))

(defn read-json
  [dir id]
  (when (archived? dir id)
    (slurp (json-file dir id))))

(defn write-json!
  [dir id json]
  (let [file (json-file dir id)]
    (io/make-parents file)
    (spit file json)))
