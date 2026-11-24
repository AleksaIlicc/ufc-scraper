(ns scraper.archive
  (:require [clojure.java.io :as io]))

(def default-dir "data/raw/events")

(defn event-file
  [dir id]
  (io/file dir (str id ".json")))

(defn archived?
  [dir id]
  (.exists (event-file dir id)))

(defn read-json
  [dir id]
  (when (archived? dir id)
    (slurp (event-file dir id))))

(defn write-json!
  [dir id json]
  (let [file (event-file dir id)]
    (io/make-parents file)
    (spit file json)))
