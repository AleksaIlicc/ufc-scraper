(ns scraper.archive
  (:require [clojure.java.io :as io]))

(def events-dir "data/raw/events")

(def fights-dir "data/raw/fights")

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

(defn archived-ids
  [dir]
  (->> (.listFiles (io/file dir))
       (keep #(some->> (.getName %) (re-matches #"(\d+)\.json") second parse-long))
       sort))
