(ns scraper.crawl
  (:require [scraper.api :as api]
            [scraper.archive :as archive]
            [scraper.parse :as parse]))

(defn download!
  [dir id]
  (let [body  (api/fetch-event-json id)
        event (parse/parse-json body)]
    (when (parse/finished? event)
      (archive/write-json! dir id body))
    event))

(defn load-event!
  [dir id]
  (if-let [json (archive/read-json dir id)]
    (parse/parse-json json)
    (download! dir id)))

(defn download-fight!
  [dir id]
  (let [body  (api/fetch-fight-json id)
        fight (parse/parse-json body)]
    (when (parse/fight-finished? fight)
      (archive/write-json! dir id body))
    fight))

(defn archived-fight-ids
  [events-dir]
  (mapcat #(parse/fight-ids (parse/parse-json (archive/read-json events-dir %)))
          (archive/archived-ids events-dir)))
