(ns scraper.api
  (:require [clj-http.client :as http]))

(def base-url "https://d29dxerjsp82wz.cloudfront.net/api/v3/")

(def timeout-ms 10000)

(defn event-url
  [id]
  (str base-url "event/live/" id ".json"))

(defn fight-url
  [id]
  (str base-url "fight/live/" id ".json"))

(defn fetch-json
  [url]
  (:body (http/get url {:connection-timeout timeout-ms
                        :socket-timeout     timeout-ms})))

(defn fetch-event-json
  [id]
  (fetch-json (event-url id)))

(defn fetch-fight-json
  [id]
  (fetch-json (fight-url id)))
