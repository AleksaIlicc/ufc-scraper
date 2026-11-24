(ns scraper.core
  (:require [clojure.pprint :as pprint]
            [clojure.string :as str]
            [scraper.archive :as archive]
            [scraper.crawl :as crawl]
            [scraper.parse :as parse]))

(def default-event-id 1336)

(def request-delay-ms 1000)

(defn throttle!
  []
  (Thread/sleep request-delay-ms))

(defn format-scores
  [scores]
  (str/join ", " (map (partial str/join "-") scores)))

(defn table-row
  [fight]
  (-> fight
      (update :fighters (partial str/join " vs "))
      (update :scores format-scores)))

(defn event-line
  [id data]
  (if (parse/missing? data)
    (str id " missing")
    (let [{:keys [event start fights]} (parse/event-summary data)]
      (str id " | " event " | " start " | " (count fights) " fights"))))

(defn print-event
  [id]
  (let [{:keys [event start venue fights]} (parse/event-summary (crawl/load-event! archive/default-dir id))]
    (println "Event:" event)
    (println "Start:" start)
    (println "Venue:" venue)
    (println "Num of fights:" (count fights))
    (pprint/print-table [:order :segment :status :fighters :winner :method :round :time :duration :scores]
                        (map table-row fights))))

(defn print-events
  [from to]
  (doseq [id (range from (inc to))]
    (let [archived? (archive/archived? archive/default-dir id)]
      (println (try
                 (event-line id (crawl/load-event! archive/default-dir id))
                 (catch Exception e
                   (str id " error: " (ex-message e)))))
      (when-not archived?
        (throttle!)))))

(defn -main [& [from to]]
  (if to
    (print-events (parse-long from) (parse-long to))
    (print-event (if from (parse-long from) default-event-id))))
