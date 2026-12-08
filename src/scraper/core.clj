(ns scraper.core
  (:require [clojure.pprint :as pprint]
            [clojure.string :as str]
            [scraper.archive :as archive]
            [scraper.crawl :as crawl]
            [scraper.dataset :as dataset]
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

(defn fight-line
  [id fight]
  (if (parse/fight-missing? fight)
    (str id " missing")
    (let [{:keys [Event Fighters]} (:LiveFightDetail fight)]
      (str id " | " (:Name Event) " | " (str/join " vs " (map parse/fighter-name Fighters))))))

(defn print-event
  [id]
  (let [{:keys [event start venue fights]} (parse/event-summary (crawl/load-event! archive/events-dir id))]
    (println "Event:" event)
    (println "Start:" start)
    (println "Venue:" venue)
    (println "Num of fights:" (count fights))
    (pprint/print-table [:order :segment :status :fighters :winner :method :round :time :duration :scores]
                        (map table-row fights))))

(defn print-events
  [from to]
  (doseq [id (range from (inc to))]
    (let [archived? (archive/archived? archive/events-dir id)]
      (println (try
                 (event-line id (crawl/load-event! archive/events-dir id))
                 (catch Exception e
                   (str id " error: " (ex-message e)))))
      (when-not archived?
        (throttle!)))))

(defn print-fights
  []
  (doseq [id (crawl/archived-fight-ids archive/events-dir)
          :when (not (archive/archived? archive/fights-dir id))]
    (println (try
               (fight-line id (crawl/download-fight! archive/fights-dir id))
               (catch Exception e
                 (str id " error: " (ex-message e)))))
    (throttle!)))

(defn print-dataset
  []
  (let [data (dataset/build archive/events-dir archive/fights-dir)]
    (println "Built" (update-vals data count))))

(defn -main [& [from to]]
  (cond
    (= "fights" from)  (print-fights)
    (= "dataset" from) (print-dataset)
    to                (print-events (parse-long from) (parse-long to))
    :else             (print-event (if from (parse-long from) default-event-id))))
