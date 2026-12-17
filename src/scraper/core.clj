(ns scraper.core
  (:require [clojure.pprint :as pprint]
            [clojure.string :as str]
            [scraper.archive :as archive]
            [scraper.baseline :as baseline]
            [scraper.check :as check]
            [scraper.clean :as clean]
            [scraper.crawl :as crawl]
            [scraper.dataset :as dataset]
            [scraper.elo :as elo]
            [scraper.metrics :as metrics]
            [scraper.parse :as parse]
            [scraper.task :as task]))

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

(defn print-checks
  [{:keys [fights] :as data}]
  (println "\nWinners")
  (pprint/print-table (check/winners fights))
  (println "\nRed corner by decade")
  (pprint/print-table (check/red-by-decade fights))
  (println "\nMissing values")
  (pprint/print-table (check/missing-values data))
  (println "\nRanges")
  (pprint/pprint (check/ranges data))
  (println "\nProblems")
  (pprint/pprint (check/problems data))
  (let [same-day (check/same-day fights (:fighter-fights data))]
    (println "\nFighters with two fights on one day (one-night tournaments)")
    (pprint/pprint (check/same-day-summary same-day))
    (when-let [wrong (seq (remove :one-event same-day))]
      (pprint/print-table wrong)))
  (let [checked (check/web-check (check/read-tsv check/web-check-file) (:fights data))]
    (println "\nChecked one by one against Wikipedia")
    (pprint/pprint (check/web-check-summary checked))
    (pprint/print-table [:fight-id :date :winner-ok :method-ok :round-time-ok :web]
                        (remove #(and (:winner-ok %) (:method-ok %) (:round-time-ok %)) checked))))

(defn print-dataset
  []
  (let [tables (dataset/tables archive/events-dir archive/fights-dir)
        data   (clean/clean clean/rules tables)]
    (println "Built" (update-vals data count))
    (println "\nCleaned")
    (pprint/print-table (clean/report clean/rules tables))
    (print-checks data)))

(defn print-task
  []
  (let [{:keys [fights] :as data} (dataset/build archive/events-dir archive/fights-dir)]
    (println (str "Predict the winner of a UFC fight. Split by date: train before " task/validation-start
                  ", validation before " task/test-start ", test from then on."))
    (pprint/print-table (task/split-summary fights))
    (println "\nFighters come and go. Known means a fight in the archive before validation starts.")
    (pprint/print-table task/turnover-columns (task/turnover data))))

(defn print-baselines
  []
  (let [{:keys [train-rates rows]} (baseline/report (dataset/build archive/events-dir archive/fights-dir))]
    (println "Rates counted on the training years:" (update-vals train-rates #(/ (Math/round (* 1000.0 %)) 1000.0)))
    (pprint/print-table [:period :baseline :fights :accuracy :log-loss :brier] rows)))

(defn print-elo
  []
  (let [{:keys [fights fighter-fights]} (dataset/build archive/events-dir archive/fights-dir)
        fights (elo/with-outcomes fights fighter-fights)
        tuned  (elo/tune fights)
        best   (select-keys (first tuned) (keys elo/default-opts))
        rows   (filter #(= :validation (task/period %)) (task/examples (:fights-rated (elo/rate best fights))))]
    (println "Elo settings, the most accurate on validation first")
    (pprint/print-table [:k :finish-k :new-k :accuracy :log-loss :brier] (take 6 tuned))
    (println "\nChosen" best)
    (pprint/print-table [:period :elo :fights :accuracy :log-loss :brier]
                        (for [period [:validation :test]
                              [label opts] [["k = 32" {:k 32.0}] ["chosen" best]]]
                          (merge {:period period :elo label} (elo/score opts fights period))))
    (println "\nCalibration of the chosen Elo on validation")
    (pprint/print-table (metrics/calibration (map elo/red-chance rows) (map task/red-won rows)))
    (println "\nAverage rating brought into fights, by year (chosen Elo)")
    (pprint/print-table (elo/pool-by-year (:fights-rated (elo/rate best fights))))))

(defn -main [& [from to]]
  (cond
    (= "fights" from)  (print-fights)
    (= "dataset" from) (print-dataset)
    (= "task" from)    (print-task)
    (= "baselines" from) (print-baselines)
    (= "elo" from)     (print-elo)
    (= "model" from)   ((requiring-resolve 'scraper.model/print-model))
    to                (print-events (parse-long from) (parse-long to))
    :else             (print-event (if from (parse-long from) default-event-id))))
