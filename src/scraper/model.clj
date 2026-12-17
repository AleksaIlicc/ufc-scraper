(ns scraper.model
  (:require [clojure.pprint :as pprint]
            [scraper.archive :as archive]
            [scraper.dataset :as dataset]
            [scraper.elo :as elo]
            [scraper.logistic :as logistic]
            [scraper.metrics :as metrics]
            [scraper.task :as task]))

(defn elo-gap
  [{:keys [red-elo blue-elo]}]
  [(/ (- red-elo blue-elo) 400.0)])

(defn fit
  [examples]
  (logistic/train {} (map elo-gap examples) (map task/red-won examples)))

(defn predict
  [weights examples]
  (logistic/probabilities weights (map elo-gap examples)))

(defn rated-parts
  [{:keys [fights fighter-fights]}]
  (let [fights (elo/with-outcomes fights fighter-fights)
        best   (select-keys (first (elo/tune fights)) (keys elo/default-opts))]
    (task/split (:fights-rated (elo/rate best fights)))))

(defn print-model
  []
  (let [parts   (rated-parts (dataset/build archive/events-dir archive/fights-dir))
        weights (fit (:train parts))]
    (println "Logistic regression on the Elo gap, trained before" task/validation-start)
    (println "Weight of a 400 point gap:" (metrics/rounded (first weights)))
    (pprint/print-table [:period :model :fights :accuracy :log-loss :brier]
                        (for [period [:validation :test]
                              :let   [rows (parts period)]
                              [label chances] [["elo" (map elo/red-chance rows)] ["logistic" (predict weights rows)]]]
                          (merge {:period period :model label}
                                 (metrics/summary chances (map task/red-won rows)))))
    (doseq [[label chances] [["elo" #(map elo/red-chance %)] ["logistic regression" #(predict weights %)]]]
      (let [rows (:validation parts)]
        (println "\nCalibration of" label "on validation")
        (pprint/print-table (metrics/calibration (chances rows) (map task/red-won rows)))))))
