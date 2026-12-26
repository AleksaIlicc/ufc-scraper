(ns scraper.model
  (:require [clojure.pprint :as pprint]
            [scraper.archive :as archive]
            [scraper.dataset :as dataset]
            [scraper.elo :as elo]
            [scraper.features :as features]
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

(defn scales
  [rows]
  (apply mapv (fn [& xs]
                (max 1e-9 (Math/sqrt (metrics/mean (map #(* % %) xs)))))
         rows))

(defn scaled
  [scale examples]
  (map #(mapv / (features/difference %) scale) examples))

(defn fit-features
  [examples]
  (let [scale (scales (map features/difference examples))]
    {:scale   scale
     :weights (logistic/train {:learning-rate 0.5} (scaled scale examples) (map task/red-won examples))}))

(defn predict-features
  [{:keys [scale weights]} examples]
  (logistic/probabilities weights (scaled scale examples)))

(defn rated-parts
  [{:keys [fights fighter-fights] :as data}]
  (let [fights (elo/with-outcomes fights fighter-fights)
        best   (select-keys (first (elo/tune fights)) (keys elo/default-opts))]
    (task/split (features/add-features (:fights-rated (elo/rate best fights)) data))))

(defn print-model
  []
  (let [parts   (rated-parts (dataset/build archive/events-dir archive/fights-dir))
        weights (fit (:train parts))
        model   (fit-features (:train parts))]
    (println "Logistic regression on the Elo gap, trained before" task/validation-start)
    (println "Weight of a 400 point gap:" (metrics/rounded (first weights)))
    (pprint/print-table [:period :model :fights :accuracy :log-loss :brier]
                        (for [period [:validation :test]
                              :let   [rows (parts period)]
                              [label chances] [["elo" (map elo/red-chance rows)] ["logistic" (predict weights rows)]
                                               ["logistic on features" (predict-features model rows)]]]
                          (merge {:period period :model label}
                                 (metrics/summary chances (map task/red-won rows)))))
    (doseq [[label chances] [["elo" #(map elo/red-chance %)] ["logistic regression" #(predict weights %)]]]
      (let [rows (:validation parts)]
        (println "\nCalibration of" label "on validation")
        (pprint/print-table (metrics/calibration (chances rows) (map task/red-won rows)))))))
