(ns scraper.baseline
  (:require [scraper.metrics :as metrics]
            [scraper.task :as task]))

(def corner-start "2010-03-01")

(defn win-rate
  [{:keys [wins-before losses-before]}]
  (/ (+ wins-before 1.0) (+ wins-before losses-before 2.0)))

(defn records
  [fighter-fights]
  (into {} (map (juxt (juxt :fight-id :fighter-id) win-rate)) fighter-fights))

(defn record-edge
  [records {:keys [fight-id red-id blue-id]}]
  (let [diff (- (records [fight-id red-id] 0.5) (records [fight-id blue-id] 0.5))]
    (cond (pos? diff) 1 (neg? diff) -1 :else 0)))

(defn corner-counts?
  [{:keys [date]}]
  (not (neg? (compare date corner-start))))

(defn fit
  [{:keys [fights fighter-fights]}]
  (let [train   (filter #(= :train (task/period %)) (task/examples fights))
        recs    (records fighter-fights)
        uneven  (remove #(zero? (record-edge recs %)) train)
        better? #(= (pos? (record-edge recs %)) (== 1.0 (task/red-won %)))]
    {:red     (metrics/mean (map task/red-won (filter corner-counts? train)))
     :record  (metrics/mean (map #(if (better? %) 1.0 0.0) uneven))
     :records recs}))

(defn rules
  [{:keys [red record records]}]
  [["coin flip" (constantly 0.5)]
   ["red corner" #(if (corner-counts? %) red 0.5)]
   ["better record" #(case (record-edge records %) 1 record -1 (- 1.0 record) 0.5)]])

(defn report
  [data]
  (let [model (fit data)
        parts (task/split (:fights data))]
    {:train-rates (select-keys model [:red :record])
     :rows        (for [p                  [:validation :test]
                        [label chance-red] (rules model)
                        :let               [rows (parts p)]]
                    (merge {:period p :baseline label}
                           (metrics/summary (map chance-red rows) (map task/red-won rows))))}))
