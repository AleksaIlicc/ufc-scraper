(ns scraper.task
  (:require [scraper.check :as check]))

(def validation-start "2018-01-01")

(def test-start "2022-01-01")

(def periods [:train :validation :test])

(def turnover-columns
  [:period :fights :fighters :new-fighters-% :gone-after-% :with-debut-% :with-ufc-debut-%
   :both-known-% :none-known-%])

(defn period
  [{:keys [date]}]
  (cond (neg? (compare date validation-start)) :train
        (neg? (compare date test-start))       :validation
        :else                                  :test))

(defn decided?
  [fight]
  (some? (:winner-id fight)))

(defn examples
  [fights]
  (filter #(and (check/ufc? %) (decided? %)) fights))

(defn red-won
  [{:keys [winner-id red-id]}]
  (if (= winner-id red-id) 1.0 0.0))

(defn split
  [fights]
  (group-by period (examples fights)))

(defn split-summary
  [fights]
  (let [parts (split fights)]
    (for [p     periods
          :let  [rows (parts p)]
          :when (seq rows)]
      {:period    p
       :fights    (count rows)
       :from      (:date (first rows))
       :to        (:date (last rows))
       :red-win-% (check/red-win-rate rows)})))

(defn first-dates
  ([rows] (first-dates rows false))
  ([rows later?]
   (reduce (fn [m [id date]]
             (update m id #(if (and % (= later? (pos? (compare date %)))) date (or % date))))
           {}
           rows)))

(defn appearances
  [fights]
  (mapcat (fn [{:keys [red-id blue-id date]}] [[red-id date] [blue-id date]]) fights))

(defn turnover
  [{:keys [fights]}]
  (let [all-dates  (appearances fights)
        first-date (first-dates all-dates)
        last-date  (reduce (fn [m [id date]] (update m id #(if (and % (pos? (compare % date))) % date))) {} all-dates)
        first-ufc  (first-dates (appearances (filter check/ufc? fights)))
        parts      (split fights)
        known?     #(neg? (compare (first-date %) validation-start))
        share      (fn [pred xs] (check/percent (count (filter pred xs)) (count xs)))]
    (for [p     periods
          :let  [rows (parts p)
                 ids  (distinct (mapcat (juxt :red-id :blue-id) rows))
                 both (fn [f] [(:red-id f) (:blue-id f)])]
          :when (seq rows)]
      {:period             p
       :fights             (count rows)
       :fighters           (count ids)
       :new-fighters-%     (share #(= p (period {:date (first-date %)})) ids)
       :gone-after-%       (when (not= p (last periods))
                             (share #(= p (period {:date (last-date %)})) ids))
       :with-debut-%       (share (fn [f] (some #(= (:date f) (first-date %)) (both f))) rows)
       :with-ufc-debut-%   (share (fn [f] (some #(= (:date f) (first-ufc %)) (both f))) rows)
       :both-known-%       (share (fn [f] (every? known? (both f))) rows)
       :none-known-%       (share (fn [f] (not-any? known? (both f))) rows)})))
