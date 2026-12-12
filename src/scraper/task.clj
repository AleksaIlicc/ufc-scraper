(ns scraper.task
  (:require [scraper.check :as check]))

(def validation-start "2018-01-01")

(def test-start "2022-01-01")

(def periods [:train :validation :test])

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
