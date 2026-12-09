(ns scraper.check
  (:require [clojure.string :as str]
            [scraper.dataset :as dataset]))

(def ufc "Ultimate Fighting Championship")

(defn percent
  [part total]
  (when (pos? total)
    (/ (Math/round (/ (* 1000.0 part) total)) 10.0)))

(defn decade
  [date]
  (str (subs date 0 3) "0s"))

(defn ufc?
  [fight]
  (= ufc (:organization fight)))

(defn red-win-rate
  [fights]
  (let [decided (filter :winner-id fights)]
    (percent (count (filter #(= "Red" (:winner-corner %)) decided)) (count decided))))

(defn winner-row
  [group fights]
  {:group       group
   :fights      (count fights)
   :with-winner (count (filter :winner-id fights))
   :no-winner   (count (remove :winner-id fights))
   :red-win-%   (red-win-rate fights)})

(defn winners
  [fights]
  [(winner-row "all" fights)
   (winner-row "UFC" (filter ufc? fights))
   (winner-row "other" (remove ufc? fights))])

(defn red-by-decade
  [fights]
  (for [[decade group] (sort-by key (group-by (comp decade :date) fights))
        :let           [ufc-group (filter ufc? group)]]
    {:decade        decade
     :fights        (count group)
     :red-win-%     (red-win-rate group)
     :ufc-fights    (count ufc-group)
     :ufc-red-win-% (red-win-rate ufc-group)}))

(defn blank?
  [v]
  (or (nil? v) (= "" v)))

(defn missing
  [table columns rows]
  (for [column columns
        :let   [n (count (filter #(blank? (get % column)) rows))]
        :when  (pos? n)]
    {:table table :column column :missing n :missing-% (percent n (count rows))}))

(defn missing-values
  [{:keys [fights fighter-fights fighters]}]
  (concat (missing "fights" dataset/fight-columns fights)
          (missing "fighter-fights" dataset/fighter-fight-columns fighter-fights)
          (missing "fighters" dataset/fighter-columns fighters)))

(defn value-range
  [k rows]
  (let [values (sort (keep k rows))]
    (when (seq values)
      [(first values) (last values)])))

(defn outside
  [k low high rows]
  (count (filter #(when-let [v (k %)] (not (<= low v high))) rows)))

(defn ranges
  [{:keys [fights fighter-fights fighters]}]
  {:date     (value-range :date fights)
   :age      (value-range :age fighter-fights)
   :weigh-in (value-range :weigh-in fighter-fights)
   :height   (value-range :height fighters)
   :reach    (value-range :reach fighters)
   :duration (value-range :duration fights)})

(defn problems
  [{:keys [fights fighter-fights fighters]}]
  (let [rows-per-fight (frequencies (map :fight-id fighter-fights))
        profile-ids    (set (map :fighter-id fighters))
        winner-in-fight? #(contains? (hash-set (:red-id %) (:blue-id %)) (:winner-id %))]
    {:winner-not-in-fight       (count (filter #(and (:winner-id %) (not (winner-in-fight? %))) fights))
     :same-fighter-both-corners (count (filter #(= (:red-id %) (:blue-id %)) fights))
     :fights-without-two-rows   (count (remove #(= 2 (rows-per-fight (:fight-id %))) fights))
     :win-rows-minus-winners    (- (count (filter #(= "Win" (:outcome %)) fighter-fights))
                                   (count (filter :winner-id fights)))
     :rows-without-profile      (count (remove (comp profile-ids :fighter-id) fighter-fights))
     :decisions-without-scores  (count (filter #(and (str/starts-with? (str (:method %)) "Decision") (blank? (:scores %))) fights))
     :zero-duration             (count (filter #(= 0 (:duration %)) fights))
     :age-outside-15-55         (outside :age 15 55 fighter-fights)
     :weigh-in-outside-100-450  (outside :weigh-in 100 450 fighter-fights)}))
