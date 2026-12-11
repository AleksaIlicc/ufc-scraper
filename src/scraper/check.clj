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

(defn same-day
  [fights fighter-fights]
  (let [by-id (into {} (map (juxt :fight-id identity)) fights)
        twice (for [[_ rows] (group-by (juxt :fighter-id :date) fighter-fights)
                    :when (> (count rows) 1)]
                (map (comp by-id :fight-id) rows))]
    (sort-by :date
             (for [[events group] (group-by #(set (map :event %)) twice)
                   :let [fight (ffirst group)]]
               {:date         (:date fight)
                :event        (str/join " + " (sort events))
                :organization (:organization fight)
                :fighters     (count group)
                :one-event    (= 1 (count events))}))))

(defn same-day-summary
  [rows]
  (let [ufc-rows (filter #(= ufc (:organization %)) rows)]
    {:events          (count rows)
     :fighters        (reduce + (map :fighters rows))
     :ufc-events      (count ufc-rows)
     :last-ufc        (str (:date (last ufc-rows)) " " (:event (last ufc-rows)))
     :last            (str (:date (last rows)) " " (:event (last rows)))
     :different-events (count (remove :one-event rows))}))

(def web-check-file "checks/web-check-40-fights.tsv")

(defn read-tsv
  [file]
  (let [[header & lines] (str/split-lines (slurp file))
        ks               (map #(keyword (str/replace % "_" "-")) (str/split header #"\t"))]
    (mapv #(zipmap ks (str/split % #"\t")) lines)))

(defn plain
  [s]
  (-> (java.text.Normalizer/normalize (str s) java.text.Normalizer$Form/NFD)
      (str/replace #"\p{M}" "")
      str/lower-case
      (str/replace #"[^a-z]" "")))

(defn same-name?
  [a b]
  (let [parts #(sort (remove str/blank? (map plain (str/split (str %) #"[\s-]+"))))]
    (= (parts a) (parts b))))

(defn web-winner
  [result]
  (second (re-find #"^(.+?) def\. " result)))

(defn our-winner
  [{:keys [winner-id red-id red blue]}]
  (when winner-id
    (if (= winner-id red-id) red blue)))

(defn web-check
  [rows fights]
  (let [by-id (into {} (map (juxt :fight-id identity)) fights)]
    (for [{:keys [fight-id real-result method-ok round-time-ok]} rows
          :let [fight (by-id (parse-long fight-id))]]
      {:fight-id      (parse-long fight-id)
       :date          (:date fight)
       :winner-ok     (and (some? fight) (same-name? (web-winner real-result) (our-winner fight)))
       :method-ok     (= "yes" method-ok)
       :round-time-ok (= "yes" round-time-ok)
       :web           real-result})))

(defn web-check-summary
  [checked]
  {:fights         (count checked)
   :winner-agrees  (count (filter :winner-ok checked))
   :method-agrees  (count (filter :method-ok checked))
   :time-agrees    (count (filter :round-time-ok checked))})
