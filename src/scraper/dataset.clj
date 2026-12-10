(ns scraper.dataset
  (:require [clojure.string :as str]
            [scraper.archive :as archive]
            [scraper.clean :as clean]
            [scraper.parse :as parse])
  (:import (java.time LocalDate OffsetDateTime Period ZoneOffset)))

(def fight-columns
  [:fight-id :event-id :event :organization :date :city :country
   :weight-class :title-fight :scheduled-rounds :card-segment :fight-order
   :red-id :red :blue-id :blue :winner-id :winner-corner
   :method :round :time :duration :scores])

(def stat-columns
  [:knockdowns
   :sig-strikes-landed :sig-strikes-attempted
   :total-strikes-landed :total-strikes-attempted
   :sig-head-strikes-landed :sig-body-strikes-landed :sig-leg-strikes-landed
   :sig-distance-strikes-landed :sig-clinch-strikes-landed :sig-ground-strikes-landed
   :takedowns-landed :takedowns-attempted
   :submissions-attempted :reversals :control-time])

(def fighter-fight-columns
  (into [:fight-id :date :fighter-id :fighter :corner :opponent-id :outcome
         :age :weigh-in
         :wins-before :losses-before :draws-before :no-contests-before]
        stat-columns))

(def fighter-columns
  [:fighter-id :fighter :dob :height :reach :stance :born-country :fighting-out-of-country])

(def activity-keys
  [:TotalStrikesAttempted :TakedownsAttempted :SubmissionsAttempted])

(def empty-record
  {:wins-before 0 :losses-before 0 :draws-before 0 :no-contests-before 0})

(def record-key
  {"Win" :wins-before "Loss" :losses-before "Draw" :draws-before "No Contest" :no-contests-before})

(defn positive
  [x]
  (when (and (number? x) (pos? x))
    x))

(defn zone-offset
  [time-zone]
  (when-let [[_ offset] (re-matches #"GMT([+-]\d{2}:\d{2})" (str time-zone))]
    (ZoneOffset/of offset)))

(defn event-date
  [{:keys [StartTime TimeZone FightCard]}]
  (let [offset (zone-offset TimeZone)]
    (if (and offset (some :CardSegmentStartTime FightCard))
      (str (.toLocalDate (.withOffsetSameInstant (OffsetDateTime/parse StartTime) offset)))
      (subs StartTime 0 10))))

(defn age
  [dob date]
  (when (seq dob)
    (.getYears (Period/between (LocalDate/parse dob) (LocalDate/parse date)))))

(defn kebab-key
  [k]
  (-> (name k)
      (str/replace #"([a-z0-9])([A-Z])" "$1-$2")
      str/lower-case
      keyword))

(defn stat-value
  [v]
  (if (string? v) (parse/clock->seconds v) v))

(defn fighter-stats
  [stats]
  (-> (update-keys stats kebab-key)
      (update-vals stat-value)
      (select-keys stat-columns)))

(defn stats-recorded?
  [fight-stats]
  (pos? (reduce + (for [stats fight-stats k activity-keys] (or (k stats) 0)))))

(defn scores-cell
  [scores]
  (some->> (seq scores) (map (partial str/join "-")) (str/join ";")))

(defn fight-row
  [event {{:keys [FightId Event FightOrder CardSegment Fighters Result WeightClass RuleSet Accolades]} :LiveFightDetail}]
  (let [[red blue] Fighters
        winner     (parse/winning-fighter Fighters)]
    {:fight-id         FightId
     :event-id         (:EventId Event)
     :event            (:Name Event)
     :organization     (get-in event [:LiveEventDetail :Organization :Name])
     :date             (event-date (:LiveEventDetail event))
     :city             (get-in Event [:Location :City])
     :country          (get-in Event [:Location :Country])
     :weight-class     (:Description WeightClass)
     :title-fight      (boolean (some #(= "Belt" (:Type %)) Accolades))
     :scheduled-rounds (:PossibleRounds RuleSet)
     :card-segment     CardSegment
     :fight-order      FightOrder
     :red-id           (:FighterId red)
     :red              (parse/fighter-name red)
     :blue-id          (:FighterId blue)
     :blue             (parse/fighter-name blue)
     :winner-id        (:FighterId winner)
     :winner-corner    (:Corner winner)
     :method           (:Method Result)
     :round            (:EndingRound Result)
     :time             (:EndingTime Result)
     :duration         (parse/fight-duration Result RuleSet)
     :scores           (scores-cell (parse/scorecards Fighters (:FightScores Result)))}))

(defn fighter-row
  [fight-id date stats fighter opponent]
  (merge {:fight-id    fight-id
          :date        date
          :fighter-id  (:FighterId fighter)
          :fighter     (parse/fighter-name fighter)
          :corner      (:Corner fighter)
          :opponent-id (:FighterId opponent)
          :outcome     (parse/outcome fighter)
          :age         (age (:DOB fighter) date)
          :weigh-in    (positive (:WeighIn fighter))}
         stats))

(defn fighter-rows
  [date {{:keys [FightId Fighters FightStats]} :LiveFightDetail}]
  (let [stats-by-id (if (stats-recorded? FightStats)
                      (into {} (map (juxt :FighterId fighter-stats)) FightStats)
                      {})
        [red blue]  Fighters]
    [(fighter-row FightId date (stats-by-id (:FighterId red)) red blue)
     (fighter-row FightId date (stats-by-id (:FighterId blue)) blue red)]))

(defn fighter-profile
  [fighter]
  {:fighter-id              (:FighterId fighter)
   :fighter                 (parse/fighter-name fighter)
   :dob                     (:DOB fighter)
   :height                  (positive (:Height fighter))
   :reach                   (positive (:Reach fighter))
   :stance                  (:Stance fighter)
   :born-country            (get-in fighter [:Born :Country])
   :fighting-out-of-country (get-in fighter [:FightingOutOf :Country])})

(defn fight-rows
  [event fight]
  {:fight    (fight-row event fight)
   :fighters (fighter-rows (event-date (:LiveEventDetail event)) fight)
   :profiles (mapv fighter-profile (get-in fight [:LiveFightDetail :Fighters]))})

(defn chronological-key
  [{:keys [date event-id fight-order]}]
  [date event-id (- fight-order)])

(defn add-records
  [rows]
  (first
   (reduce (fn [[out records] {:keys [fighter-id outcome] :as row}]
             (let [record (get records fighter-id empty-record)]
               [(conj out (merge row record))
                (assoc records fighter-id (cond-> record
                                            (record-key outcome) (update (record-key outcome) inc)))]))
           [[] {}]
           rows)))

(defn latest-profiles
  [profiles]
  (->> profiles
       (reduce #(assoc %1 (:fighter-id %2) %2) {})
       vals
       (sort-by :fighter-id)))

(defn archive-rows
  [events-dir fights-dir]
  (for [event-id (archive/archived-ids events-dir)
        :let     [event (parse/parse-json (archive/read-json events-dir event-id))]
        :when    (not (parse/canceled? event))
        fight-id (parse/fight-ids event)
        :let     [json (archive/read-json fights-dir fight-id)]
        :when    json
        :let     [fight (parse/parse-json json)]
        :when    (not (parse/fight-canceled? fight))]
    (fight-rows event fight)))

(defn tables
  [events-dir fights-dir]
  (let [rows (sort-by (comp chronological-key :fight) (archive-rows events-dir fights-dir))]
    {:fights         (mapv :fight rows)
     :fighter-fights (add-records (mapcat :fighters rows))
     :fighters       (latest-profiles (mapcat :profiles rows))}))

(defn build
  [events-dir fights-dir]
  (clean/clean clean/rules (tables events-dir fights-dir)))
