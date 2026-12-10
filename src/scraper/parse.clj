(ns scraper.parse
  (:require [cheshire.core :as json]
            [clojure.string :as str]))

(def default-round-minutes 5)

(def done-statuses #{"Final" "Over" "Canceled"})

(defn parse-json
  [body]
  (json/parse-string body true))

(defn missing?
  [event]
  (empty? (:LiveEventDetail event)))

(defn finished?
  [event]
  (contains? done-statuses (get-in event [:LiveEventDetail :Status])))

(defn canceled?
  [event]
  (= "Canceled" (get-in event [:LiveEventDetail :Status])))

(defn fight-ids
  [event]
  (mapv :FightId (get-in event [:LiveEventDetail :FightCard])))

(defn fight-missing?
  [fight]
  (empty? (:LiveFightDetail fight)))

(defn fight-finished?
  [fight]
  (contains? done-statuses (get-in fight [:LiveFightDetail :Status])))

(defn fight-canceled?
  [fight]
  (= "Canceled" (get-in fight [:LiveFightDetail :Status])))

(defn fighter-name
  [{{:keys [FirstName LastName]} :Name}]
  (str/join " " (remove str/blank? [FirstName LastName])))

(defn outcome
  [fighter]
  (get-in fighter [:Outcome :Outcome]))

(defn winning-fighter
  [fighters]
  (some #(when (= "Win" (outcome %)) %) fighters))

(defn winner
  [fighters]
  (some-> (winning-fighter fighters) fighter-name))

(defn clock->seconds
  [clock]
  (let [[minutes seconds] (map parse-long (str/split clock #":"))]
    (+ (* 60 minutes) seconds)))

(defn round-minutes
  [{:keys [Description]}]
  (when-let [[_ lengths] (re-find #"\(([\d-]+)\)" (or Description ""))]
    (mapv parse-long (str/split lengths #"-"))))

(defn fight-duration
  [{:keys [EndingRound EndingTime]} rule-set]
  (when (and EndingRound EndingTime)
    (let [minutes (round-minutes rule-set)]
      (+ (* 60 (reduce + (map #(get minutes % default-round-minutes) (range (dec EndingRound)))))
         (clock->seconds EndingTime)))))

(defn scorecards
  [fighters fight-scores]
  (let [fighter-ids (map :FighterId fighters)]
    (not-empty
     (mapv (fn [{judge-scores :Fighters}]
             (let [score-by-id (into {} (map (juxt :FighterId :Score)) judge-scores)]
               (mapv score-by-id fighter-ids)))
           fight-scores))))

(defn fight-summary
  [{:keys [FightOrder CardSegment Status Fighters Result RuleSet]}]
  {:order    FightOrder
   :segment  CardSegment
   :status   Status
   :fighters (mapv fighter-name Fighters)
   :winner   (winner Fighters)
   :method   (:Method Result)
   :round    (:EndingRound Result)
   :time     (:EndingTime Result)
   :duration (fight-duration Result RuleSet)
   :scores   (scorecards Fighters (:FightScores Result))})

(defn event-summary
  [{{:keys [Name StartTime Location FightCard]} :LiveEventDetail}]
  {:event  Name
   :start  StartTime
   :venue  (str (:Venue Location) " - " (:City Location) ", " (:Country Location))
   :fights (mapv fight-summary FightCard)})
