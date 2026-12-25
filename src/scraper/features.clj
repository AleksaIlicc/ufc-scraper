(ns scraper.features
  (:require [scraper.metrics :as metrics]
            [scraper.task :as task])
  (:import (java.time LocalDate)
           (java.time.temporal ChronoUnit)))

(def prior-minutes 15.0)

(def prior-strikes 50.0)

(def prior-takedowns 5.0)

(def prior-control 900.0)

(def ko-methods
  #{"KO/TKO" "TKO - Doctor's Stoppage"})

(def empty-history
  {:fights 0 :wins 0 :losses 0 :streak 0 :last-date nil
   :ko-wins 0 :sub-wins 0 :ko-losses 0 :sub-losses 0
   :stat-seconds 0 :sig-landed 0 :sig-attempted 0 :sig-absorbed 0 :sig-faced 0
   :td-landed 0 :td-attempted 0 :td-allowed 0 :td-faced 0
   :sub-attempts 0 :knockdowns 0 :knocked-down 0
   :control-seconds 0 :control 0 :controlled 0})

(def feature-keys
  [:elo :experience :win-rate :streak :debut :layoff :age :height :reach
   :ko-wins :sub-wins :ko-losses :sub-losses
   :sig-landed-pm :sig-absorbed-pm :sig-accuracy :sig-defense
   :td-pm :td-accuracy :td-defense :sub-attempts-pm
   :knockdowns-pm :knocked-down-pm :control :controlled])

(defn days-between
  [from to]
  (.between ChronoUnit/DAYS (LocalDate/parse from) (LocalDate/parse to)))

(defn next-streak
  [streak outcome]
  (case outcome
    "Win"  (if (pos? streak) (inc streak) 1)
    "Loss" (if (neg? streak) (dec streak) -1)
    0))

(defn add-result
  [history {:keys [outcome]} {:keys [method date]}]
  (let [win?  (= "Win" outcome)
        loss? (= "Loss" outcome)
        ko?   (contains? ko-methods method)
        sub?  (= "Submission" method)]
    (cond-> (-> history
                (update :fights inc)
                (update :streak next-streak outcome)
                (assoc :last-date date))
      win?             (update :wins inc)
      loss?            (update :losses inc)
      (and win? ko?)   (update :ko-wins inc)
      (and win? sub?)  (update :sub-wins inc)
      (and loss? ko?)  (update :ko-losses inc)
      (and loss? sub?) (update :sub-losses inc))))

(defn add-control
  [history row opponent duration]
  (if (and (:control-time row) (:control-time opponent))
    (-> history
        (update :control-seconds + duration)
        (update :control + (:control-time row))
        (update :controlled + (:control-time opponent)))
    history))

(defn add-stats
  [history row opponent {:keys [duration]}]
  (if (and (:sig-strikes-landed row) duration (pos? duration))
    (-> history
        (update :stat-seconds + duration)
        (update :sig-landed + (:sig-strikes-landed row))
        (update :sig-attempted + (:sig-strikes-attempted row))
        (update :sig-absorbed + (:sig-strikes-landed opponent))
        (update :sig-faced + (:sig-strikes-attempted opponent))
        (update :td-landed + (:takedowns-landed row))
        (update :td-attempted + (:takedowns-attempted row))
        (update :td-allowed + (:takedowns-landed opponent))
        (update :td-faced + (:takedowns-attempted opponent))
        (update :sub-attempts + (:submissions-attempted row))
        (update :knockdowns + (:knockdowns row))
        (update :knocked-down + (:knockdowns opponent))
        (add-control row opponent duration))
    history))

(defn add-fight
  [history row opponent fight]
  (-> history
      (add-result row fight)
      (add-stats row opponent fight)))

(defn shrink
  [value total prior weight]
  (/ (+ value (* prior weight)) (+ total weight)))

(defn ratio
  [a b]
  (if (pos? b) (/ a (double b)) 0.0))

(defn reach-line
  [profiles]
  (let [both   (filter #(and (:height %) (:reach %)) profiles)
        height (or (metrics/mean (map :height both)) 0.0)
        reach  (or (metrics/mean (map :reach both)) 0.0)
        slope  (ratio (reduce + (map #(* (- (:height %) height) (- (:reach %) reach)) both))
                      (reduce + (map #(Math/pow (- (:height %) height) 2) both)))]
    [(- reach (* slope height)) slope]))

(defn body-priors
  [fights rows profiles]
  (let [train (filter #(= :train (task/period %)) fights)
        ids   (distinct (mapcat (juxt :red-id :blue-id) train))
        known (keep profiles ids)]
    {:age        (metrics/mean (keep (comp :age rows)
                                     (mapcat (fn [{:keys [fight-id red-id blue-id]}]
                                               [[fight-id red-id] [fight-id blue-id]])
                                             train)))
     :height     (metrics/mean (keep :height known))
     :reach      (metrics/mean (keep :reach known))
     :reach-line (reach-line known)}))

(defn estimated-reach
  [{:keys [height reach]} priors]
  (let [[base slope] (:reach-line priors)]
    (cond reach  reach
          height (+ base (* slope height))
          :else  (:reach priors))))

(defn body-features
  [{:keys [age]} {:keys [height] :as profile} priors]
  {:age    (double (or age (:age priors)))
   :height (double (or height (:height priors)))
   :reach  (double (estimated-reach profile priors))})

(defn priors
  [fights rows]
  (let [totals  (reduce (fn [h {:keys [fight-id red-id blue-id] :as fight}]
                          (let [red  (rows [fight-id red-id])
                                blue (rows [fight-id blue-id])]
                            (-> h
                                (add-stats red blue fight)
                                (add-stats blue red fight))))
                        empty-history
                        (filter #(= :train (task/period %)) fights))
        minutes (/ (:stat-seconds totals) 60.0)]
    {:sig-pm        (ratio (:sig-landed totals) minutes)
     :sig-accuracy  (ratio (:sig-landed totals) (:sig-attempted totals))
     :td-pm         (ratio (:td-landed totals) minutes)
     :td-accuracy   (ratio (:td-landed totals) (:td-attempted totals))
     :sub-pm        (ratio (:sub-attempts totals) minutes)
     :knockdown-pm  (ratio (:knockdowns totals) minutes)
     :control-share (ratio (:control totals) (:control-seconds totals))}))

(defn fighter-features
  [history rating {:keys [date]} priors]
  (let [{:keys [fights wins losses last-date]} history
        minutes (/ (:stat-seconds history) 60.0)
        per-min (fn [total prior] (shrink (total history) minutes (prior priors) prior-minutes))
        share   #(/ (% history) (+ fights 1.0))
        control (:control-seconds history)]
    {:elo             rating
     :experience      (Math/log1p fights)
     :win-rate        (/ (+ wins 1.0) (+ wins losses 2.0))
     :streak          (double (:streak history))
     :debut           (if (zero? fights) 1.0 0.0)
     :layoff          (if last-date (min 3.0 (/ (days-between last-date date) 365.0)) 0.0)
     :ko-wins         (share :ko-wins)
     :sub-wins        (share :sub-wins)
     :ko-losses       (share :ko-losses)
     :sub-losses      (share :sub-losses)
     :sig-landed-pm   (per-min :sig-landed :sig-pm)
     :sig-absorbed-pm (per-min :sig-absorbed :sig-pm)
     :sig-accuracy    (shrink (:sig-landed history) (:sig-attempted history) (:sig-accuracy priors) prior-strikes)
     :sig-defense     (- 1.0 (shrink (:sig-absorbed history) (:sig-faced history) (:sig-accuracy priors) prior-strikes))
     :td-pm           (per-min :td-landed :td-pm)
     :td-accuracy     (shrink (:td-landed history) (:td-attempted history) (:td-accuracy priors) prior-takedowns)
     :td-defense      (- 1.0 (shrink (:td-allowed history) (:td-faced history) (:td-accuracy priors) prior-takedowns))
     :sub-attempts-pm (per-min :sub-attempts :sub-pm)
     :knockdowns-pm   (per-min :knockdowns :knockdown-pm)
     :knocked-down-pm (per-min :knocked-down :knockdown-pm)
     :control         (shrink (:control history) control (:control-share priors) prior-control)
     :controlled      (shrink (:controlled history) control (:control-share priors) prior-control)}))

(defn add-features
  [fights {:keys [fighter-fights fighters]}]
  (let [rows     (into {} (map (juxt (juxt :fight-id :fighter-id) identity)) fighter-fights)
        profiles (into {} (map (juxt :fighter-id identity)) fighters)
        priors   (merge (priors fights rows) (body-priors fights rows profiles))
        features (fn [history rating id row fight]
                   (merge (fighter-features history rating fight priors)
                          (body-features row (profiles id) priors)))
        step   (fn [{:keys [histories] :as state} {:keys [fight-id red-id blue-id red-elo blue-elo] :as fight}]
                 (let [red      (get histories red-id empty-history)
                       blue     (get histories blue-id empty-history)
                       red-row  (rows [fight-id red-id])
                       blue-row (rows [fight-id blue-id])]
                   (-> state
                       (update :fights conj (assoc fight
                                                   :red-features (features red red-elo red-id red-row fight)
                                                   :blue-features (features blue blue-elo blue-id blue-row fight)))
                       (assoc-in [:histories red-id] (add-fight red red-row blue-row fight))
                       (assoc-in [:histories blue-id] (add-fight blue blue-row red-row fight)))))]
    (:fights (reduce step {:fights [] :histories {}} fights))))

(defn difference
  [{:keys [red-features blue-features]}]
  (mapv #(- (red-features %) (blue-features %)) feature-keys))
