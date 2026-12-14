(ns scraper.elo
  (:require [scraper.metrics :as metrics]
            [scraper.task :as task]))

(def initial-rating 1500.0)

(def default-opts
  {:k 32.0 :finish-k 1.0 :new-k 1.0 :new-fights 0 :debut-below nil})

(def active-days 365)

(def outcome-score
  {"Win" 1.0 "Loss" 0.0 "Draw" 0.5})

(def finish-methods
  #{"KO/TKO" "Submission" "TKO - Doctor's Stoppage"})

(defn expected
  [rating opponent]
  (/ 1.0 (+ 1.0 (Math/pow 10.0 (/ (- opponent rating) 400.0)))))

(defn k-factor
  [{:keys [k finish-k new-k new-fights]} method fights]
  (cond-> k
    (finish-methods method) (* finish-k)
    (< fights new-fights)   (* new-k)))

(defn with-outcomes
  [fights fighter-fights]
  (let [outcomes (into {} (map (juxt (juxt :fight-id :fighter-id) :outcome)) fighter-fights)]
    (mapv #(assoc % :red-outcome (outcomes [(:fight-id %) (:red-id %)])) fights)))

(defn debut-rating
  [{:keys [debut-below]} {:keys [ratings last-dates]} date]
  (if-not debut-below
    initial-rating
    (let [since  (str (.minusDays (java.time.LocalDate/parse date) active-days))
          active (keep (fn [[id last]] (when (not (neg? (compare last since))) (ratings id))) last-dates)]
      (if (seq active)
        (- (metrics/mean active) debut-below)
        initial-rating))))

(defn rate-fight
  [opts {:keys [ratings fights] :as state} {:keys [red-id blue-id red-outcome method date] :as fight}]
  (let [red   (or (ratings red-id) (debut-rating opts state date))
        blue  (or (ratings blue-id) (debut-rating opts state date))
        state (-> state
                  (assoc-in [:last-dates red-id] date)
                  (assoc-in [:last-dates blue-id] date))
        score (outcome-score red-outcome)
        state (update state :fights-rated conj (assoc fight :red-elo red :blue-elo blue))]
    (if score
      (let [change (- score (expected red blue))]
        (-> state
            (assoc-in [:ratings red-id] (+ red (* change (k-factor opts method (get fights red-id 0)))))
            (assoc-in [:ratings blue-id] (- blue (* change (k-factor opts method (get fights blue-id 0)))))
            (update-in [:fights red-id] (fnil inc 0))
            (update-in [:fights blue-id] (fnil inc 0))))
      state)))

(defn rate
  [opts fights]
  (reduce (partial rate-fight (merge default-opts opts))
          {:fights-rated [] :ratings {} :fights {} :last-dates {}}
          fights))

(defn red-chance
  [{:keys [red-elo blue-elo]}]
  (expected red-elo blue-elo))

(def grid
  (for [k           [32.0 64.0 96.0 128.0 192.0 256.0 384.0 512.0]
        finish-k    [1.0 1.5]
        new-k       [1.0 2.0]
        debut-below [nil 100.0 200.0]]
    {:k k :finish-k finish-k :new-k new-k :new-fights 5 :debut-below debut-below}))

(defn score
  [opts fights period]
  (let [rows (filter #(= period (task/period %)) (task/examples (:fights-rated (rate opts fights))))]
    (metrics/summary (map red-chance rows) (map task/red-won rows))))

(defn tune
  [fights]
  (->> grid
       (map #(merge % (score % fights :validation)))
       (sort-by (comp - :accuracy))))

(defn pool-by-year
  [fights-rated]
  (let [first-date (task/first-dates (task/appearances fights-rated))
        debut?     (fn [[id _ date]] (= date (first-date id)))]
    (for [[year rows] (sort-by key (group-by #(subs (:date %) 0 4) fights-rated))
          :let        [sides (mapcat (fn [f] [[(:red-id f) (:red-elo f) (:date f)] [(:blue-id f) (:blue-elo f) (:date f)]]) rows)
                       ufc   (task/examples rows)
                       mean  #(Math/round (double (metrics/mean %)))]]
      {:year          year
       :fighters      (count (distinct (map first sides)))
       :debut-rating  (some->> (seq (map second (filter debut? sides))) mean)
       :mean-rating   (mean (map second sides))
       :ufc-mean      (some->> (seq (mapcat (juxt :red-elo :blue-elo) ufc)) mean)
       :debut-share-% (Math/round (* 100.0 (/ (count (filter debut? sides)) (count sides))))})))
