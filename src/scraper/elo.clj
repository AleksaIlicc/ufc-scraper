(ns scraper.elo)

(def initial-rating 1500.0)

(def default-opts
  {:k 32.0 :finish-k 1.0 :new-k 1.0 :new-fights 0})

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

(defn rate-fight
  [opts {:keys [ratings fights] :as state} {:keys [red-id blue-id red-outcome method] :as fight}]
  (let [red   (get ratings red-id initial-rating)
        blue  (get ratings blue-id initial-rating)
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
          {:fights-rated [] :ratings {} :fights {}}
          fights))

(defn red-chance
  [{:keys [red-elo blue-elo]}]
  (expected red-elo blue-elo))
