(ns scraper.dataset-test
  (:require [cheshire.core :as json]
            [clojure.test :refer [deftest is testing]]
            [scraper.archive :as archive]
            [scraper.dataset :as dataset]
            [scraper.fixtures :refer [event fight with-temp-dir]]))

(def semi-final
  (-> fight
      (assoc-in [:LiveFightDetail :FightId] 99)
      (assoc-in [:LiveFightDetail :FightOrder] 2)
      (assoc-in [:LiveFightDetail :Fighters 0 :Name :FirstName] "Alex")
      (assoc-in [:LiveFightDetail :Fighters 0 :WeighIn] 73.0)))

(def canceled-fight
  (-> fight
      (assoc-in [:LiveFightDetail :FightId] 98)
      (assoc-in [:LiveFightDetail :FightOrder] 3)
      (assoc-in [:LiveFightDetail :Status] "Canceled")))

(def tournament
  (assoc-in event [:LiveEventDetail :FightCard] [{:FightId 13063} {:FightId 99} {:FightId 98}]))

(defn write-archive!
  [dir]
  (let [events-dir (str dir "/events")
        fights-dir (str dir "/fights")]
    (archive/write-json! events-dir 1336 (json/generate-string tournament))
    (doseq [f [fight semi-final canceled-fight]]
      (archive/write-json! fights-dir (get-in f [:LiveFightDetail :FightId]) (json/generate-string f)))
    [events-dir fights-dir]))

(deftest age-test
  (testing "age on the day of the fight, not today"
    (is (= 28 (dataset/age "1992-02-17" "2020-09-16"))))

  (testing "birthday on the day of the fight"
    (is (= 30 (dataset/age "1990-09-16" "2020-09-16")))
    (is (= 29 (dataset/age "1990-09-17" "2020-09-16"))))

  (testing "unknown date of birth"
    (is (nil? (dataset/age nil "2020-09-16")))))

(deftest event-date-test
  (let [card [{:CardSegmentStartTime "2024-12-15T00:00Z"}]]
    (testing "events with card times get the local date where they happened"
      (is (= "2024-12-14" (dataset/event-date {:StartTime "2024-12-15T00:00Z" :TimeZone "GMT-05:00" :FightCard card})))
      (is (= "2018-02-11" (dataset/event-date {:StartTime "2018-02-10T23:30Z" :TimeZone "GMT+08:00" :FightCard card})))
      (is (= "2024-12-15" (dataset/event-date {:StartTime "2024-12-15T00:00Z" :TimeZone nil :FightCard card}))))
    (testing "old events have no card times and an unreliable start time, so the date stays as given"
      (is (= "1993-11-12" (dataset/event-date {:StartTime "1993-11-12T05:00Z" :TimeZone "GMT-07:00" :FightCard [{}]}))))))

(deftest positive-test
  (is (= 144.5 (dataset/positive 144.5)))
  (is (nil? (dataset/positive 0.0)))
  (is (nil? (dataset/positive nil))))

(deftest kebab-key-test
  (is (= :sig-strikes-landed (dataset/kebab-key :SigStrikesLanded)))
  (is (= :knockdowns (dataset/kebab-key :Knockdowns))))

(deftest scores-cell-test
  (is (= "29-28;28-29;29-28" (dataset/scores-cell [[29 28] [28 29] [29 28]])))
  (is (nil? (dataset/scores-cell nil))))

(deftest fight-row-test
  (is (= {:fight-id         13063
          :event-id         1336
          :event            "UFC 333: Volkanovski vs. Evloev"
          :organization     "Ultimate Fighting Championship"
          :date             "2026-10-24"
          :city             "Abu Dhabi"
          :country          "United Arab Emirates"
          :weight-class     "Featherweight"
          :title-fight      true
          :scheduled-rounds 5
          :card-segment     "Main"
          :fight-order      1
          :red-id           2824
          :red              "Alexander Volkanovski"
          :blue-id          3266
          :blue             "Movsar Evloev"
          :winner-id        2824
          :winner-corner    "Red"
          :method           "KO/TKO"
          :round            2
          :time             "4:54"
          :duration         594
          :scores           nil}
         (dataset/fight-row event fight))))

(deftest fighter-rows-test
  (let [[red blue] (dataset/fighter-rows "2026-10-24" fight)]
    (testing "one row per fighter, each pointing at the opponent"
      (is (= {:fight-id    13063
              :date        "2026-10-24"
              :fighter-id  2824
              :fighter     "Alexander Volkanovski"
              :corner      "Red"
              :opponent-id 3266
              :outcome     "Win"
              :age         38
              :weigh-in    144.5}
             (select-keys red [:fight-id :date :fighter-id :fighter :corner :opponent-id :outcome :age :weigh-in])))
      (is (= {:fighter-id 3266 :opponent-id 2824 :outcome "Loss" :age 32 :weigh-in 145.0}
             (select-keys blue [:fighter-id :opponent-id :outcome :age :weigh-in]))))

    (testing "the fighter's own stats, with times in seconds"
      (is (= {:sig-strikes-landed 56 :sig-strikes-attempted 110 :takedowns-landed 1 :control-time 104}
             (select-keys red [:sig-strikes-landed :sig-strikes-attempted :takedowns-landed :control-time])))
      (is (= {:sig-strikes-landed 40 :control-time 50}
             (select-keys blue [:sig-strikes-landed :control-time]))))

    (testing "only the stat columns are kept"
      (is (every? (set dataset/fighter-fight-columns) (keys red)))))

  (testing "a weigh-in of 0 means it is unknown"
    (let [[red] (dataset/fighter-rows "2026-10-24" (assoc-in fight [:LiveFightDetail :Fighters 0 :WeighIn] 0.0))]
      (is (nil? (:weigh-in red)))))

  (testing "stats that are all zero were not recorded, so they are left empty"
    (let [zero  (fn [stats] (update-vals stats #(if (number? %) 0 %)))
          fight (update-in fight [:LiveFightDetail :FightStats] (partial mapv #(assoc (zero %) :FighterId (:FighterId %))))
          [red] (dataset/fighter-rows "2026-10-24" fight)]
      (is (= "Win" (:outcome red)))
      (is (not-any? #(contains? red %) dataset/stat-columns)))))

(deftest fighter-profile-test
  (is (= {:fighter-id              2824
          :fighter                 "Alexander Volkanovski"
          :dob                     "1988-09-29"
          :height                  66.0
          :reach                   71.5
          :stance                  "Orthodox"
          :born-country            "Australia"
          :fighting-out-of-country "Australia"}
         (dataset/fighter-profile (get-in fight [:LiveFightDetail :Fighters 0]))))
  (is (= (set dataset/fighter-columns)
         (set (keys (dataset/fighter-profile (get-in fight [:LiveFightDetail :Fighters 0])))))))

(deftest add-records-test
  (is (= [[0 0 0 0] [0 0 0 0] [1 0 0 0] [0 1 0 0] [1 1 0 0] [1 1 0 1]]
         (map (juxt :wins-before :losses-before :draws-before :no-contests-before)
              (dataset/add-records [{:fighter-id 1 :outcome "Win"}
                                    {:fighter-id 2 :outcome "Loss"}
                                    {:fighter-id 1 :outcome "Loss"}
                                    {:fighter-id 2 :outcome "Draw"}
                                    {:fighter-id 1 :outcome "No Contest"}
                                    {:fighter-id 1 :outcome "Win"}])))))

(deftest build-test
  (with-temp-dir
    (fn [dir]
      (let [[events-dir fights-dir]                 (write-archive! dir)
            {:keys [fights fighter-fights fighters]} (dataset/build events-dir fights-dir)]
        (testing "canceled fights are left out"
          (is (= [99 13063] (map :fight-id fights))))

        (testing "a higher fight order on the same card happened earlier"
          (is (= [99 99 13063 13063] (map :fight-id fighter-fights))))

        (testing "the record counts only fights before this one"
          (is (= [[2824 0 0] [3266 0 0] [2824 1 0] [3266 0 1]]
                 (map (juxt :fighter-id :wins-before :losses-before) fighter-fights))))

        (testing "impossible values become nil, the other values stay"
          (is (= [nil 145.0 144.5 145.0] (map :weigh-in fighter-fights))))

        (testing "one row per fighter, with the profile from the latest fight"
          (is (= [2824 3266] (map :fighter-id fighters)))
          (is (= "Alexander Volkanovski" (:fighter (first fighters)))))))))

(deftest tables-test
  (with-temp-dir
    (fn [dir]
      (let [[events-dir fights-dir] (write-archive! dir)
            first-weigh-in          #(:weigh-in (first (:fighter-fights %)))]
        (testing "tables keeps the values as they came, build cleans them"
          (is (= 73.0 (first-weigh-in (dataset/tables events-dir fights-dir))))
          (is (nil? (first-weigh-in (dataset/build events-dir fights-dir)))))))))
