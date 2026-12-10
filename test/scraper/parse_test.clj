(ns scraper.parse-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [scraper.fixtures :refer [event fight fights-without-winner]]
            [scraper.parse :as parse]))

(deftest fight-summary-real-data-test
  (let [summaries (mapv parse/fight-summary (get-in event [:LiveEventDetail :FightCard]))
        by-order  (into {} (map (juxt :order identity)) summaries)]
    (testing "main event"
      (is (= {:order    1
              :segment  "Main"
              :status   "Final"
              :fighters ["Alexander Volkanovski" "Movsar Evloev"]
              :winner   "Alexander Volkanovski"
              :method   "KO/TKO"
              :round    2
              :time     "4:54"
              :duration 594
              :scores   nil}
             (by-order 1))))

    (testing "winner listed as the second fighter"
      (is (= {:order    6
              :segment  "Prelims1"
              :status   "Final"
              :fighters ["Azamat Murzakanov" "Dominick Reyes"]
              :winner   "Dominick Reyes"
              :method   "KO/TKO"
              :round    1
              :time     "2:40"
              :duration 160
              :scores   nil}
             (by-order 6))))

    (testing "five round decision lasts the full 25 minutes"
      (is (= {:method   "Decision - Unanimous"
              :duration 1500
              :scores   [[48 47] [48 47] [48 47]]}
             (select-keys (by-order 2) [:method :duration :scores]))))

    (testing "split decision"
      (is (= {:method "Decision - Split"
              :scores [[29 28] [28 29] [29 28]]}
             (select-keys (by-order 10) [:method :scores]))))

    (testing "scores follow the fighter order when the second fighter wins"
      (is (= {:fighters ["Bolaji Oki" "Daniel Santos"]
              :winner   "Daniel Santos"
              :scores   [[28 29] [28 29] [28 29]]}
             (select-keys (by-order 12) [:fighters :winner :scores]))))

    (testing "every finished fight has a winner who took part in it"
      (doseq [{:keys [order fighters winner]} summaries]
        (is (some #{winner} fighters) (str "fight " order))))

    (testing "only decisions have scorecards, one per judge"
      (doseq [{:keys [order method scores]} summaries]
        (if (str/starts-with? method "Decision")
          (is (= 3 (count scores)) (str "fight " order))
          (is (nil? scores) (str "fight " order)))))))

(deftest fight-summary-without-winner-test
  (let [{:keys [draw upcoming]} fights-without-winner]
    (testing "draw"
      (is (= {:status   "Final"
              :winner   nil
              :duration 900
              :scores   [[28 28] [28 28] [29 27]]}
             (select-keys (parse/fight-summary draw) [:status :winner :duration :scores]))))

    (testing "upcoming fight"
      (is (= {:status "Upcoming" :winner nil :method nil :duration nil :scores nil}
             (select-keys (parse/fight-summary upcoming) [:status :winner :method :duration :scores]))))))

(deftest finished-test
  (is (parse/finished? event))
  (is (parse/finished? (assoc-in event [:LiveEventDetail :Status] "Over")))
  (is (parse/finished? (assoc-in event [:LiveEventDetail :Status] "Canceled")))
  (is (not (parse/finished? (assoc-in event [:LiveEventDetail :Status] "Upcoming"))))
  (is (not (parse/finished? {:LiveEventDetail {}}))))

(deftest fight-finished-test
  (is (parse/fight-finished? fight))
  (is (parse/fight-finished? (assoc-in fight [:LiveFightDetail :Status] "Over")))
  (is (not (parse/fight-finished? (assoc-in fight [:LiveFightDetail :Status] "Upcoming"))))
  (is (not (parse/fight-finished? {:LiveFightDetail {}}))))

(deftest canceled-test
  (is (parse/canceled? (assoc-in event [:LiveEventDetail :Status] "Canceled")))
  (is (not (parse/canceled? event)))
  (is (parse/fight-canceled? (assoc-in fight [:LiveFightDetail :Status] "Canceled")))
  (is (not (parse/fight-canceled? fight))))

(deftest fighter-name-test
  (is (= "Alexander Volkanovski" (parse/fighter-name {:Name {:FirstName "Alexander" :LastName "Volkanovski"}})))
  (testing "16 fighters have only one name, which must not start with a space"
    (is (= "Rongzhu" (parse/fighter-name {:Name {:FirstName "" :LastName "Rongzhu"}})))
    (is (= "Rongzhu" (parse/fighter-name {:Name {:FirstName nil :LastName "Rongzhu"}})))))

(deftest winning-fighter-test
  (let [fighters (get-in fight [:LiveFightDetail :Fighters])]
    (is (= 2824 (:FighterId (parse/winning-fighter fighters))))
    (is (= "Win" (parse/outcome (first fighters))))
    (is (nil? (parse/winning-fighter (mapv #(assoc-in % [:Outcome :Outcome] "Draw") fighters))))))

(deftest clock->seconds-test
  (is (= 0 (parse/clock->seconds "0:00")))
  (is (= 294 (parse/clock->seconds "4:54")))
  (is (= 300 (parse/clock->seconds "5:00"))))

(deftest round-minutes-test
  (is (= [5 5 5] (parse/round-minutes {:Description "3 Rnd (5-5-5)"})))
  (is (= [10 5 5] (parse/round-minutes {:Description "3 Rnd (10-5-5)"})))
  (is (= [15 3 3] (parse/round-minutes {:Description "1 Rnd + 2OT (15-3-3)"})))
  (is (nil? (parse/round-minutes {:Description "No Time Limit"})))
  (is (nil? (parse/round-minutes nil))))

(deftest fight-duration-test
  (testing "earlier rounds count with their own length"
    (is (= 660 (parse/fight-duration {:EndingRound 2 :EndingTime "1:00"} {:Description "3 Rnd (10-5-5)"}))))

  (testing "five minute rounds when the rules do not say"
    (is (= 360 (parse/fight-duration {:EndingRound 2 :EndingTime "1:00"} {:Description "No Time Limit"})))
    (is (= 360 (parse/fight-duration {:EndingRound 2 :EndingTime "1:00"} nil))))

  (testing "one round without a time limit"
    (is (= 1272 (parse/fight-duration {:EndingRound 1 :EndingTime "21:12"} {:Description "No Time Limit"}))))

  (testing "a fight that has not ended"
    (is (nil? (parse/fight-duration {:EndingRound nil :EndingTime nil} {:Description "3 Rnd (5-5-5)"})))))

(deftest event-summary-test
  (let [summary (parse/event-summary event)]
    (is (= {:event "UFC 333: Volkanovski vs. Evloev"
            :start "2026-10-24T14:00Z"
            :venue "Etihad Arena - Abu Dhabi, United Arab Emirates"}
           (dissoc summary :fights)))
    (is (= 14 (count (:fights summary))))))
