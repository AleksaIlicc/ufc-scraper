(ns scraper.elo-test
  (:require [clojure.test :refer [deftest is testing]]
            [scraper.elo :as elo]))

(defn close?
  [a b]
  (< (Math/abs (- a b)) 1e-9))

(deftest expected-test
  (is (= 0.5 (elo/expected 1500.0 1500.0)))
  (is (close? 1.0 (+ (elo/expected 1600.0 1500.0) (elo/expected 1500.0 1600.0))))
  (testing "400 points is ten to one"
    (is (close? (/ 10.0 11.0) (elo/expected 1900.0 1500.0)))))

(deftest k-factor-test
  (let [opts (merge elo/default-opts {:k 30.0 :finish-k 1.5 :new-k 2.0 :new-fights 3})]
    (is (= 30.0 (elo/k-factor opts "Decision - Unanimous" 5)))
    (is (= 45.0 (elo/k-factor opts "KO/TKO" 5)))
    (is (= 90.0 (elo/k-factor opts "Submission" 0)))))

(deftest with-outcomes-test
  (is (= ["Win" "Draw"]
         (map :red-outcome (elo/with-outcomes [{:fight-id 1 :red-id 1} {:fight-id 2 :red-id 2}]
                                              [{:fight-id 1 :fighter-id 1 :outcome "Win"}
                                               {:fight-id 1 :fighter-id 2 :outcome "Loss"}
                                               {:fight-id 2 :fighter-id 2 :outcome "Draw"}])))))

(deftest rate-test
  (let [{:keys [fights-rated ratings fights]}
        (elo/rate {:k 32.0}
                  [{:red-id 1 :blue-id 2 :red-outcome "Win" :method "Decision - Unanimous"}
                   {:red-id 2 :blue-id 3 :red-outcome "Draw" :method "Decision - Split"}
                   {:red-id 1 :blue-id 3 :red-outcome "No Contest" :method "Overturned"}])]
    (testing "each fight keeps both ratings from before it"
      (is (= [1500.0 1484.0 1516.0] (map :red-elo fights-rated)))
      (is (= [1500.0 1500.0] (map :blue-elo (take 2 fights-rated))))
      (is (= (ratings 3) (:blue-elo (last fights-rated)))))
    (testing "the winner takes half of k from an equal opponent"
      (is (= 1516.0 (ratings 1))))
    (testing "a draw moves the lower rated fighter up and keeps the sum"
      (is (< 1484.0 (ratings 2)))
      (is (close? 2984.0 (+ (ratings 2) (ratings 3)))))
    (testing "a no contest changes nothing"
      (is (= {1 1 2 2 3 1} fights)))))

(deftest score-test
  (let [ufc    "Ultimate Fighting Championship"
        fights [{:fight-id 1 :date "2016-01-01" :organization ufc :red-id 1 :blue-id 2 :winner-id 1 :red-outcome "Win" :method "KO/TKO"}
                {:fight-id 2 :date "2019-01-01" :organization ufc :red-id 1 :blue-id 3 :winner-id 1 :red-outcome "Win" :method "Decision - Unanimous"}
                {:fight-id 3 :date "2019-02-01" :organization ufc :red-id 3 :blue-id 2 :winner-id 2 :red-outcome "Loss" :method "Submission"}]]
    (testing "only fights of the period are scored, with ratings from all earlier fights"
      (is (= 2 (:fights (elo/score {:k 32.0} fights :validation))))
      (testing "fighter 1 won before and is the right favourite; fighter 3 lost less points than 2 and is the wrong one"
        (is (= 0.5 (:accuracy (elo/score {:k 32.0} fights :validation))))))
    (testing "the grid is sorted by validation accuracy"
      (is (apply >= (map :accuracy (elo/tune fights)))))))

(deftest pool-by-year-test
  (let [rated [{:date "2016-01-01" :organization "Ultimate Fighting Championship" :red-id 1 :blue-id 2 :winner-id 1
                :red-elo 1500.0 :blue-elo 1500.0}
               {:date "2016-06-01" :organization "WEC" :red-id 1 :blue-id 3 :winner-id 3
                :red-elo 1600.0 :blue-elo 1500.0}]]
    (is (= [{:year "2016" :fighters 3 :debut-rating 1500 :mean-rating 1525 :ufc-mean 1500 :debut-share-% 75}]
           (elo/pool-by-year rated)))))

(deftest debut-rating-test
  (let [state {:ratings {1 1800.0 2 1600.0 3 1000.0} :last-dates {1 "2020-06-01" 2 "2020-01-01" 3 "2018-01-01"}}]
    (testing "a fixed start without debut-below"
      (is (= 1500.0 (elo/debut-rating {} state "2020-12-01"))))
    (testing "below the average of fighters active in the last year; fighter 3 is not active"
      (is (= 1500.0 (elo/debut-rating {:debut-below 200.0} state "2020-12-01"))))
    (testing "an empty pool falls back to 1500"
      (is (= 1500.0 (elo/debut-rating {:debut-below 200.0} {:ratings {} :last-dates {}} "1993-11-12"))))))
