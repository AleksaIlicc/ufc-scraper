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
