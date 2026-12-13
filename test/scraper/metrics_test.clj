(ns scraper.metrics-test
  (:require [clojure.test :refer [deftest is testing]]
            [scraper.metrics :as metrics]))

(deftest accuracy-test
  (testing "the favourite wins, loses, or a 50% chance counts as half"
    (is (= 0.375 (metrics/accuracy [0.7 0.3 0.5 0.6] [1.0 1.0 0.0 0.0])))))

(deftest log-loss-test
  (testing "a coin flip scores ln 2"
    (is (< (Math/abs (- (Math/log 2.0) (metrics/log-loss [0.5 0.5] [1.0 0.0]))) 1e-12)))
  (testing "a sure mistake is large but finite"
    (is (< 20.0 (metrics/log-loss [0.0] [1.0]) 21.0))))

(deftest brier-test
  (is (= 0.25 (metrics/brier [0.5 0.5] [1.0 0.0])))
  (is (= 0.0 (metrics/brier [1.0 0.0] [1.0 0.0]))))

(deftest summary-test
  (is (= {:fights 2 :accuracy 1.0 :log-loss 0.2877 :brier 0.0625} (metrics/summary [0.75 0.75] [1.0 1.0]))))
