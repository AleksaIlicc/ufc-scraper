(ns scraper.logistic-test
  (:require [clojure.test :refer [deftest is testing]]
            [scraper.logistic :as logistic]
            [scraper.metrics :as metrics]))

(def rows
  [[0.5 -1.0] [1.5 0.3] [-0.2 0.8] [0.9 -1.4] [-1.1 0.4]])

(def ys
  [1.0 0.0 1.0 0.0 1.0])

(defn numeric-gradient
  [weights rows ys]
  (let [h 1e-5]
    (vec (for [i (range (count weights))]
           (/ (- (logistic/loss (update weights i + h) rows ys)
                 (logistic/loss (update weights i - h) rows ys))
              (* 2.0 h))))))

(deftest gradient-test
  (testing "the gradient matches the numeric one"
    (let [weights [0.3 -0.7]]
      (is (every? #(< (Math/abs (double %)) 1e-6)
                  (map - (logistic/gradient weights rows ys) (numeric-gradient weights rows ys)))))))

(deftest train-test
  (testing "learns a linear boundary"
    (let [points (for [a (range -5 6) b (range -5 6) :when (not= 0 (+ a b))] [(/ a 5.0) (/ b 5.0)])
          labels (map (fn [[a b]] (if (pos? (+ a b)) 1.0 0.0)) points)
          fitted (logistic/train {} points labels)]
      (is (< 0.98 (metrics/accuracy (logistic/probabilities fitted points) labels))))))
