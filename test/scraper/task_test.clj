(ns scraper.task-test
  (:require [clojure.test :refer [deftest is testing]]
            [scraper.check :as check]
            [scraper.task :as task]))

(def fights
  [{:fight-id 1 :date "2017-12-31" :organization check/ufc :red-id 1 :blue-id 2 :winner-id 1 :winner-corner "Red"}
   {:fight-id 2 :date "2018-01-01" :organization check/ufc :red-id 3 :blue-id 4 :winner-id 4 :winner-corner "Blue"}
   {:fight-id 3 :date "2019-05-05" :organization check/ufc :red-id 5 :blue-id 6}
   {:fight-id 4 :date "2020-02-02" :organization "Bellator MMA" :red-id 7 :blue-id 8 :winner-id 7 :winner-corner "Red"}
   {:fight-id 5 :date "2022-01-01" :organization check/ufc :red-id 1 :blue-id 3 :winner-id 1 :winner-corner "Red"}])

(deftest period-test
  (testing "the first day of a period belongs to it"
    (is (= [:train :validation :validation :validation :test] (map task/period fights)))))

(deftest examples-test
  (testing "only UFC fights with a winner"
    (is (= [1 2 5] (map :fight-id (task/examples fights)))))
  (testing "the label says whether red won"
    (is (= [1.0 0.0 1.0] (map task/red-won (task/examples fights))))))

(deftest split-summary-test
  (is (= [{:period :train :fights 1 :from "2017-12-31" :to "2017-12-31" :red-win-% 100.0}
          {:period :validation :fights 1 :from "2018-01-01" :to "2018-01-01" :red-win-% 0.0}
          {:period :test :fights 1 :from "2022-01-01" :to "2022-01-01" :red-win-% 100.0}]
         (task/split-summary fights))))
