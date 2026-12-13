(ns scraper.baseline-test
  (:require [clojure.test :refer [deftest is testing]]
            [scraper.baseline :as baseline]
            [scraper.check :as check]))

(defn fight
  [id date red-id blue-id winner-id]
  {:fight-id id :date date :organization check/ufc :red-id red-id :blue-id blue-id :winner-id winner-id})

(def data
  {:fights         [(fight 1 "2009-01-01" 1 2 1)
                    (fight 2 "2011-01-01" 1 3 1)
                    (fight 3 "2012-01-01" 2 3 3)
                    (fight 4 "2019-01-01" 1 2 2)]
   :fighter-fights [{:fight-id 1 :fighter-id 1 :wins-before 0 :losses-before 0}
                    {:fight-id 1 :fighter-id 2 :wins-before 0 :losses-before 0}
                    {:fight-id 2 :fighter-id 1 :wins-before 1 :losses-before 0}
                    {:fight-id 2 :fighter-id 3 :wins-before 0 :losses-before 0}
                    {:fight-id 3 :fighter-id 2 :wins-before 0 :losses-before 1}
                    {:fight-id 3 :fighter-id 3 :wins-before 0 :losses-before 1}
                    {:fight-id 4 :fighter-id 1 :wins-before 2 :losses-before 0}
                    {:fight-id 4 :fighter-id 2 :wins-before 0 :losses-before 2}]})

(deftest win-rate-test
  (is (= 0.5 (baseline/win-rate {:wins-before 0 :losses-before 0})))
  (is (= 0.75 (baseline/win-rate {:wins-before 2 :losses-before 0}))))

(deftest fit-test
  (let [model (baseline/fit data)]
    (testing "the red rate counts only training fights from 2010-03 on"
      (is (= 0.5 (:red model))))
    (testing "the record rate counts only training fights where the records differ"
      (is (= 1.0 (:record model))))))

(deftest rules-test
  (let [[[_ coin] [_ red] [_ record]] (baseline/rules (baseline/fit data))
        late (fight 4 "2019-01-01" 1 2 2)]
    (is (= 0.5 (coin late)))
    (testing "the corner says nothing before 2010-03"
      (is (= 0.5 (red (fight 1 "2009-01-01" 1 2 1))))
      (is (= 0.5 (red late))))
    (is (= 1.0 (record late)))))
