(ns scraper.clean-test
  (:require [clojure.test :refer [deftest is testing]]
            [scraper.clean :as clean]))

(deftest valid-test
  (is (clean/valid? {:low 15 :high 55} 15))
  (is (clean/valid? {:low 15 :high 55} 55))
  (is (not (clean/valid? {:low 15 :high 55} 4)))
  (is (not (clean/valid? {:low 15 :high 55} 56)))
  (is (clean/valid? {:low 1 :high nil} 3000))
  (is (not (clean/valid? {:low 1 :high nil} 0))))

(deftest breaks-test
  (let [rule {:column :age :low 15 :high 55}]
    (is (clean/breaks? rule {:age 4}))
    (is (not (clean/breaks? rule {:age 30})))
    (is (not (clean/breaks? rule {:age nil})))
    (is (not (clean/breaks? rule {})))))

(deftest clean-row-test
  (let [age-rule [{:column :age :low 15 :high 55}]]
    (testing "a value outside the range becomes nil and keeps its key"
      (is (= {:fighter "Angelo Antonio" :age nil}
             (clean/clean-row age-rule {:fighter "Angelo Antonio" :age 4}))))

    (testing "valid and missing values stay as they are"
      (is (= {:age 30} (clean/clean-row age-rule {:age 30})))
      (is (= {:age nil} (clean/clean-row age-rule {:age nil})))
      (is (= {:fighter "Alex"} (clean/clean-row age-rule {:fighter "Alex"}))))))

(deftest clean-test
  (let [data    {:fights         [{:fight-id 5399 :duration 0}
                                  {:fight-id 13063 :duration 294}]
                 :fighter-fights [{:fight-id 2216 :age 4 :weigh-in 155.0}
                                  {:fight-id 3981 :age 29 :weigh-in 73.0}]
                 :fighters       [{:fighter-id 2824 :height 66.0}]}
        cleaned (clean/clean clean/rules data)]
    (testing "every rule cleans its own table"
      (is (= [nil 294] (map :duration (:fights cleaned))))
      (is (= [nil 29] (map :age (:fighter-fights cleaned))))
      (is (= [155.0 nil] (map :weigh-in (:fighter-fights cleaned)))))

    (testing "rows are never dropped, and a table without rules stays as it is"
      (is (= (update-vals data count) (update-vals cleaned count)))
      (is (= (:fighters data) (:fighters cleaned))))))

(deftest range-text-test
  (is (= "15-55" (clean/range-text {:low 15 :high 55})))
  (is (= "at least 1" (clean/range-text {:low 1 :high nil})))
  (is (= "at most 450" (clean/range-text {:low nil :high 450}))))

(deftest report-test
  (let [data {:fights         [{:fight-id 5399 :duration 0}
                               {:fight-id 13063 :duration 294}]
              :fighter-fights [{:fight-id 3980 :weigh-in 77.0}
                               {:fight-id 3980 :weigh-in 74.0}
                               {:fight-id 3981 :weigh-in 73.0}
                               {:fight-id 2216 :age 4 :weigh-in 155.0}]}]
    (is (= [{:table :fighter-fights :column :age :valid "15-55" :cleaned 1 :fights [2216]}
            {:table :fighter-fights :column :weigh-in :valid "100-450" :cleaned 3 :fights [3980 3981]}
            {:table :fights :column :duration :valid "at least 1" :cleaned 1 :fights [5399]}]
           (map #(dissoc % :reason) (clean/report clean/rules data))))))
