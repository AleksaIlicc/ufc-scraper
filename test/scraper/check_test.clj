(ns scraper.check-test
  (:require [clojure.test :refer [deftest is testing]]
            [scraper.check :as check]))

(def fights
  [{:fight-id 1 :date "1995-03-11" :organization check/ufc :red-id 1 :blue-id 2
    :winner-id 1 :winner-corner "Red" :method "KO/TKO" :duration 60}
   {:fight-id 2 :date "2012-05-26" :organization check/ufc :red-id 3 :blue-id 4
    :winner-id 4 :winner-corner "Blue" :method "Decision - Unanimous" :duration 900}
   {:fight-id 3 :date "2012-07-14" :organization "Strikeforce" :red-id 5 :blue-id 6
    :method "Decision - Split" :scores "28-29;29-28;28-28" :duration 900}])

(def fighter-fights
  [{:fight-id 1 :fighter-id 1 :outcome "Win" :age 30 :weigh-in 200.0}
   {:fight-id 1 :fighter-id 2 :outcome "Loss" :age 25 :weigh-in 210.0}
   {:fight-id 2 :fighter-id 3 :outcome "Loss" :age 4 :weigh-in 155.0}
   {:fight-id 2 :fighter-id 4 :outcome "Win" :age 29 :weigh-in 155.0}
   {:fight-id 3 :fighter-id 5 :outcome "Draw" :age 31 :weigh-in 73.0}
   {:fight-id 3 :fighter-id 6 :outcome "Draw" :weigh-in 185.0}])

(def fighters
  (map #(hash-map :fighter-id %) (range 1 7)))

(def data
  {:fights fights :fighter-fights fighter-fights :fighters fighters})

(deftest percent-test
  (is (= 33.3 (check/percent 1 3)))
  (is (= 100.0 (check/percent 2 2)))
  (is (nil? (check/percent 0 0))))

(deftest winners-test
  (is (= [{:group "all" :fights 3 :with-winner 2 :no-winner 1 :red-win-% 50.0}
          {:group "UFC" :fights 2 :with-winner 2 :no-winner 0 :red-win-% 50.0}
          {:group "other" :fights 1 :with-winner 0 :no-winner 1 :red-win-% nil}]
         (check/winners fights))))

(deftest red-by-decade-test
  (is (= [{:decade "1990s" :fights 1 :red-win-% 100.0 :ufc-fights 1 :ufc-red-win-% 100.0}
          {:decade "2010s" :fights 2 :red-win-% 0.0 :ufc-fights 1 :ufc-red-win-% 0.0}]
         (check/red-by-decade fights))))

(deftest missing-test
  (is (= [{:table "fights" :column :winner-id :missing 1 :missing-% 33.3}
          {:table "fights" :column :scores :missing 2 :missing-% 66.7}]
         (check/missing "fights" [:fight-id :winner-id :scores] fights)))
  (is (= 1 (:missing (first (check/missing "t" [:x] [{:x ""} {:x "a"}]))))))

(deftest ranges-test
  (is (= {:date     ["1995-03-11" "2012-07-14"]
          :age      [4 31]
          :weigh-in [73.0 210.0]
          :height   nil
          :reach    nil
          :duration [60 900]}
         (check/ranges data))))

(deftest problems-test
  (testing "consistent data"
    (is (= {:winner-not-in-fight       0
            :same-fighter-both-corners 0
            :fights-without-two-rows   0
            :win-rows-minus-winners    0
            :rows-without-profile      0
            :decisions-without-scores  1
            :zero-duration             0
            :age-outside-15-55         1
            :weigh-in-outside-100-450  1}
           (check/problems data))))

  (testing "broken rows are counted"
    (let [broken (-> data
                     (update :fights conj {:fight-id 4 :date "2020-01-01" :red-id 7 :blue-id 7 :winner-id 9 :duration 0})
                     (update :fighter-fights conj {:fight-id 4 :fighter-id 7 :outcome "Win"}))]
      (is (= {:winner-not-in-fight       1
              :same-fighter-both-corners 1
              :fights-without-two-rows   1
              :win-rows-minus-winners    0
              :rows-without-profile      1
              :zero-duration             1}
             (select-keys (check/problems broken)
                          [:winner-not-in-fight :same-fighter-both-corners :fights-without-two-rows
                           :win-rows-minus-winners :rows-without-profile :zero-duration]))))))

(deftest web-check-test
  (testing "the winner is read from the written result"
    (is (= "Murilo Bustamante" (check/web-winner "Murilo Bustamante def. Yoji Anjo, Submission (arm-triangle choke), R2 0:31")))
    (is (nil? (check/web-winner "Eddie Alvarez vs. Dustin Poirier, No Contest (illegal knees, ruled accidental), R2 4:12"))))
  (testing "names match without accents and in any order"
    (is (check/same-name? "José Aldo" "Jose Aldo"))
    (is (check/same-name? "Danaa Batgerel" "Batgerel Danaa"))
    (is (not (check/same-name? "Kevin Natividad" "Batgerel Danaa"))))
  (let [fights [{:fight-id 7 :date "2021-04-24" :red-id 1 :red "Batgerel Danaa" :blue-id 2 :blue "Kevin Natividad" :winner-id 1}
                {:fight-id 8 :date "2017-05-13" :red-id 3 :red "Eddie Alvarez" :blue-id 4 :blue "Dustin Poirier"}]
        rows   [{:fight-id "7" :real-result "Danaa Batgerel def. Kevin Natividad, TKO (punches), R1 0:50" :method-ok "yes" :round-time-ok "yes"}
                {:fight-id "8" :real-result "Eddie Alvarez vs. Dustin Poirier, No Contest, R2 4:12" :method-ok "yes" :round-time-ok "no"}
                {:fight-id "9" :real-result "A def. B" :method-ok "yes" :round-time-ok "yes"}]
        checked (check/web-check rows fights)]
    (testing "a winner, a no contest with no winner on both sides, and a fight that is not in the dataset"
      (is (= [true true false] (map :winner-ok checked)))
      (is (= {:fights 3 :winner-agrees 2 :method-agrees 3 :time-agrees 2} (check/web-check-summary checked))))))

(deftest same-day-test
  (let [fights         [{:fight-id 1 :date "1994-03-11" :event "UFC 2" :organization check/ufc}
                        {:fight-id 2 :date "1994-03-11" :event "UFC 2" :organization check/ufc}
                        {:fight-id 3 :date "2015-09-19" :event "Bellator 142" :organization "Bellator MMA"}
                        {:fight-id 4 :date "2015-09-19" :event "Other show" :organization "Bellator MMA"}
                        {:fight-id 5 :date "2020-01-18" :event "UFC 246" :organization check/ufc}]
        fighter-fights [{:fight-id 1 :fighter-id 1 :date "1994-03-11"}
                        {:fight-id 2 :fighter-id 1 :date "1994-03-11"}
                        {:fight-id 3 :fighter-id 2 :date "2015-09-19"}
                        {:fight-id 4 :fighter-id 2 :date "2015-09-19"}
                        {:fight-id 5 :fighter-id 3 :date "2020-01-18"}]
        rows           (check/same-day fights fighter-fights)]
    (testing "a tournament is one event, two events on one day are flagged"
      (is (= [{:date "1994-03-11" :event "UFC 2" :organization check/ufc :fighters 1 :one-event true}
              {:date "2015-09-19" :event "Bellator 142 + Other show" :organization "Bellator MMA" :fighters 1 :one-event false}]
             rows)))
    (testing "the summary"
      (is (= {:events 2 :fighters 2 :ufc-events 1 :last-ufc "1994-03-11 UFC 2"
              :last "2015-09-19 Bellator 142 + Other show" :different-events 1}
             (check/same-day-summary rows))))))
