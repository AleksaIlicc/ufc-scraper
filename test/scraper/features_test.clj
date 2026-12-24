(ns scraper.features-test
  (:require [clojure.test :refer [deftest is testing]]
            [scraper.features :as features]))

(defn stats
  [landed attempted takedowns control]
  {:sig-strikes-landed landed :sig-strikes-attempted attempted
   :takedowns-landed takedowns :takedowns-attempted (* 2 takedowns)
   :submissions-attempted 0 :knockdowns 0 :control-time control})

(defn row
  [fight-id fighter-id outcome stat]
  (merge {:fight-id fight-id :fighter-id fighter-id :outcome outcome} stat))

(defn fight
  [fight-id date red-id blue-id method duration]
  {:fight-id fight-id :date date :red-id red-id :blue-id blue-id :method method :duration duration
   :red-elo 1500.0 :blue-elo 1500.0})

(def fights
  [(fight 1 "2001-01-01" 1 2 "KO/TKO" 120)
   (fight 2 "2002-01-01" 1 3 "Submission" 300)
   (fight 3 "2003-01-01" 2 1 "Decision - Unanimous" 900)])

(def fighter-fights
  [(row 1 1 "Win" (stats 20 40 1 30))
   (row 1 2 "Loss" (stats 5 20 0 0))
   (row 2 1 "Loss" (stats 10 30 0 0))
   (row 2 3 "Win" (stats 15 25 2 120))
   (row 3 2 "Win" (stats 60 120 1 200))
   (row 3 1 "Loss" (stats 40 100 0 10))])

(deftest next-streak-test
  (is (= [1 2 -1 -2 0] (rest (reductions features/next-streak 0 ["Win" "Win" "Loss" "Loss" "Draw"])))))

(deftest add-stats-test
  (let [mine    (stats 20 40 1 30)
        theirs  (stats 5 20 0 nil)
        history (features/add-stats features/empty-history mine theirs {:duration 120})]
    (testing "strikes the opponent landed are absorbed"
      (is (= {:stat-seconds 120 :sig-landed 20 :sig-absorbed 5 :sig-faced 20}
             (select-keys history [:stat-seconds :sig-landed :sig-absorbed :sig-faced]))))

    (testing "control counts only when both sides have it"
      (is (= 0 (:control-seconds history))))

    (testing "a fight without stats changes nothing"
      (is (= features/empty-history
             (features/add-stats features/empty-history {} {} {:duration 300}))))))

(deftest add-features-test
  (let [[first-fight second-fight third-fight] (features/add-features fights fighter-fights)
        debut  (:red-features first-fight)
        second (:red-features second-fight)
        third  (:blue-features third-fight)]
    (testing "a debut knows nothing about the fight itself"
      (is (= {:debut 1.0 :experience 0.0 :streak 0.0 :layoff 0.0 :ko-wins 0.0}
             (select-keys debut [:debut :experience :streak :layoff :ko-wins]))))

    (testing "the next fight sees the earlier result"
      (is (= {:debut 0.0 :streak 1.0 :layoff 1.0 :ko-wins 0.5}
             (select-keys second [:debut :streak :layoff :ko-wins])))
      (is (= (/ 2.0 3.0) (:win-rate second))))

    (testing "rates are pulled towards the average of the training years"
      (is (< (:sig-landed-pm second) (/ 20.0 2.0)))
      (is (> (:sig-landed-pm second) (/ (+ 20 5 10 15 60 40) (/ (+ 120 120 300 300 900 900) 60.0)))))

    (testing "a loss by submission shows up in the following fight"
      (is (= -1.0 (:streak third)))
      (is (= (/ 1.0 3.0) (:sub-losses third))))))
