(ns scraper.core-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [scraper.archive :as archive]
            [scraper.core :as core]
            [scraper.crawl :as crawl]
            [scraper.fixtures :refer [event fight]]))

(deftest format-scores-test
  (is (= "29-28, 28-29, 29-28" (core/format-scores [[29 28] [28 29] [29 28]])))
  (is (= "" (core/format-scores nil))))

(deftest main-test
  (let [requested-id (atom nil)]
    (with-redefs [crawl/load-event! (fn [_ id] (reset! requested-id id) event)]
      (testing "loads the default event when no id is given"
        (with-out-str (core/-main))
        (is (= core/default-event-id @requested-id)))

      (testing "loads the event id passed on the command line"
        (with-out-str (core/-main "1337"))
        (is (= 1337 @requested-id))))))

(deftest event-line-test
  (is (= "1336 | UFC 333: Volkanovski vs. Evloev | 2026-10-24T14:00Z | 14 fights"
         (core/event-line 1336 event)))
  (is (= "1339 missing" (core/event-line 1339 {:LiveEventDetail {}}))))

(deftest main-range-test
  (let [requested-ids (atom [])
        pauses        (atom 0)]
    (with-redefs [core/throttle!    #(swap! pauses inc)
                  archive/archived? (fn [_ id] (= 1338 id))
                  crawl/load-event! (fn [_ id]
                                      (swap! requested-ids conj id)
                                      (case id
                                        1339 {:LiveEventDetail {}}
                                        1340 (throw (ex-info "clj-http: status 503" {:status 503}))
                                        event))]
      (let [output (with-out-str (core/-main "1338" "1341"))]
        (testing "every id in the range is loaded, even after a failed request"
          (is (= [1338 1339 1340 1341] @requested-ids)))

        (testing "one line per id, with the error for a failed request"
          (is (= ["1338 | UFC 333: Volkanovski vs. Evloev | 2026-10-24T14:00Z | 14 fights"
                  "1339 missing"
                  "1340 error: clj-http: status 503"
                  "1341 | UFC 333: Volkanovski vs. Evloev | 2026-10-24T14:00Z | 14 fights"]
                 (str/split-lines output))))

        (testing "pauses only after ids that were not in the archive"
          (is (= 3 @pauses)))))))

(deftest fight-line-test
  (is (= "13063 | UFC 333: Volkanovski vs. Evloev | Alexander Volkanovski vs Movsar Evloev"
         (core/fight-line 13063 fight)))
  (is (= "99 missing" (core/fight-line 99 {:LiveFightDetail {}}))))

(deftest main-fights-test
  (let [downloaded (atom [])
        pauses     (atom 0)]
    (with-redefs [core/throttle!           #(swap! pauses inc)
                  crawl/archived-fight-ids (constantly [13063 13064 13065])
                  archive/archived?        (fn [_ id] (= 13064 id))
                  crawl/download-fight!    (fn [_ id]
                                             (swap! downloaded conj id)
                                             (if (= 13065 id)
                                               (throw (ex-info "clj-http: status 503" {:status 503}))
                                               fight))]
      (let [output (with-out-str (core/-main "fights"))]
        (testing "downloads only fights that are not archived yet"
          (is (= [13063 13065] @downloaded)))

        (testing "one line per downloaded fight, with the error for a failed request"
          (is (= ["13063 | UFC 333: Volkanovski vs. Evloev | Alexander Volkanovski vs Movsar Evloev"
                  "13065 error: clj-http: status 503"]
                 (str/split-lines output))))

        (testing "pauses after every request"
          (is (= 2 @pauses)))))))
