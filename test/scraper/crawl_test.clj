(ns scraper.crawl-test
  (:require [cheshire.core :as json]
            [clojure.test :refer [deftest is testing]]
            [scraper.api :as api]
            [scraper.archive :as archive]
            [scraper.crawl :as crawl]
            [scraper.fixtures :refer [event fight with-temp-dir]]))

(def event-json (json/generate-string event))

(def fight-json (json/generate-string fight))

(def missing-json "{\"LiveEventDetail\":{}}")

(def upcoming-json (json/generate-string (assoc-in event [:LiveEventDetail :Status] "Upcoming")))

(deftest load-event-test
  (with-temp-dir
    (fn [dir]
      (let [requests (atom [])]
        (with-redefs [api/fetch-event-json (fn [id]
                                             (swap! requests conj id)
                                             (case id
                                               2 missing-json
                                               3 upcoming-json
                                               event-json))]
          (testing "an event that is not archived yet is downloaded and archived as is"
            (is (= event (crawl/load-event! dir 1)))
            (is (= event-json (archive/read-json dir 1)))
            (is (= [1] @requests)))

          (testing "an archived event is read from the archive without a request"
            (reset! requests [])
            (is (= event (crawl/load-event! dir 1)))
            (is (= [] @requests)))

          (testing "a missing event is not archived"
            (is (= {:LiveEventDetail {}} (crawl/load-event! dir 2)))
            (is (nil? (archive/read-json dir 2))))

          (testing "an event that is not finished yet is not archived and is downloaded again next time"
            (reset! requests [])
            (crawl/load-event! dir 3)
            (crawl/load-event! dir 3)
            (is (nil? (archive/read-json dir 3)))
            (is (= [3 3] @requests))))))))

(deftest download-fight-test
  (with-temp-dir
    (fn [dir]
      (with-redefs [api/fetch-fight-json (fn [id] (if (= 2 id) "{\"LiveFightDetail\":{}}" fight-json))]
        (testing "a finished fight is archived as is"
          (is (= fight (crawl/download-fight! dir 13063)))
          (is (= fight-json (archive/read-json dir 13063))))

        (testing "a missing fight is not archived"
          (is (= {:LiveFightDetail {}} (crawl/download-fight! dir 2)))
          (is (nil? (archive/read-json dir 2))))))))

(deftest archived-fight-ids-test
  (with-temp-dir
    (fn [dir]
      (archive/write-json! dir 1336 event-json)
      (let [ids (crawl/archived-fight-ids dir)]
        (is (= 14 (count ids)))
        (is (= 13063 (first ids)))))))
