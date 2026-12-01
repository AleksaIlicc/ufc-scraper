(ns scraper.archive-test
  (:require [clojure.test :refer [deftest is testing]]
            [scraper.archive :as archive]
            [scraper.fixtures :refer [with-temp-dir]]))

(deftest archive-test
  (with-temp-dir
    (fn [dir]
      (testing "an event that was never archived"
        (is (not (archive/archived? dir 1336)))
        (is (nil? (archive/read-json dir 1336))))

      (testing "returns exactly what was written"
        (archive/write-json! dir 1336 "{\"Name\":\"Jiří Procházka\"}")
        (is (archive/archived? dir 1336))
        (is (= "{\"Name\":\"Jiří Procházka\"}" (archive/read-json dir 1336)))))))

(deftest archived-ids-test
  (with-temp-dir
    (fn [dir]
      (testing "a folder that does not exist yet"
        (is (empty? (archive/archived-ids dir))))

      (testing "ids of archived files in numeric order, other files ignored"
        (archive/write-json! dir 1336 "{}")
        (archive/write-json! dir 2 "{}")
        (archive/write-json! dir "notes" "{}")
        (is (= [2 1336] (archive/archived-ids dir)))))))
