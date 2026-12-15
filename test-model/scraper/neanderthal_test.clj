(ns scraper.neanderthal-test
  (:require [clojure.test :refer [deftest is]]
            [uncomplicate.neanderthal.core :refer [dot mm entry]]
            [uncomplicate.neanderthal.native :refer [dge dv]]))

(deftest backend-test
  (let [product (mm (dge 2 3 [1 2 3 4 5 6]) (dge 3 2 [1 3 5 7 9 11]))]
    (is (= [35.0 44.0 89.0 116.0]
           [(entry product 0 0) (entry product 1 0) (entry product 0 1) (entry product 1 1)])))
  (is (= 32.0 (dot (dv 1 2 3) (dv 4 5 6)))))
