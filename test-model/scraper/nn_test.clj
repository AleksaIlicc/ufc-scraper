(ns scraper.nn-test
  (:require [clojure.test :refer [deftest is testing]]
            [uncomplicate.neanderthal.core :refer [entry entry! mrows ncols zero]]
            [scraper.nn :as nn]))

(def rows
  [[0.5 -1.0 2.0] [1.5 0.3 -0.7] [-0.2 0.8 0.1] [0.9 -1.4 0.6] [-1.1 0.4 -0.3]])

(def ys
  [1.0 0.0 1.0 0.0 1.0])

(defn entries
  [m]
  (vec (for [j (range (ncols m)) i (range (mrows m))] (entry m i j))))

(defn numeric-gradient
  [layers x param]
  (let [h 1e-5]
    (vec (for [j (range (ncols param)) i (range (mrows param))]
           (let [original (entry param i j)
                 loss-at  #(do (entry! param i j %) (nn/loss layers x ys))
                 up       (loss-at (+ original h))
                 down     (loss-at (- original h))]
             (entry! param i j original)
             (/ (- up down) (* 2.0 h)))))))

(defn close?
  [a b]
  (every? #(< (Math/abs (double %)) 1e-6) (map - a b)))

(deftest forward-test
  (testing "one probability for every example"
    (let [chances (nn/probabilities (nn/network 7 [3 4 1]) (nn/matrix rows))]
      (is (= 5 (count chances)))
      (is (every? #(< 0.0 % 1.0) chances)))))

(deftest gradient-test
  (testing "backpropagation matches numeric gradients of weights and biases"
    (let [layers (nn/network 7 [3 4 1])
          x      (nn/matrix rows)
          ws     (nn/workspace layers (count rows))
          grads  (mapv #(update-vals % zero) layers)]
      (nn/forward! layers ws x)
      (nn/backward! layers grads ws x (nn/labels ys))
      (doseq [i [0 1]]
        (is (close? (entries (get-in grads [i :w])) (numeric-gradient layers x (get-in layers [i :w])))
            (str "weights of layer " i))
        (let [b        (get-in layers [i :b])
              analytic (vec (seq (get-in grads [i :b])))
              numeric  (vec (for [j (range (count analytic))]
                              (let [h 1e-5 original (entry b j)
                                    loss-at #(do (entry! b j %) (nn/loss layers x ys))
                                    up (loss-at (+ original h))
                                    down (loss-at (- original h))]
                                (entry! b j original)
                                (/ (- up down) (* 2.0 h)))))]
          (is (close? analytic numeric) (str "biases of layer " i)))))))
