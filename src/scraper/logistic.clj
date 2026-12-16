(ns scraper.logistic
  (:require [uncomplicate.commons.core :refer [with-release]]
            [uncomplicate.neanderthal.core :refer [axpy! dim mv! scal! trans]]
            [uncomplicate.neanderthal.native :refer [dge dv]]
            [uncomplicate.neanderthal.vect-math :refer [sigmoid!]]
            [scraper.metrics :as metrics]))

(def default-opts
  {:learning-rate 1.0 :epochs 2000})

(defn matrix
  [rows]
  (dge (count rows) (count (first rows)) (apply concat rows) {:layout :row}))

(defn probabilities
  [weights rows]
  (with-release [x (matrix rows)
                 w (dv weights)
                 p (dv (count rows))]
    (mv! x w p)
    (sigmoid! p)
    (vec (seq p))))

(defn loss
  [weights rows ys]
  (metrics/log-loss (probabilities weights rows) ys))

(defn gradient!
  [x y w p g]
  (mv! 1.0 x w 0.0 p)
  (sigmoid! p)
  (axpy! -1.0 y p)
  (mv! 1.0 (trans x) p 0.0 g)
  (scal! (/ 1.0 (dim p)) g))

(defn gradient
  [weights rows ys]
  (with-release [x (matrix rows)
                 y (dv ys)
                 w (dv weights)
                 p (dv (count rows))
                 g (dv (count weights))]
    (vec (seq (gradient! x y w p g)))))

(defn train
  [opts rows ys]
  (let [{:keys [learning-rate epochs]} (merge default-opts opts)]
    (with-release [x (matrix rows)
                   y (dv ys)
                   w (dv (count (first rows)))
                   p (dv (count rows))
                   g (dv (count (first rows)))]
      (dotimes [_ epochs]
        (axpy! (- learning-rate) (gradient! x y w p g) w))
      (vec (seq w)))))
