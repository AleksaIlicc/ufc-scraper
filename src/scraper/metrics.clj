(ns scraper.metrics)

(def epsilon 1e-9)

(defn mean
  [xs]
  (when (seq xs)
    (/ (reduce + xs) (count xs))))

(defn clamp
  [p]
  (min (max p epsilon) (- 1.0 epsilon)))

(defn accuracy
  [ps ys]
  (mean (map (fn [p y]
               (cond (== p 0.5)               0.5
                     (= (> p 0.5) (== y 1.0)) 1.0
                     :else                    0.0))
             ps ys)))

(defn log-loss
  [ps ys]
  (- (mean (map (fn [p y]
                  (let [p (clamp p)]
                    (+ (* y (Math/log p)) (* (- 1.0 y) (Math/log (- 1.0 p))))))
                ps ys))))

(defn brier
  [ps ys]
  (mean (map (fn [p y] (Math/pow (- p y) 2)) ps ys)))

(defn rounded
  [x]
  (/ (Math/round (* 10000.0 x)) 10000.0))

(defn summary
  [ps ys]
  {:fights   (count ys)
   :accuracy (rounded (accuracy ps ys))
   :log-loss (rounded (log-loss ps ys))
   :brier    (rounded (brier ps ys))})

(defn favorite
  [p y]
  (if (>= p 0.5) [p y] [(- 1.0 p) (- 1.0 y)]))

(defn bucket
  [p]
  (min 0.9 (/ (Math/floor (* 10.0 p)) 10.0)))

(defn calibration
  [ps ys]
  (->> (map favorite ps ys)
       (group-by (comp bucket first))
       (sort-by key)
       (map (fn [[b pairs]]
              {:chance    (str (Math/round (* 100 b)) "%+")
               :fights    (count pairs)
               :predicted (rounded (mean (map first pairs)))
               :won       (rounded (mean (map second pairs)))}))))
