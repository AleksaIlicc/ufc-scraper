(ns scraper.nn
  (:require [uncomplicate.commons.core :refer [release]]
            [uncomplicate.neanderthal.core :refer [axpy! copy! entry! mm! mrows mv! ncols rk! row scal! trans]]
            [uncomplicate.neanderthal.native :refer [dge dv native-double]]
            [uncomplicate.neanderthal.random :refer [rand-normal! rng-state]]
            [uncomplicate.neanderthal.vect-math :refer [linear-frac! mul! sigmoid! sqr! tanh!]]
            [scraper.metrics :as metrics]))

(defn matrix
  [rows]
  (dge (count (first rows)) (count rows) (apply concat rows)))

(defn labels
  [ys]
  (dge 1 (count ys) ys))

(defn layer
  [rng in out]
  {:w (rand-normal! rng 0.0 (Math/sqrt (/ 1.0 in)) (dge out in))
   :b (dv out)})

(defn network
  [seed sizes]
  (let [rng (rng-state native-double seed)]
    (mapv (partial layer rng) sizes (rest sizes))))

(defn workspace
  [layers n]
  {:ones    (entry! (dv n) 1.0)
   :acts    (mapv #(dge (mrows (:w %)) n) layers)
   :deltas  (mapv #(dge (mrows (:w %)) n) layers)
   :scratch (mapv #(dge (mrows (:w %)) n) layers)})

(defn release-workspace
  [{:keys [ones acts deltas scratch]}]
  (release ones)
  (run! release (concat acts deltas scratch)))

(defn layer-input
  [x acts i]
  (if (zero? i) x (acts (dec i))))

(defn forward!
  [layers {:keys [ones acts]} x]
  (let [last-layer (dec (count layers))]
    (doseq [[i {:keys [w b]}] (map-indexed vector layers)]
      (let [out (acts i)]
        (mm! 1.0 w (layer-input x acts i) 0.0 out)
        (rk! 1.0 b ones out)
        (if (= i last-layer) (sigmoid! out) (tanh! out))))
    (peek acts)))

(defn backward!
  [layers grads {:keys [ones acts deltas scratch]} x y]
  (let [last-layer (dec (count layers))]
    (copy! (acts last-layer) (deltas last-layer))
    (axpy! -1.0 y (deltas last-layer))
    (scal! (/ 1.0 (ncols x)) (deltas last-layer))
    (doseq [i (range last-layer -1 -1)]
      (let [{:keys [w]} (layers i)
            delta       (deltas i)
            grad        (grads i)]
        (mm! 1.0 delta (trans (layer-input x acts i)) 0.0 (:w grad))
        (mv! 1.0 delta ones 0.0 (:b grad))
        (when (pos? i)
          (let [below (deltas (dec i))
                slope (scratch (dec i))]
            (mm! 1.0 (trans w) delta 0.0 below)
            (copy! (acts (dec i)) slope)
            (linear-frac! -1.0 (sqr! slope) 1.0)
            (mul! below slope)))))
    grads))

(defn probabilities
  [layers x]
  (let [ws (workspace layers (ncols x))]
    (try
      (vec (seq (row (forward! layers ws x) 0)))
      (finally (release-workspace ws)))))

(defn loss
  [layers x ys]
  (metrics/log-loss (probabilities layers x) ys))
