(ns wilson-tunings.editor.transform
  (:require
   [erv.utils.scale :as scale]))

(defn intervals->degrees
  [intervals]
  (vec (scale/scale-steps->degrees intervals)))

(defn- scale-period
  [scale-data]
  (or (get-in scale-data [:meta :period])
      (get-in scale-data [:meta :edo/period])
      (some-> scale-data :scale first :bounding-period)))

(defn apply-mos
  [scale-data {:keys [pattern rotation]}]
  (let [pattern (vec pattern)
        degrees (intervals->degrees pattern)
        rotated (scale/rotate-scale (or rotation 0) (:scale scale-data))
        selected (scale/get-degrees rotated degrees)]
    {:degrees degrees
     :scale-data
     {:meta {:period (scale-period scale-data)
             :editor/transform-type :mos
             :editor/mos-pattern pattern
             :editor/mos-degrees degrees
             :editor/rotation rotation}
      :scale (vec selected)}}))
