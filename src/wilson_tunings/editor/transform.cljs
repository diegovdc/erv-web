(ns wilson-tunings.editor.transform
  (:require
   [erv.utils.exact :as exact]
   [erv.utils.ratios :as ratios]
   [erv.utils.scale :as scale]))

(defn intervals->degrees
  [intervals]
  (vec (scale/scale-steps->degrees intervals)))

(defn scale-period
  [scale-data]
  (or (get-in scale-data [:meta :period])
      (get-in scale-data [:meta :edo/period])
      (some-> scale-data :scale first :bounding-period)))

(defn- transformed-scale-data
  [type period scale*]
  {:meta {:period period
          :editor/transform-type type}
   :scale (vec scale*)})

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

(defn add-notes
  [scale-data ratios*]
  (let [period (scale-period scale-data)
        existing (:scale scale-data)
        added (ratios/ratios->scale period ratios*)
        scale* (->> (concat existing added)
                    (sort-by (comp exact/->native :bounded-ratio))
                    (reduce
                     (fn [{:keys [seen notes]} note]
                       (let [ratio (exact/->native (:bounded-ratio note))]
                         (if (contains? seen ratio)
                           {:seen seen :notes notes}
                           {:seen (conj seen ratio)
                            :notes (conj notes note)})))
                     {:seen #{} :notes []})
                    :notes)]
    {:scale-data (transformed-scale-data :add-notes period scale*)}))

(defn select-degrees
  [scale-data degrees]
  (let [degree-set (set degrees)
        scale* (keep-indexed
                (fn [index note]
                  (when (degree-set index) note))
                (:scale scale-data))]
    {:scale-data (transformed-scale-data
                  :select-degrees
                  (scale-period scale-data)
                  scale*)}))

(defn remove-degrees
  [scale-data degrees]
  (let [degree-set (set degrees)
        scale* (keep-indexed
                (fn [index note]
                  (when-not (degree-set index) note))
                (:scale scale-data))]
    {:scale-data (transformed-scale-data
                  :remove-degrees
                  (scale-period scale-data)
                  scale*)}))

(defn normalize-scale
  [scale-data reference-ratio]
  (let [period (scale-period scale-data)
        reference (exact/->native reference-ratio)
        ratios* (map (fn [note]
                       (/ (exact/->native (:bounded-ratio note))
                          reference))
                     (:scale scale-data))
        scale* (ratios/ratios->scale period ratios*)]
    {:scale-data (transformed-scale-data :normalize-scale period scale*)}))
