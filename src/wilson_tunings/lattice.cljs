(ns wilson-tunings.lattice
  (:require
   [erv.lattice.v2 :as lattice-core]
   [erv.utils.exact :as exact]
   [erv.utils.ratios :as ratios]
   [erv.utils.scale :as scale]))

(def base-coord-limit 23)

(defn- as-exact
  [ratio]
  (if (exact/exact? ratio)
    ratio
    (exact/rationalize (exact/->native ratio))))

(defn scale-period
  [scale-data]
  (or (get-in scale-data [:meta :period])
      (get-in scale-data [:meta :edo/period])
      (some-> scale-data :scale first :bounding-period)
      2))

(defn ratio-based-scale?
  [scale-data]
  (and (seq (:scale scale-data))
       (every? (comp exact/exact? :bounded-ratio) (:scale scale-data))))

(defn- ratio-prime-factors
  [ratio]
  (let [{:keys [numer-factors denom-factors]}
        (ratios/analyze-ratio (as-exact ratio))]
    (concat numer-factors denom-factors)))

(defn scale-subgroup
  [scale-data]
  (let [period (scale-period scale-data)
        ratios* (concat (map :bounded-ratio (:scale scale-data))
                        [period])]
    (->> ratios*
         (mapcat ratio-prime-factors)
         (map exact/->native)
         (remove nil?)
         distinct
         sort
         vec)))

(defn prime-limit
  [scale-data]
  (last (scale-subgroup scale-data)))

(defn base-coords-supported?
  [scale-data]
  (every? #(contains? lattice-core/base-coords %)
          (scale-subgroup scale-data)))

(defn period-prime
  [scale-data]
  (let [factors (->> (ratio-prime-factors (scale-period scale-data))
                     (map exact/->native)
                     distinct
                     sort)]
    (if (seq factors)
      (last factors)
      2)))

(defn coords-for-mode
  [scale-data mode]
  (let [limit (prime-limit scale-data)
        subgroup (scale-subgroup scale-data)]
    (case mode
      :default
      (if (base-coords-supported? scale-data)
        {:coords lattice-core/base-coords
         :prime-limit limit}
        {:prime-limit limit
         :error (str "The scale's prime limit is " limit
                     ", above the default coordinates' 23-prime limit. "
                     "Use Limitless coordinates.")})

      :limitless
      {:coords (lattice-core/gen-coords (period-prime scale-data)
                                        40
                                        subgroup)
       :prime-limit limit}

      {:error "Unknown lattice coordinate mode."})))

(defn scale-intervals
  [scale-data]
  (->> (scale/scale-intervals (:scale scale-data))
       (map as-exact)
       distinct
       (sort-by exact/->native)
       vec))
