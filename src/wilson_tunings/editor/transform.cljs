(ns wilson-tunings.editor.transform
  (:require
   [erv.utils.core :as erv-core]
   [erv.utils.exact :as exact]
   [erv.utils.ratios :as ratios]
   [erv.utils.scale :as scale]))

(defn intervals->degrees
  [intervals]
  (vec (scale/scale-steps->degrees intervals)))

(defn rotate-pattern
  [pattern rotation]
  (vec (erv-core/rotate (vec pattern) (or rotation 0))))

(defn mos-degrees
  [pattern degrees-rotation]
  (intervals->degrees (rotate-pattern pattern degrees-rotation)))

(defn scale-period
  [scale-data]
  (or (get-in scale-data [:meta :period])
      (get-in scale-data [:meta :edo/period])
      (some-> scale-data :scale first :bounding-period)))

(defn- ratio-value
  [ratio]
  (exact/->native ratio))

(defn- note-ratio-value
  [note]
  (ratio-value (:bounded-ratio note)))

(defn- ratio-index
  [notes ratio]
  (first (keep-indexed
          (fn [index note]
            (when (= (note-ratio-value note) (ratio-value ratio))
              index))
          notes)))

(defn- dedupe-notes
  [notes]
  (->> notes
       (reduce
        (fn [{:keys [seen notes]} note]
          (let [ratio (note-ratio-value note)]
            (if (contains? seen ratio)
              {:seen seen :notes notes}
              {:seen (conj seen ratio)
               :notes (conj notes note)})))
        {:seen #{} :notes []})
       :notes
       vec))

(defn- sorted-deduped-notes
  [notes]
  (dedupe-notes (sort-by note-ratio-value notes)))

(defn- sorted-deduped-ratios
  [ratios]
  (->> ratios
       (sort-by ratio-value)
       (reduce
        (fn [{:keys [seen ratios]} ratio]
          (let [value (ratio-value ratio)]
            (if (contains? seen value)
              {:seen seen :ratios ratios}
              {:seen (conj seen value)
               :ratios (conj ratios ratio)})))
        {:seen #{} :ratios []})
       :ratios
       vec))

(defn supertuning-notes
  [scale-data]
  (or (not-empty (get-in scale-data [:meta :supertuning]))
      (vec (:scale scale-data))))

(defn source-tuning-missing-notes
  [scale-data]
  (let [current-ratios (set (map note-ratio-value (:scale scale-data)))]
    (->> (supertuning-notes scale-data)
         (remove (fn [note]
                   (contains? current-ratios (note-ratio-value note))))
         vec)))

(defn source-tuning-lattice-scale-data
  [scale-data]
  (let [current-ratios (set (map note-ratio-value (:scale scale-data)))]
    (assoc scale-data
           :scale (mapv (fn [note]
                          (if (contains? current-ratios (note-ratio-value note))
                            note
                            (assoc note :lattice/config :virtual)))
                        (supertuning-notes scale-data)))))

(defn added-note-ratios
  [scale-data]
  (vec (get-in scale-data [:meta :supertuning/added-ratios])))

(defn- rotate-supertuning
  [notes reference]
  (if-let [index (ratio-index notes reference)]
    (let [rotated (scale/rotate-scale index notes)
          ratio-by-old-index
          (into {}
                (keep (fn [note]
                        (when-let [old-index
                                   (:rotated-scale/original-degree note)]
                          [old-index (:bounded-ratio note)])))
                rotated)]
      {:supertuning (sorted-deduped-notes rotated)
       :ratio-by-old-index ratio-by-old-index})
    {:supertuning (vec notes)
     :ratio-by-old-index nil}))

(defn- rotated-added-ratios
  [added notes ratio-by-old-index]
  (if ratio-by-old-index
    (->> added
         (keep (fn [ratio]
                 (when-let [index (ratio-index notes ratio)]
                   (get ratio-by-old-index index))))
         sorted-deduped-ratios)
    added))

(defn- normalize-ratio
  [period reference ratio exact-mode?]
  (erv-core/period-reduce
   period
   (if exact-mode?
     (erv-core/interval reference ratio)
     (erv-core/interval (exact/->native reference)
                        (exact/->native ratio)))))

(defn- normalize-notes
  [period reference exact-mode? notes]
  (ratios/ratios->scale
   period
   (map (fn [note]
          (normalize-ratio period
                           reference
                           (:bounded-ratio note)
                           exact-mode?))
        notes)))

(defn- normalize-added-ratios
  [period reference exact-mode? ratios]
  (->> ratios
       (map (fn [ratio]
              (normalize-ratio period reference ratio exact-mode?)))
       sorted-deduped-ratios))

(defn- transformed-scale-data
  [type period scale* supertuning added-ratios]
  (let [raw-scale (vec scale*)
        scale* (dedupe-notes raw-scale)
        deduplicated (- (count raw-scale) (count scale*))]
    {:meta (cond-> {:period period
                    :editor/transform-type type
                    :supertuning (vec supertuning)
                    :supertuning/added-ratios (vec added-ratios)}
             (pos? deduplicated)
             (assoc :editor/deduplicated deduplicated))
     :scale scale*}))

(defn apply-mos
  [scale-data {:keys [pattern rotation degrees-rotation]}]
  (let [pattern (vec pattern)
        degrees (mos-degrees pattern degrees-rotation)
        rotation* (or rotation 0)
        period (scale-period scale-data)
        old-supertuning (supertuning-notes scale-data)
        added-ratios (added-note-ratios scale-data)
        reference (some-> (erv-core/rotate (:scale scale-data) rotation*)
                          first
                          :bounded-ratio)
        {:keys [supertuning ratio-by-old-index]}
        (if reference
          (rotate-supertuning old-supertuning reference)
          {:supertuning old-supertuning
           :ratio-by-old-index nil})
        added-ratios* (rotated-added-ratios added-ratios
                                            old-supertuning
                                            ratio-by-old-index)
        rotated (scale/rotate-scale rotation* (:scale scale-data))
        selected (scale/get-degrees rotated degrees)]
    {:degrees degrees
     :scale-data
     (-> (transformed-scale-data :mos period selected supertuning added-ratios*)
         (assoc-in [:meta :editor/mos-pattern] pattern)
         (assoc-in [:meta :editor/mos-degrees] degrees)
         (assoc-in [:meta :editor/rotation] rotation)
         (assoc-in [:meta :editor/degrees-rotation] (or degrees-rotation 0)))}))

(defn add-notes
  [scale-data ratios*]
  (let [period (scale-period scale-data)
        existing (:scale scale-data)
        added (ratios/ratios->scale period ratios*)
        supertuning (supertuning-notes scale-data)
        old-added (added-note-ratios scale-data)
        new-added (->> added
                       (map :bounded-ratio)
                       (remove (fn [ratio] (ratio-index supertuning ratio))))
        supertuning* (sorted-deduped-notes
                      (concat supertuning existing added))
        added* (sorted-deduped-ratios (concat old-added new-added))
        scale* (sort-by note-ratio-value (concat existing added))]
    {:scale-data (transformed-scale-data :add-notes
                                         period
                                         scale*
                                         supertuning*
                                         added*)}))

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
                  scale*
                  (supertuning-notes scale-data)
                  (added-note-ratios scale-data))}))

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
                  scale*
                  (supertuning-notes scale-data)
                  (added-note-ratios scale-data))}))

(defn normalize-scale
  [scale-data reference-ratio]
  (let [period (scale-period scale-data)
        supertuning (supertuning-notes scale-data)
        added-ratios (added-note-ratios scale-data)
        exact-mode? (and (exact/exact? reference-ratio)
                         (every? (fn [note]
                                   (exact/exact? (:bounded-ratio note)))
                                 (concat (:scale scale-data) supertuning))
                         (every? exact/exact? added-ratios))
        scale* (normalize-notes period
                                reference-ratio
                                exact-mode?
                                (:scale scale-data))
        supertuning* (normalize-notes period
                                      reference-ratio
                                      exact-mode?
                                      supertuning)
        added* (normalize-added-ratios period
                                       reference-ratio
                                       exact-mode?
                                       added-ratios)]
    {:scale-data (transformed-scale-data :normalize-scale
                                         period
                                         scale*
                                         supertuning*
                                      added*)}))

(defn- invert-ratio
  [period ratio]
  (erv-core/period-reduce
   period
   (erv-core/interval ratio period)))

(defn- invert-notes
  [period notes]
  (ratios/ratios->scale
   period
   (map (fn [note]
          (invert-ratio period (:bounded-ratio note)))
        notes)))

(defn- invert-added-ratios
  [period added-ratios]
  (->> added-ratios
       (map (fn [ratio]
              (invert-ratio period ratio)))
       sorted-deduped-ratios))

(defn invert-scale
  [scale-data]
  (let [period (scale-period scale-data)
        supertuning (supertuning-notes scale-data)
        added-ratios (added-note-ratios scale-data)
        scale* (invert-notes period (:scale scale-data))
        supertuning* (invert-notes period supertuning)
        added* (invert-added-ratios period added-ratios)]
    {:scale-data (transformed-scale-data :invert-scale
                                         period
                                         scale*
                                         supertuning*
                                         added*)}))
