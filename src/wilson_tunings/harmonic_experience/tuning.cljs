(ns wilson-tunings.harmonic-experience.tuning
  (:require
   [clojure.string :as str]
   [erv.scale.core :as scale]
   [erv.utils.conversions :as conv]
   [erv.utils.core :refer [interval]]
   [erv.utils.exact :as exact]
   [erv.utils.ratios :as ratios]
   [erv.utils.scale :as scale-utils]
   [wilson-tunings.editor.model :as editor-model]
   [wilson-tunings.editor.storage :as editor-storage]
   [wilson-tunings.intervals :as intervals]
   [wilson-tunings.lattice :as lattice-config]
   [wilson-tunings.scale-explorer :as scale-explorer]
   [wilson-tunings.utils :refer [ratio-display]]))

(def default-ratios "1, 9/8, 5/4, 4/3, 3/2, 5/3, 15/8")
(def default-period "2")
(def default-root-midi 60)

(defn ratio->number
  [ratio]
  (if (exact/exact? ratio)
    (exact/->native ratio)
    ratio))

(defn default-scale-data
  []
  (let [period (intervals/parse-ratio default-period)
        ratios* (intervals/parse-positive-ratio-list default-ratios)]
    (when (and period
               (> (ratio->number period) 1)
               ratios*)
      (let [scale* (vec (ratios/ratios->scale period ratios*))]
        {:meta {:scale :ratios
                :period period
                :size (count scale*)
                :ratios ratios*}
         :scale scale*}))))

(defn normalize-scale
  [scale-data]
  (when (map? scale-data)
    (editor-model/normalize-scale-data scale-data)))

(defn generate-custom
  [ratios-text period-text]
  (let [{:keys [result error]}
        (editor-model/generate-custom-ratios
         {:custom-ratios {:ratios ratios-text
                          :period period-text}})]
    {:scale-data (normalize-scale result)
     :error error}))

(defn rational-scale?
  [scale-data]
  (boolean (and scale-data
                (lattice-config/ratio-based-scale? scale-data))))

(defn scale-period
  [scale-data]
  (lattice-config/scale-period scale-data))

(defn scale-size
  [scale-data]
  (count (:scale scale-data)))

(defn rotate-scale
  [mode scale-data]
  (when scale-data
    (let [scale* (:scale scale-data)
          size (count scale*)
          mode (if (pos? size)
                 (mod (int (or mode 0)) size)
                 0)]
      (if (zero? mode)
        scale-data
        (assoc scale-data :scale (vec (scale-utils/rotate-scale mode scale*)))))))

(defn degree-note
  [scale-data degree]
  (let [scale* (:scale scale-data)
        size (count scale*)]
    (when (pos? size)
      (nth scale* (mod (int degree) size)))))

(defn degree-ratio
  [scale-data degree]
  (some-> (degree-note scale-data degree) :bounded-ratio))

(defn root-frequency
  [root-midi]
  (conv/midi->cps root-midi))

(defn- native-ratio-scale
  [scale-data]
  (mapv (fn [note]
          (-> note
              (update :bounded-ratio ratio->number)
              (update :bounding-period ratio->number)))
        (:scale scale-data)))

(defn degree-frequency
  [scale-data root-midi degree]
  (scale/deg->freq (native-ratio-scale scale-data)
                   (root-frequency root-midi)
                   (int degree)))

(defn trainer-frequency
  [scale-data root-midi degree period-factor]
  (when-let [ratio (degree-ratio scale-data degree)]
    (* (root-frequency root-midi)
       period-factor
       (ratio->number ratio))))

(defn octave-factor
  [octaves]
  (js/Math.pow 2 (int (or octaves 0))))

(defn transpose-octaves
  [frequency octaves]
  (when frequency
    (* frequency (octave-factor octaves))))

(defn keyboard-note-data
  [scale-data root-midi midi-note]
  (let [degree (- (int midi-note) (int root-midi))
        ratio (degree-ratio scale-data degree)]
    (when ratio
      {:degree degree
       :rational-degree (mod degree (scale-size scale-data))
       :ratio ratio
       :frequency (degree-frequency scale-data root-midi degree)})))

(defn interval-between
  [ratio-a ratio-b]
  (when (and ratio-a ratio-b)
    (let [a (ratio->number ratio-a)
          b (ratio->number ratio-b)
          [lower higher] (if (<= a b)
                           [ratio-a ratio-b]
                           [ratio-b ratio-a])]
      (interval lower higher))))

(defn ratio-cents
  [ratio]
  (when ratio
    (conv/ratio->cents ratio)))

(defn ratio-label
  [ratio]
  (when ratio
    (ratio-display ratio)))

(defn scale-ratio-labels
  [scale-data]
  (->> (:scale scale-data)
       (keep (fn [note]
               (some-> (:bounded-ratio note) ratio-label)))
       set))

(defn scale-ratios-text
  [scale-data]
  (->> (:scale scale-data)
       (map (fn [note]
              (or (some-> (:bounded-ratio note) ratio-label)
                  (str (:bounded-ratio note)))))
       (str/join ", ")))

(defn- degree-indices-by-ratio
  [scale-data]
  (reduce
   (fn [indices [degree note]]
     (let [label (some-> (:bounded-ratio note) ratio-label)]
       (if (and label (not (contains? indices label)))
         (assoc indices label degree)
         indices)))
   {}
   (map-indexed vector (:scale scale-data))))

(defn remap-degrees
  "Map selected degrees to the same ratios in a changed scale. New ratios are
  excluded and removed ratios disappear."
  [old-scale new-scale degrees]
  (let [new-index-by-ratio (degree-indices-by-ratio new-scale)]
    (->> degrees
         (keep (fn [degree]
                 (let [label (some-> (degree-ratio old-scale degree)
                                     ratio-label)]
                   (when label
                     (get new-index-by-ratio label)))))
         set)))

(defn remap-drone-pitches
  [old-scale new-scale pitches]
  (let [new-index-by-ratio (degree-indices-by-ratio new-scale)]
    (->> pitches
         (keep (fn [{:keys [degree] :as pitch}]
                 (let [label (some-> (degree-ratio old-scale degree)
                                     ratio-label)]
                   (when-let [degree* (and label
                                           (get new-index-by-ratio label))]
                     (assoc pitch :degree degree*)))))
         vec)))

(defn library-entries
  []
  (editor-storage/read-stored-library
   editor-storage/scale-library-storage-key))

(defn library-scale-data
  [entry]
  (normalize-scale (scale-explorer/entry-scale-data entry)))

(defn library-filter
  [entries filters]
  (scale-explorer/filtered-entries entries filters))

(defn library-entry-rational?
  [entry]
  (scale-explorer/entry-rational? entry))

(defn library-entry-size
  [entry]
  (scale-explorer/entry-size entry))
