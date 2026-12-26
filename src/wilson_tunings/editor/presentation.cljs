(ns wilson-tunings.editor.presentation
  "Pure display helpers shared by editor actions and views."
  (:require
   [clojure.string :as str]
   [erv.utils.conversions :as conv]
   [wilson-tunings.editor.model :as model]
   [wilson-tunings.editor.transform :as transform]
   [wilson-tunings.i18n :refer [tr]]
   [wilson-tunings.utils :refer [format ratio-display]]))

(def add-step-options
  [{:type :mos
    :label :editor.transform.mos
    :description :editor.transform.mos.description}
   {:type :add-notes
    :label :editor.transform.add-notes
    :description :editor.transform.add-notes.description}
   {:type :select-degrees
    :label :editor.transform.select-degrees
    :description :editor.transform.select-degrees.description}
   {:type :remove-degrees
    :label :editor.transform.remove-degrees
    :description :editor.transform.remove-degrees.description}
   {:type :invert-scale
    :label :editor.transform.invert-scale
    :description :editor.transform.invert-scale.description}
   {:type :normalize-scale
    :label :editor.transform.normalize-scale
    :description :editor.transform.normalize-scale.description}])

(defn transform-type-label
  [type]
  (tr (case type
        :mos :editor.transform.mos
        :add-notes :editor.transform.add-notes
        :select-degrees :editor.transform.select-degrees
        :remove-degrees :editor.transform.remove-degrees
        :invert-scale :editor.transform.invert-scale
        :normalize-scale :editor.transform.normalize-scale
        :editor.transform.default)))

(defn selected-summary
  [{:keys [summary period generator pattern]}]
  (cond
    (seq summary) summary
    (and period generator pattern)
    (tr :editor.summary.mos
        {:period period
         :generator generator
         :count (count pattern)
         :pattern (str/join ", " pattern)})
    :else (tr :editor.scale.none)))

(defn note-cents
  [note]
  (or (:cents note)
      (some-> (:bounded-ratio note) conv/ratio->cents)))

(defn ratio-entry-text
  [index note]
  (let [ratio (:bounded-ratio note)
        cents (note-cents note)
        ratio-text (when (some? ratio)
                     (ratio-display ratio))
        cents-text (when (some? cents)
                     (str (.toFixed cents 2) "c"))
        degree (or (:edo/degree note)
                   (:degree note)
                   index)]
    (if ratio-text
      (str degree ": " ratio-text
           (when cents-text
             (str " · " cents-text)))
      (str degree ": " (or cents-text "")))))

(defn non-empty-text
  [value]
  (let [text (str/trim (str value))]
    (when (seq text) text)))

(defn step-summary
  [step input-scale]
  (case (model/step-type step)
    :mos
    (if-let [pattern (model/step-effective-pattern step)]
      (tr :editor.step-summary.workflow
          {:workflow (case (:workflow step)
                       :submos "SubMOS"
                       :marwa "Marwa"
                       "MOS")
           :pattern (str/join ", " pattern)
           :degrees (str/join ", " (model/step-degrees step))})
      (tr :editor.step-summary.no-pattern))

    :add-notes
    (if-let [text (non-empty-text (:notes step))]
      (tr :editor.step-summary.add-notes {:notes text})
      (tr :editor.step-summary.no-notes))

    :select-degrees
    (if-let [text (non-empty-text (:degrees step))]
      (tr :editor.step-summary.select-degrees {:degrees text})
      (tr :editor.step-summary.no-degrees))

    :remove-degrees
    (if-let [text (non-empty-text (:degrees step))]
      (tr :editor.step-summary.remove-degrees {:degrees text})
      (tr :editor.step-summary.no-degrees))

    :invert-scale
    (tr :editor.step-summary.invert)

    :normalize-scale
    (if (= :custom (:normalize-mode step))
      (if-let [text (non-empty-text (:normalize-custom step))]
        (tr :editor.step-summary.normalize-custom {:value text})
        (tr :editor.step-summary.normalize-custom-missing))
      (if-let [index (:normalize-degree step)]
        (if-let [note (nth (:scale input-scale) index nil)]
          (tr :editor.step-summary.normalize-degree
              {:degree index
               :ratio (ratio-display (:bounded-ratio note))})
          (tr :editor.step-summary.normalize-missing))
        (tr :editor.step-summary.normalize-missing)))

    (tr :editor.step-summary.none)))

(defn step-header-summary
  [step input-scale]
  (let [summary (step-summary step input-scale)]
    (if (and (:result step)
             (not (model/step-applied-and-current? step)))
      (tr :editor.step-summary.header-pending {:summary summary})
      summary)))

(defn pattern-label
  [index pattern]
  (tr :editor.summary.pattern-label
      {:index index
       :pattern (str/join ", " pattern)
       :count (count pattern)}))

(defn normalize-note-label
  [index note]
  (format "%d · %s · %sc"
          index
          (ratio-display (:bounded-ratio note))
          (.toFixed (conv/ratio->cents (:bounded-ratio note)) 1)))

(defn generator-rotation
  [scale-data]
  (if-let [note-count (some-> scale-data :scale count)]
    (if (pos? note-count)
      (mod (or (get-in scale-data [:meta :generator/rotation])
               (get-in scale-data [:meta :scale-archive/rotation])
               0)
           note-count)
      0)
    0))

(defn cps-selected-summary
  [scale-data]
  (let [meta* (:meta scale-data)
        factors (or (:cps/factors meta*) [])]
    (tr :editor.summary.cps
        {:size (:cps/size meta*)
         :factors (str/join ", " factors)
         :period (:period meta*)
         :count (count (:scale scale-data))})))

(defn scale-archive-summary
  [scale-data]
  (let [meta* (:meta scale-data)
        filename (or (get meta* :scale-archive/filename) "")
        rotation (or (get meta* :scale-archive/rotation) 0)]
    (if (pos? rotation)
      (tr :editor.summary.scale-archive-rotation
          {:filename filename
           :count (count (:scale scale-data))
           :rotation rotation})
      (tr :editor.summary.scale-archive
          {:filename filename
           :count (count (:scale scale-data))}))))

(defn export-description
  [state scale-data]
  (let [summary (selected-summary (:selected state))
        added (transform/added-note-ratios scale-data)]
    (if (seq added)
      (tr :editor.export-description.with-added
          {:summary summary
           :notes (str/join ", " (map ratio-display added))})
      summary)))

(defn scale-count-label
  [count]
  (tr (if (= 1 count)
        :editor.summary.scale-count.one
        :editor.summary.scale-count.many)
      {:count count}))

(defn generator-state
  [state tab-ui generator-key]
  (assoc (get state generator-key)
         :preview? (= generator-key (:generator-preview tab-ui))))
