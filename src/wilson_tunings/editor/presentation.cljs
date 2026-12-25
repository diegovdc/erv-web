(ns wilson-tunings.editor.presentation
  "Pure display helpers shared by editor actions and views."
  (:require
   [clojure.string :as str]
   [erv.utils.conversions :as conv]
   [wilson-tunings.editor.model :as model]
   [wilson-tunings.editor.transform :as transform]
   [wilson-tunings.utils :refer [format ratio-display]]))

(def add-step-options
  [{:type :mos
    :label "MOS transformation"
    :description "Pick degrees from MOS, SubMOS, or Marwa patterns."}
   {:type :add-notes
    :label "Add notes"
    :description "Add ratios, floats, or cents values to the scale."}
   {:type :select-degrees
    :label "Select degrees"
    :description "Keep only the listed degrees."}
   {:type :remove-degrees
    :label "Remove degrees"
    :description "Remove the listed degrees."}
   {:type :invert-scale
    :label "Invert scale"
    :description "Reflect each note by its reciprocal within the period."}
   {:type :normalize-scale
    :label "Normalize scale"
    :description "Choose a note to become 1/1."}])

(defn transform-type-label
  [type]
  (case type
    :mos "MOS transformation"
    :add-notes "Add notes"
    :select-degrees "Select degrees"
    :remove-degrees "Remove degrees"
    :invert-scale "Invert scale"
    :normalize-scale "Normalize scale"
    "Transformation"))

(defn selected-summary
  [{:keys [summary period generator pattern]}]
  (cond
    (seq summary) summary
    (and period generator pattern)
    (str "MOS " period "/" generator
         " · " (count pattern) " notes · ["
         (str/join ", " pattern) "]")
    :else "No scale selected."))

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
      (str (case (:workflow step)
             :submos "SubMOS "
             :marwa "Marwa "
             "MOS ")
           "[" (str/join ", " pattern) "] → degrees ["
           (str/join ", " (model/step-degrees step)) "]")
      "No pattern selected.")

    :add-notes
    (if-let [text (non-empty-text (:notes step))]
      (str "Add notes: " text)
      "No notes entered.")

    :select-degrees
    (if-let [text (non-empty-text (:degrees step))]
      (str "Select degrees: " text)
      "No degrees selected.")

    :remove-degrees
    (if-let [text (non-empty-text (:degrees step))]
      (str "Remove degrees: " text)
      "No degrees selected.")

    :invert-scale
    "Reflect notes by reciprocals within the period."

    :normalize-scale
    (if (= :custom (:normalize-mode step))
      (if-let [text (non-empty-text (:normalize-custom step))]
        (str "Normalize to custom " text)
        "Enter a custom ratio or cents value.")
      (if-let [index (:normalize-degree step)]
        (if-let [note (nth (:scale input-scale) index nil)]
          (format "Normalize to degree %d · %s"
                  index
                  (ratio-display (:bounded-ratio note)))
          "Select a note to normalize.")
        "Select a note to normalize."))

    "No transformation selected."))

(defn step-header-summary
  [step input-scale]
  (str (step-summary step input-scale)
       (when (and (:result step)
                  (not (model/step-applied-and-current? step)))
         " · pending changes")))

(defn pattern-label
  [index pattern]
  (str index " · [" (str/join ", " pattern) "] · " (count pattern) " notes"))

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
    (format "CPS set %s · [%s] · period %s · %d notes"
            (:cps/size meta*)
            (str/join ", " factors)
            (:period meta*)
            (count (:scale scale-data)))))

(defn scale-archive-summary
  [scale-data]
  (let [meta* (:meta scale-data)
        filename (or (get meta* :scale-archive/filename) "")
        rotation (or (get meta* :scale-archive/rotation) 0)]
    (format "Scale Archive %s · %d notes%s"
            filename
            (count (:scale scale-data))
            (if (pos? rotation)
              (str " · rotation " rotation)
              ""))))

(defn export-description
  [state scale-data]
  (let [summary (selected-summary (:selected state))
        added (transform/added-note-ratios scale-data)]
    (cond-> summary
      (seq added)
      (str "\nAdded notes: " (str/join ", " (map ratio-display added))))))

(defn scale-count-label
  [count]
  (str count " scale" (when (not= 1 count) "s")))

(defn generator-state
  [state tab-ui generator-key]
  (assoc (get state generator-key)
         :preview? (= generator-key (:generator-preview tab-ui))))
