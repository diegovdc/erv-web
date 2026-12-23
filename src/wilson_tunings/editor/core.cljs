(ns wilson-tunings.editor.core
  (:require
   [clojure.string :as str]
   [erv.edo.core :as edo]
   [erv.mos.core :as mos]
   [erv.utils.conversions :as conv]
   [erv.utils.exact :as exact]
   [erv.utils.ratios :as ratios]
   [erv.utils.scale :as scale-utils]
   [reagent.core :as r]
   [wilson-tunings.cps-inputs :as cps-inputs]
   [wilson-tunings.cps.common :as cps-common]
   [wilson-tunings.editor.transform :as transform]
   [wilson-tunings.marwa :as marwa]
   [wilson-tunings.meru-catalog.core :as meru]
   [wilson-tunings.meru-picker :as meru-picker]
   [wilson-tunings.modal :as modal]
   [wilson-tunings.mos-inputs :as mos-inputs]
   [wilson-tunings.player :as player]
   [wilson-tunings.runtime :as runtime]
   [wilson-tunings.scale-preview :as scale-preview]
   [wilson-tunings.utils :refer [format]]
   [wilson-tunings.visualizers.pitch-wheel :as pitch-wheel]))

(defonce editor-state
  (r/atom
   {:generator-type :edo
    :open-item :generator
    :generator-modal-open? false
    :meru-favorites-open? false
    :add-step-modal-open? false
    :scale-panel-open? true
    :edo {:divisions "12"
          :period "1200"
          :result nil
          :error nil
          :preview? false}
    :ratio-mos {:generator "3/2"
                :period "2"
                :results []
                :selected-index nil
                :error nil
                :preview? false}
    :cps {:factors "1,3,5,7"
          :set-size "2"
          :period 2
          :result nil
          :error nil
          :preview? false}
    :custom-ratios {:ratios "1, 3, 5/4"
                    :period "2"
                    :result nil
                    :error nil
                    :preview? false}
    :tritriadic {:triad-ratios "1, 7/6, 3/2"
                 :period "2"
                 :result nil
                 :error nil
                 :preview? false}
    :cross-set {:sets ["1, 3, 9"
                       "1, 5, 25"
                       "1, 7, 49"]
                :period "2"
                :result nil
                :error nil
                :preview? false}
    :diamond {:factors "1, 3, 5, 7, 9"
              :period "2"
              :result nil
              :error nil
              :preview? false}
    :selected nil
    :generator-scale-data nil
    :scale-data nil
    :steps []
    :next-step-id 1}))

(def ^:private generator-preview-keys
  [:cps :edo :ratio-mos :custom-ratios :tritriadic :cross-set :diamond])

(def ^:private add-step-options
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
   {:type :normalize-scale
    :label "Normalize scale"
    :description "Choose a note to become 1/1."}])

(defn- transform-type-label
  [type]
  (case type
    :mos "MOS transformation"
    :add-notes "Add notes"
    :select-degrees "Select degrees"
    :remove-degrees "Remove degrees"
    :normalize-scale "Normalize scale"
    "Transformation"))

(defn- step-type
  [step]
  (or (:type step) :mos))

(defn- clear-generator-preview-flags
  [state*]
  (reduce (fn [state** key]
            (assoc-in state** [key :preview?] false))
          state*
          generator-preview-keys))

(defn- normalize-scale-data
  [scale-data]
  (let [period (or (get-in scale-data [:meta :period])
                   (get-in scale-data [:meta :edo/period]))]
    (cond-> scale-data
      period (assoc-in [:meta :period] period))))

(defn- ratio->number
  [ratio]
  (if (exact/exact? ratio)
    (exact/->native ratio)
    ratio))

(defn- sync-scale-to-runtime!
  []
  (if-let [scale-data (:scale-data @editor-state)]
    (runtime/set-scale!
     {:context [scale-data]
      :active-scale 0})
    (runtime/clear-scale!)))

(defn- stop-generator-preview!
  []
  (let [preview? (some (fn [key]
                         (get-in @editor-state [key :preview?]))
                       generator-preview-keys)]
    (when preview?
      (swap! editor-state clear-generator-preview-flags)
      (sync-scale-to-runtime!))))

(defn- preview-scale!
  [generator-key scale-data]
  (stop-generator-preview!)
  (swap! editor-state assoc-in [generator-key :preview?] true)
  (runtime/set-scale!
   {:context [scale-data]
    :active-scale 0}))

(defn- selected-summary
  [{:keys [summary period generator pattern]}]
  (cond
    (seq summary) summary
    (and period generator pattern)
    (str "MOS " period "/" generator
         " · " (count pattern) " notes · ["
         (str/join ", " pattern) "]")
    :else "No scale selected."))

(defn- open-generator!
  []
  (swap! editor-state assoc :generator-modal-open? true))

(defn- open-meru-favorites!
  []
  (swap! editor-state assoc
         :generator-modal-open? false
         :meru-favorites-open? true))

(defn- close-meru-favorites!
  []
  (swap! editor-state assoc :meru-favorites-open? false)
  (sync-scale-to-runtime!))

(defn- open-generator-picker!
  []
  (if (= :meru (:generator-type @editor-state))
    (open-meru-favorites!)
    (open-generator!)))

(defn- parse-whole-number
  [value]
  (let [text (str/trim (str value))]
    (when (re-matches #"\d+" text)
      (js/parseInt text 10))))

(defn- parse-cents
  [value]
  (let [number (js/Number (str/trim (str value)))]
    (when (and (not (js/Number.isNaN number))
               (js/Number.isFinite number))
      number)))

(defn- parse-rational-input
  [value]
  (let [text (str/trim (str value))]
    (when (seq text)
      (try
        (if (re-matches #"-?\d+(/-?\d+)?" text)
          (exact/parse-ratio text)
          (let [number (js/Number text)]
            (when (and (not (js/Number.isNaN number))
                       (js/Number.isFinite number))
              (exact/rationalize number))))
        (catch :default _ nil)))))

(defn- parse-ratio-list
  [value]
  (try
    (let [ratios* (vec (exact/parse-ratios (str value)))]
      (when (and (seq ratios*)
                 (every? #(and % (pos? (ratio->number %))) ratios*))
        ratios*))
    (catch :default _ nil)))

(defn- parse-note-value
  [value]
  (let [text (str/trim (str value))
        lower (str/lower-case text)]
    (if (str/ends-with? lower "c")
      (let [number (js/Number (subs text 0 (dec (count text))))]
        (when (and (js/Number.isFinite number)
                   (pos? number))
          (exact/rationalize (conv/cents->ratio number))))
      (let [ratio (parse-rational-input text)]
        (when (and ratio (pos? (ratio->number ratio)))
          ratio)))))

(defn- parse-note-list
  [value]
  (let [tokens (->> (str/split (str value) #"[,\s]+")
                    (remove str/blank?))]
    (when (seq tokens)
      (let [parsed (mapv parse-note-value tokens)]
        (when (every? some? parsed)
          parsed)))))

(defn- parse-degree-list
  [value]
  (let [tokens (->> (str/split (str value) #"[,\s]+")
                    (remove str/blank?))]
    (when (seq tokens)
      (let [parsed (mapv (fn [token]
                           (when (re-matches #"\d+" token)
                             (js/parseInt token 10)))
                         tokens)]
        (when (every? some? parsed)
          (vec (distinct parsed)))))))

(defn- positive-rational-greater-than-one?
  [ratio]
  (and ratio
       (> (ratio->number ratio) 1)))

(defn- ls-pattern-text
  [meta*]
  (let [pattern (:mos/pattern meta*)
        pattern-name (:mos/pattern.name meta*)]
    (if (string? pattern)
      (format "%dL%ds"
              (count (filter #(= \L %) pattern))
              (count (filter #(= \s %) pattern)))
      (or pattern-name ""))))

(defn- ratio-mos-label
  [{:keys [meta]}]
  (let [ratio (:mos/sL-ratio meta)]
    (format "%s - %s - L:s %sc"
            (:size meta)
            (ls-pattern-text meta)
            (if ratio
              (.toFixed (conv/ratio->cents ratio) 1)
              "?"))))

(defn- ratio-mos-selected
  [state]
  (let [{:keys [results selected-index]} (:ratio-mos state)]
    (when (and (some? selected-index)
               (<= 0 selected-index)
               (< selected-index (count results)))
      (nth results selected-index))))

(defn- generate-edo!
  []
  (let [{:keys [divisions period]} (:edo @editor-state)
        divisions* (parse-whole-number divisions)
        period-cents (parse-cents period)]
    (stop-generator-preview!)
    (if (and divisions* (>= divisions* 2)
             period-cents (> period-cents 0))
      (let [result (normalize-scale-data
                    (-> (edo/from-pattern (repeat divisions* 1)
                                          (conv/cents->ratio period-cents))
                        (assoc-in [:meta :edo/period-cents] period-cents)))]
        (swap! editor-state
               (fn [state*]
                 (-> state*
                     (assoc-in [:edo :result] result)
                     (assoc-in [:edo :error] nil)
                     (assoc-in [:edo :preview?] false))))
        result)
      (do
        (swap! editor-state
               (fn [state*]
                 (-> state*
                     (assoc-in [:edo :result] nil)
                     (assoc-in [:edo :error]
                               "Enter a whole number of divisions, 2 or greater, and a period in cents greater than 0.")
                     (assoc-in [:edo :preview?] false))))
        nil))))

(defn- set-edo-divisions!
  [value]
  (stop-generator-preview!)
  (swap! editor-state
         (fn [state*]
           (-> state*
               (assoc-in [:edo :divisions] value)
               (assoc-in [:edo :result] nil)
               (assoc-in [:edo :error] nil)
               (assoc-in [:edo :preview?] false)))))

(defn- set-edo-period!
  [value]
  (stop-generator-preview!)
  (swap! editor-state
         (fn [state*]
           (-> state*
               (assoc-in [:edo :period] value)
               (assoc-in [:edo :result] nil)
               (assoc-in [:edo :error] nil)
               (assoc-in [:edo :preview?] false)))))

(defn- generate-ratio-mos!
  []
  (let [{:keys [generator period]} (:ratio-mos @editor-state)
        generator* (parse-rational-input generator)
        period* (parse-rational-input period)]
    (stop-generator-preview!)
    (if (and (positive-rational-greater-than-one? generator*)
             (positive-rational-greater-than-one? period*))
      (try
        (let [results (vec (mos/gen->scale-data-vec generator* period*))]
          (if (seq results)
            (do
              (swap! editor-state
                     (fn [state*]
                       (-> state*
                           (assoc-in [:ratio-mos :results] results)
                           (assoc-in [:ratio-mos :selected-index] 0)
                           (assoc-in [:ratio-mos :error] nil)
                           (assoc-in [:ratio-mos :preview?] false))))
              results)
            (do
              (swap! editor-state
                     (fn [state*]
                       (-> state*
                           (assoc-in [:ratio-mos :results] [])
                           (assoc-in [:ratio-mos :selected-index] nil)
                           (assoc-in [:ratio-mos :error]
                                     "No ratio MOS scales found for those inputs.")
                           (assoc-in [:ratio-mos :preview?] false))))
              nil)))
        (catch :default error
          (swap! editor-state
                 (fn [state*]
                   (-> state*
                       (assoc-in [:ratio-mos :results] [])
                       (assoc-in [:ratio-mos :selected-index] nil)
                       (assoc-in [:ratio-mos :error]
                                 (str "Could not generate ratio MOS scales: "
                                      (or (.-message error) error)))
                       (assoc-in [:ratio-mos :preview?] false))))
          nil))
      (do
        (swap! editor-state
               (fn [state*]
                 (-> state*
                     (assoc-in [:ratio-mos :results] [])
                     (assoc-in [:ratio-mos :selected-index] nil)
                     (assoc-in [:ratio-mos :error]
                               "Enter a generator ratio greater than 1 and a period greater than 1.")
                     (assoc-in [:ratio-mos :preview?] false))))
        nil))))

(defn- set-ratio-mos-input!
  [key value]
  (stop-generator-preview!)
  (swap! editor-state
         (fn [state*]
           (-> state*
               (assoc-in [:ratio-mos key] value)
               (assoc-in [:ratio-mos :results] [])
               (assoc-in [:ratio-mos :selected-index] nil)
               (assoc-in [:ratio-mos :error] nil)
               (assoc-in [:ratio-mos :preview?] false)))))

(defn- set-ratio-mos-selection!
  [index]
  (stop-generator-preview!)
  (swap! editor-state
         (fn [state*]
           (-> state*
               (assoc-in [:ratio-mos :selected-index] index)
               (assoc-in [:ratio-mos :error] nil)
               (assoc-in [:ratio-mos :preview?] false)))))

(defn- set-generator-result!
  [generator-key result error]
  (swap! editor-state
         (fn [state*]
           (-> state*
               (assoc-in [generator-key :result] result)
               (assoc-in [generator-key :error] error)
               (assoc-in [generator-key :preview?] false)))))

(defn- set-extra-generator-input!
  [generator-key field value]
  (stop-generator-preview!)
  (swap! editor-state
         (fn [state*]
           (-> state*
               (assoc-in [generator-key field] value)
               (assoc-in [generator-key :result] nil)
               (assoc-in [generator-key :error] nil)
               (assoc-in [generator-key :preview?] false)))))

(defn- update-cross-set-sets!
  [f]
  (stop-generator-preview!)
  (swap! editor-state
         (fn [state*]
           (-> state*
               (update-in [:cross-set :sets] f)
               (assoc-in [:cross-set :result] nil)
               (assoc-in [:cross-set :error] nil)
               (assoc-in [:cross-set :preview?] false)))))

(defn- set-cross-set-ratio!
  [index value]
  (update-cross-set-sets!
   (fn [sets]
     (assoc (vec sets) index value))))

(defn- add-cross-set!
  []
  (update-cross-set-sets! #(conj % "")))

(defn- remove-cross-set!
  [index]
  (update-cross-set-sets!
   (fn [sets]
     (vec (concat (take index sets)
                  (drop (inc index) sets))))))

(defn- generate-custom-ratios!
  []
  (let [{:keys [ratios period]} (:custom-ratios @editor-state)
        ratios* (parse-ratio-list ratios)
        period* (parse-rational-input period)]
    (stop-generator-preview!)
    (cond
      (nil? ratios*)
      (do
        (set-generator-result!
         :custom-ratios nil
         "Enter one or more positive ratios, separated by commas or spaces.")
        nil)

      (not (positive-rational-greater-than-one? period*))
      (do
        (set-generator-result! :custom-ratios nil "Enter a period greater than 1.")
        nil)

      :else
      (try
        (let [scale (vec (ratios/ratios->scale period* ratios*))
              result {:meta {:scale :ratios
                             :period period*
                             :size (count scale)
                             :ratios ratios*}
                      :scale scale}]
          (set-generator-result! :custom-ratios result nil)
          result)
        (catch :default error
          (set-generator-result!
           :custom-ratios nil
           (str "Could not generate custom ratios: "
                (or (.-message error) error)))
          nil)))))

(defn- generate-tritriadic!
  []
  (let [{:keys [triad-ratios period]} (:tritriadic @editor-state)
        triad* (parse-ratio-list triad-ratios)
        period* (parse-rational-input period)]
    (stop-generator-preview!)
    (cond
      (nil? triad*)
      (do
        (set-generator-result!
         :tritriadic nil
         "Enter three positive triad ratios, separated by commas or spaces.")
        nil)

      (not= 3 (count triad*))
      (do
        (set-generator-result!
         :tritriadic nil "Enter exactly three triad ratios.")
        nil)

      (not (positive-rational-greater-than-one? period*))
      (do
        (set-generator-result! :tritriadic nil "Enter a period greater than 1.")
        nil)

      :else
      (try
        (let [raw (scale-utils/tritriadic period* triad*)
              scale (vec (:scale raw))
              result (-> raw
                         (assoc :scale scale)
                         (update :meta assoc
                                 :period period*
                                 :size (count scale)))]
          (set-generator-result! :tritriadic result nil)
          result)
        (catch :default error
          (set-generator-result!
           :tritriadic nil
           (str "Could not generate a tritriadic scale: "
                (or (.-message error) error)))
          nil)))))

(defn- generate-cross-set!
  []
  (let [{:keys [sets period]} (:cross-set @editor-state)
        parsed-sets (mapv parse-ratio-list sets)
        period* (parse-rational-input period)]
    (stop-generator-preview!)
    (cond
      (or (empty? parsed-sets) (some nil? parsed-sets))
      (do
        (set-generator-result!
         :cross-set nil
         "Enter one or more positive ratios for each ratio set.")
        nil)

      (not (positive-rational-greater-than-one? period*))
      (do
        (set-generator-result! :cross-set nil "Enter a period greater than 1.")
        nil)

      :else
      (try
        (let [raw (apply scale-utils/cross-set period* parsed-sets)
              scale (vec (:scale raw))
              result (assoc raw :scale scale)]
          (set-generator-result! :cross-set result nil)
          result)
        (catch :default error
          (set-generator-result!
           :cross-set nil
           (str "Could not generate a cross-set scale: "
                (or (.-message error) error)))
          nil)))))

(defn- generate-diamond!
  []
  (let [{:keys [factors period]} (:diamond @editor-state)
        factors* (parse-ratio-list factors)
        period* (parse-rational-input period)]
    (stop-generator-preview!)
    (cond
      (nil? factors*)
      (do
        (set-generator-result!
         :diamond nil
         "Enter one or more positive factors, separated by commas or spaces.")
        nil)

      (not (positive-rational-greater-than-one? period*))
      (do
        (set-generator-result! :diamond nil "Enter a period greater than 1.")
        nil)

      :else
      (try
        (let [raw (scale-utils/diamond period* factors*)
              scale (vec (:scale raw))
              result (assoc raw :scale scale)]
          (set-generator-result! :diamond result nil)
          result)
        (catch :default error
          (set-generator-result!
           :diamond nil
           (str "Could not generate a diamond scale: "
                (or (.-message error) error)))
          nil)))))

(defn- toggle-open-item!
  [item]
  (swap! editor-state update :open-item
         (fn [current]
           (when-not (= current item) item))))

(defn- step-index
  [steps id]
  (first (keep-indexed
          (fn [index step]
            (when (= id (:id step)) index))
          steps)))

(defn- update-step!
  [id f]
  (swap! editor-state update :steps
         (fn [steps]
           (mapv (fn [step]
                   (if (= id (:id step)) (f step) step))
                 steps))))

(defn- valid-generator?
  [generator]
  (and (number? generator)
       (not (js/Number.isNaN generator))
       (js/Number.isFinite generator)
       (pos? (int generator))))

(defn- mos-patterns-for
  [period generator]
  (when (and (number? period)
             (not (js/Number.isNaN period))
             (pos? (int period))
             (valid-generator? generator))
    (mapv vec (mos-inputs/generate (int period) (int generator)))))

(defn- step-parent-pattern
  [step]
  (when-let [index (:pattern-index step)]
    (when (< index (count (:patterns step)))
      (nth (:patterns step) index))))

(defn- submos-options
  [generator parent-pattern]
  (when (and parent-pattern (valid-generator? generator))
    (let [entries (mos/make-all (int generator) (vec parent-pattern))
          options (mapcat
                   (fn [{:keys [type pattern generator] :as entry}]
                     (map (fn [sub]
                            {:type type
                             :mos (vec (:mos sub))
                             :degree (:degree sub)
                             :search-pattern (vec pattern)
                             :search-generator generator})
                          (:submos entry)))
                   entries)]
      (->> options
           (reduce
            (fn [{:keys [seen options]} option]
              (let [key [(:type option) (:mos option)]]
                (if (contains? seen key)
                  {:seen seen :options options}
                  {:seen (conj seen key)
                   :options (conj options option)})))
            {:seen #{} :options []})
           :options
           vec))))

(defn- marwa-sequence-options
  [parent-pattern]
  (when (seq parent-pattern)
    (vec (marwa/best-generator-sequences (vec parent-pattern)))))

(defn- marwa-permutation-options
  [parent-pattern sequence-data remove-unisons?]
  (when (and parent-pattern sequence-data)
    (vec (:options (marwa/permutation-options
                    (vec parent-pattern)
                    sequence-data
                    remove-unisons?)))))

(defn- normalize-submos-type
  [options selected-type]
  (let [types (set (map :type options))]
    (cond
      (contains? types selected-type) selected-type
      (contains? types :secondary) :secondary
      (contains? types :traverse) :traverse
      :else :secondary)))

(defn- compute-workflow-data
  [step]
  (let [workflow (:workflow step)
        parent-pattern (step-parent-pattern step)
        base (assoc step
                    :submos []
                    :submos-index nil
                    :marwa-sequences []
                    :marwa-sequence-index nil
                    :marwa-permutations []
                    :marwa-permutation-index nil)]
    (case workflow
      :submos
      (let [options (or (submos-options (:generator step) parent-pattern) [])]
        (assoc base
               :submos options
               :submos-type (normalize-submos-type options (:submos-type step))))

      :marwa
      (assoc base
             :marwa-sequences (or (marwa-sequence-options parent-pattern) []))

      base)))

(defn- step-submos-of-type
  [step]
  (filter #(= (:submos-type step) (:type %)) (:submos step)))

(defn- step-selected-submos
  [step]
  (when-let [index (:submos-index step)]
    (let [options (vec (step-submos-of-type step))]
      (when (and (<= 0 index) (< index (count options)))
        (nth options index)))))

(defn- selected-marwa-sequence
  [step]
  (when-let [index (:marwa-sequence-index step)]
    (when (< index (count (:marwa-sequences step)))
      (nth (:marwa-sequences step) index))))

(defn- step-selected-marwa-permutation
  [step]
  (when-let [index (:marwa-permutation-index step)]
    (when (< index (count (:marwa-permutations step)))
      (nth (:marwa-permutations step) index))))

(defn- step-pattern
  [step]
  (case (:workflow step)
    :submos
    (some-> (step-selected-submos step) :mos vec)

    :marwa
    (some-> (step-selected-marwa-permutation step) :scale vec)

    (step-parent-pattern step)))

(defn- step-degrees
  [step]
  (when-let [pattern (step-pattern step)]
    (transform/intervals->degrees pattern)))

(defn- ratio-display
  [ratio]
  (if (exact/exact? ratio)
    (exact/exact->string ratio)
    (format "%.6f" ratio)))

(defn- non-empty-text
  [value]
  (let [text (str/trim (str value))]
    (when (seq text) text)))

(defn- normalize-reference
  [step input-scale]
  (case (:normalize-mode step)
    :custom (parse-note-value (:normalize-custom step))
    (let [index (:normalize-degree step)
          notes (:scale input-scale)]
      (when (and (some? index)
                 (<= 0 index)
                 (< index (count notes)))
        (:bounded-ratio (nth notes index))))))

(defn- step-summary
  [step input-scale]
  (case (step-type step)
    :mos
    (if-let [pattern (step-pattern step)]
      (str (case (:workflow step)
             :submos "SubMOS "
             :marwa "Marwa "
             "MOS ")
           "[" (str/join ", " pattern) "] → degrees ["
           (str/join ", " (step-degrees step)) "]")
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

(defn- step-applied-and-current?
  [step]
  (let [result (:result step)
        type (step-type step)]
    (and (some? result)
         (= type (or (:type result) :mos))
         (case type
           :mos
           (and (= (:generator result) (:generator step))
                (= (:mos-pattern result) (step-pattern step))
                (= (:rotation result) (:rotation step)))

           :add-notes
           (= (:notes result) (:notes step))

           :select-degrees
           (= (:degrees result) (:degrees step))

           :remove-degrees
           (= (:degrees result) (:degrees step))

           :normalize-scale
           (and (= (:normalize-mode result) (:normalize-mode step))
                (= (:normalize-degree result) (:normalize-degree step))
                (= (:normalize-custom result) (:normalize-custom step)))

           false))))

(defn- step-input-scale
  [state index]
  (when (some? index)
    (if (zero? index)
      (:generator-scale-data state)
      (some-> (nth (:steps state) (dec index) nil)
              :result
              :scale-data))))

(defn- step-input-period
  [state index]
  (some-> (step-input-scale state index) :scale count))

(defn- add-step-enabled?
  [state]
  (if (seq (:steps state))
    (step-applied-and-current? (peek (:steps state)))
    (some? (:generator-scale-data state))))

(defn- new-step
  [type id]
  (case type
    :mos
    {:id id
     :type :mos
     :workflow :mos
     :generator nil
     :patterns []
     :pattern-index nil
     :submos []
     :submos-type :secondary
     :submos-index nil
     :marwa-sequences []
     :marwa-sequence-index nil
     :marwa-permutations []
     :marwa-permutation-index nil
     :remove-unisons? false
     :rotation 0
     :result nil
     :error nil}

    :add-notes
    {:id id
     :type :add-notes
     :notes ""
     :result nil
     :error nil}

    :select-degrees
    {:id id
     :type :select-degrees
     :degrees ""
     :result nil
     :error nil}

    :remove-degrees
    {:id id
     :type :remove-degrees
     :degrees ""
     :result nil
     :error nil}

    :normalize-scale
    {:id id
     :type :normalize-scale
     :normalize-mode :degree
     :normalize-degree nil
     :normalize-custom ""
     :result nil
     :error nil}

    {:id id
     :type type
     :result nil
     :error nil}))

(defn- open-add-step-modal!
  []
  (when (add-step-enabled? @editor-state)
    (swap! editor-state assoc :add-step-modal-open? true)))

(defn- close-add-step-modal!
  []
  (swap! editor-state assoc :add-step-modal-open? false))

(defn- add-step!
  [type]
  (let [state @editor-state]
    (when (add-step-enabled? state)
      (let [id (:next-step-id state)]
        (swap! editor-state
               (fn [state*]
                 (-> state*
                     (update :steps conj (new-step type id))
                     (assoc :next-step-id (inc id)
                            :open-item id
                            :add-step-modal-open? false))))))))

(defn- set-step-notes!
  [id notes]
  (update-step! id
                (fn [step]
                  (assoc step :notes notes :error nil))))

(defn- set-step-degrees!
  [id degrees]
  (update-step! id
                (fn [step]
                  (assoc step :degrees degrees :error nil))))

(defn- set-step-normalize-mode!
  [id mode]
  (update-step! id
                (fn [step]
                  (assoc step :normalize-mode mode :error nil))))

(defn- set-step-normalize-degree!
  [id index]
  (update-step! id
                (fn [step]
                  (assoc step
                         :normalize-mode :degree
                         :normalize-degree index
                         :error nil))))

(defn- set-step-normalize-custom!
  [id value]
  (update-step! id
                (fn [step]
                  (assoc step
                         :normalize-mode :custom
                         :normalize-custom value
                         :error nil))))

(defn- set-step-generator!
  [id generator]
  (swap! editor-state
         (fn [state]
           (let [steps (:steps state)
                 index (step-index steps id)
                 period (step-input-period state index)
                 patterns (or (when (some? period)
                                (mos-patterns-for period generator))
                              [])]
             (update state :steps
                     (fn [steps*]
                       (mapv (fn [step]
                               (if (= id (:id step))
                                 (compute-workflow-data
                                  (assoc step
                                         :generator generator
                                         :patterns patterns
                                         :pattern-index nil
                                         :error nil))
                                 step))
                             steps*)))))))

(defn- set-step-pattern!
  [id pattern-index]
  (update-step! id
                (fn [step]
                  (compute-workflow-data
                   (assoc step :pattern-index pattern-index :error nil)))))

(defn- set-step-workflow!
  [id workflow]
  (update-step! id
                (fn [step]
                  (compute-workflow-data
                   (assoc step :workflow workflow :error nil)))))

(defn- set-step-submos-type!
  [id submos-type]
  (update-step! id
                (fn [step]
                  (assoc step
                         :submos-type submos-type
                         :submos-index nil
                         :error nil))))

(defn- set-step-submos-index!
  [id submos-index]
  (update-step! id
                (fn [step]
                  (assoc step :submos-index submos-index :error nil))))

(defn- refresh-marwa-permutations
  [step]
  (let [sequence-data (selected-marwa-sequence step)
        parent-pattern (step-parent-pattern step)
        permutations (or (marwa-permutation-options
                          parent-pattern
                          sequence-data
                          (:remove-unisons? step))
                         [])]
    (assoc step
           :marwa-permutations permutations
           :marwa-permutation-index nil)))

(defn- set-step-marwa-sequence-index!
  [id sequence-index]
  (update-step! id
                (fn [step]
                  (-> step
                      (assoc :marwa-sequence-index sequence-index
                             :error nil)
                      refresh-marwa-permutations))))

(defn- set-step-marwa-permutation-index!
  [id permutation-index]
  (update-step! id
                (fn [step]
                  (assoc step
                         :marwa-permutation-index permutation-index
                         :error nil))))

(defn- set-step-remove-unisons!
  [id remove-unisons?]
  (update-step! id
                (fn [step]
                  (-> (assoc step
                             :remove-unisons? remove-unisons?
                             :error nil)
                      refresh-marwa-permutations))))

(defn- set-step-rotation!
  [id rotation]
  (update-step! id
                (fn [step]
                  (assoc step :rotation rotation :error nil))))

(defn- step-transform
  [step input-scale]
  (case (step-type step)
    :mos
    (if-let [pattern (step-pattern step)]
      (let [result (transform/apply-mos input-scale
                                         {:pattern pattern
                                          :rotation (:rotation step)})]
        {:result (assoc result
                        :type :mos
                        :generator (:generator step)
                        :mos-pattern pattern
                        :rotation (:rotation step))})
      {:error "Select a pattern for the chosen workflow."})

    :add-notes
    (if-let [notes* (parse-note-list (:notes step))]
      (let [result (transform/add-notes input-scale notes*)]
        {:result {:type :add-notes
                  :notes (:notes step)
                  :ratios notes*
                  :scale-data (:scale-data result)}})
      {:error "Enter one or more positive notes as ratios/floats or cents like 700c."})

    :select-degrees
    (let [degrees* (parse-degree-list (:degrees step))
          scale-size (count (:scale input-scale))]
      (cond
        (nil? degrees*)
        {:error "Enter one or more degree numbers, separated by commas or spaces."}

        (some #(>= % scale-size) degrees*)
        {:error (format "Degree numbers must be less than %d." scale-size)}

        :else
        (let [result (transform/select-degrees input-scale degrees*)
              scale-data (:scale-data result)]
          (if (seq (:scale scale-data))
            {:result {:type :select-degrees
                      :degrees (:degrees step)
                      :degree-indices degrees*
                      :scale-data scale-data}}
            {:error "The selected degrees leave no notes."}))))

    :remove-degrees
    (let [degrees* (parse-degree-list (:degrees step))
          scale-size (count (:scale input-scale))]
      (cond
        (nil? degrees*)
        {:error "Enter one or more degree numbers, separated by commas or spaces."}

        (some #(>= % scale-size) degrees*)
        {:error (format "Degree numbers must be less than %d." scale-size)}

        :else
        (let [result (transform/remove-degrees input-scale degrees*)
              scale-data (:scale-data result)]
          (if (seq (:scale scale-data))
            {:result {:type :remove-degrees
                      :degrees (:degrees step)
                      :degree-indices degrees*
                      :scale-data scale-data}}
            {:error "Removing those degrees leaves no notes."}))))

    :normalize-scale
    (if-let [reference (normalize-reference step input-scale)]
      (let [result (transform/normalize-scale input-scale reference)]
        {:result {:type :normalize-scale
                  :normalize-mode (:normalize-mode step)
                  :normalize-degree (:normalize-degree step)
                  :normalize-custom (:normalize-custom step)
                  :normalize-ratio reference
                  :scale-data (:scale-data result)}})
      {:error "Select a note or enter a positive custom ratio or cents value."})

    {:error "Unknown transformation type."}))

(defn- normalize-reference-from-result
  [result input-scale]
  (if (= :custom (:normalize-mode result))
    (:normalize-ratio result)
    (let [index (:normalize-degree result)
          notes (:scale input-scale)]
      (when (and (some? index)
                 (<= 0 index)
                 (< index (count notes)))
        (:bounded-ratio (nth notes index))))))

(defn- reapply-result
  [step input-scale]
  (let [result (:result step)
        type (step-type step)]
    (case type
      :mos
      (let [transformed (transform/apply-mos
                         input-scale
                         {:pattern (:mos-pattern result)
                          :rotation (:rotation result)})]
        (assoc step :result
               (assoc result
                      :mos-degrees (:degrees transformed)
                      :scale-data (:scale-data transformed))))

      :add-notes
      (assoc-in step [:result :scale-data]
                (:scale-data (transform/add-notes input-scale (:ratios result))))

      :select-degrees
      (assoc-in step [:result :scale-data]
                (:scale-data (transform/select-degrees input-scale (:degree-indices result))))

      :remove-degrees
      (assoc-in step [:result :scale-data]
                (:scale-data (transform/remove-degrees input-scale (:degree-indices result))))

      :normalize-scale
      (let [reference (normalize-reference-from-result result input-scale)
            transformed (transform/normalize-scale input-scale reference)]
        (assoc step :result
               (assoc result
                      :normalize-ratio reference
                      :scale-data (:scale-data transformed))))

      step)))

(defn- recompute-applied-chain
  [steps input-scale-data]
  (let [[applied remaining] (split-with :result steps)
        [recomputed final-scale]
        (reduce
         (fn [[updated-steps current-scale] step]
           (let [updated-step (reapply-result step current-scale)]
             [(conj updated-steps updated-step)
              (get-in updated-step [:result :scale-data])]))
         [[] input-scale-data]
         applied)]
    {:steps (into recomputed remaining)
     :scale-data final-scale}))

(defn- chain-current-scale-data
  [steps fallback]
  (or (last (keep (fn [step]
                    (some-> step :result :scale-data))
                  steps))
      fallback))

(defn- apply-generator-scale!
  [scale-data selected]
  (let [scale-data (normalize-scale-data scale-data)
        state @editor-state
        steps (:steps state)
        old-scale-data (:generator-scale-data state)
        old-size (count (:scale old-scale-data))
        new-size (count (:scale scale-data))
        size-changed? (not= old-size new-size)
        generator-changed? (not= scale-data old-scale-data)
        clear-steps? (and (seq steps) size-changed?)
        recompute-steps? (and (seq steps)
                              (not size-changed?)
                              generator-changed?)]
    (if (and clear-steps?
             (not (js/confirm
                   (str "Changing the tuning generator to a different scale size will remove "
                        (count steps)
                        " transformation step"
                        (when (not= 1 (count steps)) "s")
                        ". Continue?"))))
      false
      (let [{recomputed-steps :steps
             recomputed-scale :scale-data}
            (when recompute-steps?
              (recompute-applied-chain steps scale-data))]
        (swap! editor-state
               (fn [state*]
                 (cond-> (-> state*
                             (assoc :selected selected
                                    :generator-scale-data scale-data
                                    :generator-type (:type selected)
                                    :generator-modal-open? false
                                    :meru-favorites-open? false)
                             clear-generator-preview-flags)
                   (or (empty? steps) clear-steps?)
                   (assoc :scale-data scale-data)
                   clear-steps?
                   (assoc :steps []
                          :open-item :generator)
                   recompute-steps?
                   (assoc :steps recomputed-steps
                          :scale-data recomputed-scale))))
        (when (or (empty? steps) clear-steps? recompute-steps?)
          (runtime/set-scale!
           {:context [(if recompute-steps?
                        recomputed-scale
                        scale-data)]
            :active-scale 0}))
        true))))

(defn- cps-selected-summary
  [scale-data]
  (let [meta* (:meta scale-data)
        factors (or (:cps/factors meta*) [])]
    (format "CPS set %s · [%s] · period %s · %d notes"
            (:cps/size meta*)
            (str/join ", " factors)
            (:period meta*)
            (count (:scale scale-data)))))

(defn- use-cps-scale!
  [scale-data]
  (let [applied? (apply-generator-scale!
                  scale-data
                  {:type :cps
                   :summary (cps-selected-summary scale-data)})]
    (when applied?
      (swap! editor-state assoc-in [:cps :preview?] false))
    applied?))

(defn- use-edo-scale!
  [scale-data]
  (apply-generator-scale!
   scale-data
   {:type :edo
    :summary (format "EDO %s · period %sc · %d notes"
                     (get-in scale-data [:meta :edo/divisions])
                     (get-in scale-data [:meta :edo/period-cents])
                     (count (:scale scale-data)))}))

(defn- use-ratio-mos-scale!
  [scale-data]
  (let [{:keys [generator period]} (:ratio-mos @editor-state)]
    (apply-generator-scale!
     scale-data
     {:type :ratio-mos
      :summary (format "Ratio MOS %s · period %s · %s"
                       (str/trim (str generator))
                       (str/trim (str period))
                       (ratio-mos-label scale-data))})))

(defn- use-custom-ratios-scale!
  [scale-data]
  (let [{:keys [ratios period]} (:custom-ratios @editor-state)]
    (apply-generator-scale!
     scale-data
     {:type :custom-ratios
      :summary (format "Custom (ratios->scale) %s · period %s · %d notes"
                       (str/trim (str ratios))
                       (str/trim (str period))
                       (count (:scale scale-data)))})))

(defn- use-tritriadic-scale!
  [scale-data]
  (let [{:keys [triad-ratios period]} (:tritriadic @editor-state)]
    (apply-generator-scale!
     scale-data
     {:type :tritriadic
      :summary (format "Tritriadic %s · period %s · %d notes"
                       (str/trim (str triad-ratios))
                       (str/trim (str period))
                       (count (:scale scale-data)))})))

(defn- use-cross-set-scale!
  [scale-data]
  (let [{:keys [sets period]} (:cross-set @editor-state)]
    (apply-generator-scale!
     scale-data
     {:type :cross-set
      :summary (format "Cross-set %d sets · period %s · %d notes"
                       (count sets)
                       (str/trim (str period))
                       (count (:scale scale-data)))})))

(defn- use-diamond-scale!
  [scale-data]
  (let [{:keys [factors period]} (:diamond @editor-state)]
    (apply-generator-scale!
     scale-data
     {:type :diamond
      :summary (format "Diamond %s · period %s · %d notes"
                       (str/trim (str factors))
                       (str/trim (str period))
                       (count (:scale scale-data)))})))

(defn- use-meru-ring!
  [{:keys [series scale ring-index ring-size]}]
  (let [{:keys [coefs g]} series
        formula (meru/coefs->formula coefs)
        seed (get-in series [:recurrent-series :seed])
        seed-index (get-in series [:recurrent-series :index])
        scale-data (meru/ring-scale-data scale [coefs g] ring-index)
        summary (format "Meru %s · ring %d%s · %d notes"
                        formula
                        (inc ring-index)
                        (if seed
                          (format " · seed [%s] index %d"
                                  (meru/seed->text seed)
                                  seed-index)
                          "")
                        ring-size)]
    (apply-generator-scale!
     scale-data
     {:type :meru
      :formula formula
      :ring-index ring-index
      :ring-size ring-size
      :summary summary})))

(defn- generate-cps!
  []
  (let [{:keys [factors set-size period]} (:cps @editor-state)]
    (stop-generator-preview!)
    (if (cps-inputs/valid-inputs? set-size factors period)
      (let [result (cps-inputs/generate set-size factors period)]
        (swap! editor-state
               (fn [state*]
                 (-> state*
                     (assoc-in [:cps :result] result)
                     (assoc-in [:cps :error] nil)
                     (assoc-in [:cps :preview?] false))))
        result)
      (do
        (swap! editor-state
               (fn [state*]
                 (-> state*
                     (assoc-in [:cps :result] nil)
                     (assoc-in [:cps :error]
                               "Enter factors, a positive set size, and a period greater than 1.")
                     (assoc-in [:cps :preview?] false))))
        nil))))

(defn- set-cps-input!
  [key value]
  (stop-generator-preview!)
  (swap! editor-state
         (fn [state*]
           (-> state*
               (assoc-in [:cps key] value)
               (assoc-in [:cps :result] nil)
               (assoc-in [:cps :error] nil)
               (assoc-in [:cps :preview?] false)))))

(defn- close-generator-modal!
  []
  (stop-generator-preview!)
  (swap! editor-state assoc :generator-modal-open? false))

(defn- apply-step!
  [id]
  (let [state @editor-state
        steps (:steps state)
        index (step-index steps id)
        step (when (some? index) (nth steps index))
        input-scale-data (when (some? index) (step-input-scale state index))
        transformed (when (and step
                               input-scale-data
                               (seq (:scale input-scale-data)))
                      (try
                        (step-transform step input-scale-data)
                        (catch :default e
                          {:error (str "Transformation failed: "
                                       (or (.-message e) e))})))
        error (cond
                (nil? step) "Transformation step not found."
                (nil? input-scale-data) "The previous step has no scale."
                (not (seq (:scale input-scale-data))) "The previous step has no notes."
                (:error transformed) (:error transformed)
                (nil? (:result transformed)) "Transformation failed."
                :else nil)]
    (if error
      (when step
        (update-step! id
                      (fn [step*]
                        (assoc step* :error error))))
      (let [result (:result transformed)
              result-scale-data (:scale-data result)
              old-count (some-> (get-in step [:result :scale-data]) :scale count)
              new-count (count (:scale result-scale-data))
              size-changed? (not= old-count new-count)
              downstream (subvec steps (inc index))
              proceed? (or (empty? downstream)
                           (not size-changed?)
                           (js/confirm
                            (str "Applying this step changes the scale size and will remove "
                                 (count downstream)
                                 " downstream transformation step"
                                 (when (not= 1 (count downstream)) "s")
                                 ". Continue?")))]
          (when proceed?
            (let [result-step (assoc step
                                     :result result
                                     :error nil)
                  base-steps (conj (subvec steps 0 index) result-step)
                  recomputed (when (and (seq downstream)
                                        (not size-changed?))
                               (recompute-applied-chain
                                downstream
                                result-scale-data))
                  new-steps (if (and (seq downstream)
                                     (not size-changed?))
                              (into base-steps (:steps recomputed))
                              base-steps)
                  new-scale (if (and (seq downstream)
                                     (not size-changed?))
                              (:scale-data recomputed)
                              result-scale-data)]
              (swap! editor-state
                     (fn [state*]
                       (assoc state*
                              :steps new-steps
                              :scale-data new-scale)))
              (runtime/set-scale!
               {:context [new-scale]
                :active-scale 0})))))))

(defn- remove-step!
  [id]
  (let [state @editor-state
        steps (:steps state)
        index (step-index steps id)]
    (when (some? index)
      (let [downstream-count (- (count steps) (inc index))
            proceed? (or (zero? downstream-count)
                         (js/confirm
                          (str "Removing this transformation will also remove "
                               downstream-count
                               " downstream transformation step"
                               (when (not= 1 downstream-count) "s")
                               ". Continue?")))]
        (when proceed?
          (let [remaining (subvec steps 0 index)
                removed-ids (into #{id}
                                  (map :id (subvec steps (inc index))))
                scale-data (chain-current-scale-data
                            remaining
                            (:generator-scale-data state))]
            (swap! editor-state
                   (fn [state*]
                     (cond-> (assoc state*
                                    :steps remaining
                                    :scale-data scale-data)
                       (contains? removed-ids (:open-item state*))
                       (assoc :open-item (if (seq remaining)
                                           (:id (peek remaining))
                                           :generator)))))
            (when (seq (:scale scale-data))
              (runtime/set-scale!
               {:context [scale-data]
                :active-scale 0}))))))))

(defn- scale-ratios-panel
  []
  (let [scale-data (:scale-data @editor-state)]
    [:div {:style {:width 190
                   :flex-shrink 0
                   :min-height 600
                   :box-sizing "border-box"
                   :border "1px solid #999"
                   :padding 8}}
     [:div {:style {:font-weight 600
                    :margin-bottom 8}}
      "Scale ratios"]
     [:div {:style {:font-family "monospace"
                    :font-size 12
                    :line-height 1.5
                    :overflow "auto"
                    :max-height 560}}
      (if (seq (:scale scale-data))
        (for [[index note] (map-indexed vector (:scale scale-data))]
          ^{:key index}
          [:div {:data-testid "scale-ratios-entry"}
           (format "%d: %.6f"
                   (or (:edo/degree note)
                       (:degree note)
                       index)
                   (ratio->number (:bounded-ratio note)))])
        [:span {:style {:color "#666"}} "No scale selected."])]]))

(defn- generator-block
  []
  (let [state @editor-state
        open? (= :generator (:open-item state))]
    [:div {:style {:border "1px solid #999"
                   :padding 8
                   :box-sizing "border-box"}}
     [:button {:type "button"
               :on-click (fn [_] (toggle-open-item! :generator))
               :style {:display "flex"
                       :width "100%"
                       :justify-content "space-between"
                       :align-items "center"
                       :padding 0
                       :border "none"
                       :background "none"
                       :cursor "pointer"
                       :font-family "inherit"
                       :font-size "inherit"
                       :font-weight 600
                       :text-align "left"}}
      [:span "Tuning generator"]
      [:span (if open? "▾" "▸")]]
     [:div {:style {:font-size 12
                    :color "#555"
                    :margin "6px 0"}}
      (selected-summary (:selected state))]
     (when open?
       [:div
        [:div {:style {:display "flex"
                       :align-items "center"
                       :gap 8
                       :margin-bottom 8
                       :flex-wrap "wrap"}}
         [:label {:for "editor-generator-type"} "Generator type"]
         [:select {:id "editor-generator-type"
                   :value (name (:generator-type state))
                   :on-change (fn [event]
                                (swap! editor-state assoc
                                       :generator-type
                                       (keyword (.. event -target -value))))}
          [:option {:value "edo"} "EDO"]
          [:option {:value "ratio-mos"} "Ratio MOS"]
          [:option {:value "cps"} "CPS"]
          [:option {:value "custom-ratios"} "Custom (ratios->scale)"]
          [:option {:value "tritriadic"} "Tritriadic"]
          [:option {:value "cross-set"} "Cross-set"]
          [:option {:value "diamond"} "Diamond"]
          [:option {:value "meru"} "Meru"]]
         [:button {:type "button"
                   :on-click (fn [_] (open-generator-picker!))}
          (case (:generator-type state)
            :edo "Open EDO generator"
            :ratio-mos "Open Ratio MOS generator"
            :cps "Open CPS generator"
            :custom-ratios "Open Custom (ratios->scale) generator"
            :tritriadic "Open Tritriadic generator"
            :cross-set "Open Cross-set generator"
            :diamond "Open Diamond generator"
            :meru "Open Meru favorites"
            "Open generator")]]])]))

(defn- step-header-summary
  [step input-scale]
  (str (step-summary step input-scale)
       (when (and (:result step)
                  (not (step-applied-and-current? step)))
         " · pending changes")))

(defn- pattern-label
  [index pattern]
  (str index " · [" (str/join ", " pattern) "] · " (count pattern) " notes"))

(defn- workflow-controls
  [step]
  (let [id (:id step)
        workflow (:workflow step)
        patterns (:patterns step)
        pattern-index (:pattern-index step)
        submos-types (->> (:submos step)
                          (map :type)
                          distinct
                          (sort-by #(case % :secondary 0 :traverse 1 2))
                          vec)
        submos-options (vec (step-submos-of-type step))
        submos-index (:submos-index step)
        sequences (:marwa-sequences step)
        sequence-index (:marwa-sequence-index step)
        permutations (:marwa-permutations step)
        permutation-index (:marwa-permutation-index step)]
    [:div
     [:label [:span "Workflow"]
      [:select {:style {:display "block"
                        :width "100%"}
                :value (name workflow)
                :on-change (fn [event]
                             (set-step-workflow!
                              id
                              (keyword
                               (.. event -target -value))))}
       [:option {:value "mos"} "MOS"]
       [:option {:value "submos"} "SubMOS"]
       [:option {:value "marwa"} "Marwa"]]]
     [:label [:span (if (= workflow :mos) "MOS pattern" "Parent MOS")]
      [:select {:style {:display "block"
                        :width "100%"}
                :disabled (empty? patterns)
                :value (if (some? pattern-index)
                         (str pattern-index)
                         "")
                :on-change (fn [event]
                             (let [value (.. event -target -value)]
                               (set-step-pattern!
                                id
                                (when (seq value)
                                  (js/parseInt value 10)))))}
       [:option {:value ""}
        (if (empty? patterns)
          "No MOS patterns. Check the generator."
          "Select a MOS pattern")]
       (for [[index pattern] (map-indexed vector patterns)]
         ^{:key index}
         [:option {:value (str index)}
          (pattern-label index pattern)])]]
     (when (= workflow :submos)
       [:div
        (if (seq submos-types)
          [:label [:span "SubMOS type"]
           [:select {:style {:display "block"
                             :width "100%"}
                     :value (name (:submos-type step))
                     :on-change (fn [event]
                                  (set-step-submos-type!
                                   id
                                   (keyword
                                    (.. event -target -value))))}
            (for [type submos-types]
              ^{:key type}
              [:option {:value (name type)}
               (case type
                 :secondary "Secondary MOS"
                 :traverse "Traverse MOS"
                 (name type))])]]
          [:p {:style {:font-size 12 :color "#666"}}
           "Choose a parent MOS and generator to search SubMOS."])
        (when (seq submos-options)
          [:label [:span "SubMOS"]
           [:select {:style {:display "block"
                             :width "100%"}
                     :disabled (empty? submos-options)
                     :value (if (some? submos-index)
                              (str submos-index)
                              "")
                     :on-change (fn [event]
                                  (let [value (.. event -target -value)]
                                    (set-step-submos-index!
                                     id
                                     (when (seq value)
                                       (js/parseInt value 10)))))}
            [:option {:value ""} "Select a subMOS"]
            (for [[index option] (map-indexed vector submos-options)]
              ^{:key index}
              [:option {:value (str index)}
               (format "%d notes · [%s]"
                       (count (:mos option))
                       (str/join " " (:mos option)))])]])])
     (when (= workflow :marwa)
       [:div
        [:label [:span "Generator sequence"]
         [:select {:style {:display "block"
                           :width "100%"}
                   :disabled (empty? sequences)
                   :value (if (some? sequence-index)
                            (str sequence-index)
                            "")
                   :on-change (fn [event]
                                (let [value (.. event -target -value)]
                                  (set-step-marwa-sequence-index!
                                   id
                                   (when (seq value)
                                     (js/parseInt value 10)))))}
          [:option {:value ""}
           (if (empty? sequences)
             "No generator sequences"
             "Select a generator sequence")]
          (for [[index sequence-data] (map-indexed vector sequences)]
            ^{:key index}
            [:option {:value (str index)}
             (format "%s · [%s]"
                     (:generator sequence-data)
                     (str/join " " (:sequence sequence-data)))])]]
        [:label [:span "Permutation"]
         [:select {:style {:display "block"
                           :width "100%"}
                   :disabled (empty? permutations)
                   :value (if (some? permutation-index)
                            (str permutation-index)
                            "")
                   :on-change (fn [event]
                                (let [value (.. event -target -value)]
                                  (set-step-marwa-permutation-index!
                                   id
                                   (when (seq value)
                                     (js/parseInt value 10)))))}
          [:option {:value ""}
           (if (empty? permutations)
             "Select a generator sequence first"
             "Select a permutation")]
          (for [[index option] (map-indexed vector permutations)]
            ^{:key index}
            [:option {:value (str index)}
             (if (:original? option)
               (format "Original · [%s]"
                       (str/join " " (:scale option)))
               (format "Permutation %d · [%s]"
                       index
                       (str/join " " (:scale option))))])]]
        [:label [:span "Remove unisons"]
         [:input {:type "checkbox"
                  :checked (:remove-unisons? step)
                  :on-change (fn [event]
                               (set-step-remove-unisons!
                                id
                                (.. event -target -checked)))}]]])]))

(defn- mos-step-controls
  [step input-scale]
  (let [id (:id step)
        period (some-> input-scale :scale count)]
    [:div
     [:div {:class "wt__mos-form"}
      [mos-inputs/inputs
       {:period period
        :generator (:generator step)
        :on-generator-change (fn [value]
                               (set-step-generator! id value))
        :period-read-only? true
        :period-help " (scale size from the previous step)"
        :nil-on-empty-generator? true}]]
     [workflow-controls step]
     [:label [:span "Rotate scale"]
      [:input {:type "number"
               :style {:display "block"
                       :width "100%"}
               :value (:rotation step)
               :on-change (fn [event]
                            (let [rotation (js/parseInt
                                            (.. event -target -value)
                                            10)]
                              (set-step-rotation!
                               id
                               (if (js/Number.isNaN rotation)
                                0
                                 rotation))))}]]]))

(defn- add-notes-step-controls
  [step]
  (let [id (:id step)]
    [:div
     [:label [:span "Notes"]
      [:textarea {:rows 3
                  :placeholder "3/2, 700c"
                  :style {:display "block"
                          :width "100%"
                          :box-sizing "border-box"
                          :font-family "inherit"}
                  :value (:notes step)
                  :on-change (fn [event]
                               (set-step-notes!
                                id
                                (.. event -target -value)))}]]
     [:p {:style {:margin "4px 0 0"
                  :font-size 12
                  :color "#666"}}
      "One or more notes separated by commas, spaces, or newlines. Use ratios/floats or cents like 700c."]]))

(defn- degree-step-controls
  [step hint]
  (let [id (:id step)]
    [:div
     [:label [:span "Degrees"]
      [:input {:type "text"
               :placeholder "1, 3, 5"
               :style {:display "block"
                       :width "100%"}
               :value (:degrees step)
               :on-change (fn [event]
                            (set-step-degrees!
                             id
                             (.. event -target -value)))}]]
     [:p {:style {:margin "4px 0 0"
                  :font-size 12
                  :color "#666"}}
      hint]]))

(defn- normalize-note-label
  [index note]
  (format "%d · %s · %sc"
          index
          (ratio-display (:bounded-ratio note))
          (.toFixed (conv/ratio->cents (:bounded-ratio note)) 1)))

(defn- normalize-step-controls
  [step input-scale]
  (let [id (:id step)
        mode (:normalize-mode step)
        value (if (= mode :custom)
                "custom"
                (if (some? (:normalize-degree step))
                  (str (:normalize-degree step))
                  ""))]
    [:div
     [:label [:span "Note to normalize"]
      [:select {:style {:display "block"
                        :width "100%"}
                :value value
                :on-change (fn [event]
                             (let [selected (.. event -target -value)]
                               (cond
                                 (= selected "custom")
                                 (set-step-normalize-mode! id :custom)

                                 (seq selected)
                                 (set-step-normalize-degree!
                                  id
                                  (js/parseInt selected 10))

                                 :else
                                 (set-step-normalize-degree! id nil))))}
       [:option {:value ""} "Select a note"]
       (for [[index note] (map-indexed vector (:scale input-scale))]
         ^{:key index}
         [:option {:value (str index)}
          (normalize-note-label index note)])
       [:option {:value "custom"} "Custom ratio or cents"]]]
     (when (= mode :custom)
       [:label {:style {:display "block" :margin-top 8}}
        [:span "Custom ratio or cents"]
        [:input {:type "text"
                 :placeholder "3/2 or 700c"
                 :style {:display "block"
                         :width "100%"}
                 :value (:normalize-custom step)
                 :on-change (fn [event]
                              (set-step-normalize-custom!
                               id
                               (.. event -target -value)))}]])]))

(defn- step-controls
  [step input-scale]
  (case (step-type step)
    :mos [mos-step-controls step input-scale]
    :add-notes [add-notes-step-controls step]
    :select-degrees [degree-step-controls
                     step
                     "Degree numbers to keep, separated by commas or spaces."]
    :remove-degrees [degree-step-controls
                     step
                     "Degree numbers to remove, separated by commas or spaces."]
    :normalize-scale [normalize-step-controls step input-scale]
    nil))

(defn- transformation-step
  [step input-scale open?]
  (let [id (:id step)]
    [:div {:style {:border "1px solid #999"
                   :padding 8
                   :margin-top 8
                   :box-sizing "border-box"}}
     [:div {:style {:display "flex"
                    :align-items "flex-start"
                    :gap 8}}
      [:button {:type "button"
                :on-click (fn [_] (toggle-open-item! id))
                :style {:display "flex"
                        :flex "1"
                        :min-width 0
                        :justify-content "space-between"
                        :align-items "flex-start"
                        :padding 0
                        :border "none"
                        :background "none"
                        :cursor "pointer"
                        :font-family "inherit"
                        :font-size "inherit"
                        :text-align "left"}}
       [:div {:style {:min-width 0}}
        [:div {:style {:font-weight 600}}
         (transform-type-label (step-type step))]
        [:div {:style {:font-size 12
                       :color "#555"
                       :margin-top 4}}
         (step-header-summary step input-scale)]]
       [:span (if open? "▾" "▸")]]
      [:button {:type "button"
                :on-click (fn [_] (remove-step! id))
                :title "Remove this transformation"
                :style {:flex-shrink 0
                        :padding "2px 6px"
                        :border "1px solid #bbb"
                        :background "#fff"
                        :cursor "pointer"
                        :font-size 11}}
       "Remove"]]
     (when open?
       [:div
        [:div {:style {:display "flex"
                       :align-items "center"
                       :gap 8
                       :flex-wrap "wrap"
                       :margin "8px 0"}}
         [:span "Transformation type"]
         [:strong (transform-type-label (step-type step))]
         [:button {:type "button"
                   :on-click (fn [_] (apply-step! id))}
          "Transform"]]
        (step-controls step input-scale)
        [:div {:style {:margin-top 8
                       :padding 6
                       :border "1px solid #ddd"
                       :background "#fafafa"
                       :font-size 12
                       :max-height 120
                       :overflow "auto"}}
         [:div {:style {:font-weight 600
                        :margin-bottom 4}}
          "Summary"]
         [:div (step-summary step input-scale)]]
        (when (:error step)
          [:p {:style {:color "red"
                       :font-size 12}}
           (:error step)])])]))

(defn- add-step-button
  []
  (let [state @editor-state
        enabled? (add-step-enabled? state)]
    [:button {:type "button"
              :disabled (not enabled?)
              :on-click (fn [_] (open-add-step-modal!))
              :title (cond
                       enabled? "Add a transformation step"
                       (seq (:steps state)) "Apply the current step before adding another."
                       :else "Generate a scale first.")
              :style {:width "100%"
                      :margin-top 8
                      :padding "6px 8px"
                      :border "1px dashed #999"
                      :background "none"
                      :cursor (if enabled? "pointer" "default")
                      :opacity (if enabled? 1 0.5)
                      :text-align "left"}}
     "+ Add new step"]))

(defn- stairs-icon
  []
  [:svg {:viewBox "0 0 24 24"
         :width 24
         :height 24
         :aria-hidden "true"}
   [:path {:d "M15,5V9H11V13H7V17H3V20H10V16H14V12H18V8H22V5H15Z"
           :fill "currentColor"}]])

(defn- stairs-button
  []
  [:button {:type "button"
            :aria-label "Show or hide scale ratios"
            :title "Show/hide scale ratios"
            :on-click (fn [_]
                        (swap! editor-state update :scale-panel-open? not))
            :style {:padding 4
                    :border "none"
                    :background "none"
                    :cursor "pointer"
                    :color "#111"}}
   [stairs-icon]])

(defn- preview-controls
  [{:keys [generator-key scale-data preview? on-use]}]
  [:div
   [:div {:style {:display "flex"
                  :gap 8
                  :flex-wrap "wrap"
                  :align-items "center"
                  :margin "8px 0"}}
    [:button {:type "button"
              :on-click (fn [_] (preview-scale! generator-key scale-data))}
     "Preview scale"]
    [:button {:type "button"
              :disabled (not preview?)
              :on-click (fn [_] (player/play-test-note!))}
     "Test note"]
    [:button {:type "button"
              :on-click (fn [_] (on-use scale-data))}
     "Use this scale"]]
   [:p {:style {:margin "0 0 8px"
                :font-size 12
                :color "#666"}}
    (if preview?
      "Preview loaded into MIDI. Press Test note to listen, or play your MIDI controller."
      "To listen, press Preview scale, then Test note or play your MIDI controller.")]])

(defn- edo-generator-content
  []
  (let [{:keys [divisions period result error preview?]} (:edo @editor-state)]
    [:div
     [:h2 {:style {:margin-top 0}} "EDO generator"]
     [:div {:style {:display "flex"
                    :gap 8
                    :flex-wrap "wrap"
                    :align-items "flex-end"
                    :margin "0 0 8px"}}
      [:label [:span "Divisions"]
       [:input {:type "number"
                :min 2
                :step 1
                :style {:display "block" :width 90}
                :value divisions
                :on-change (fn [event]
                             (set-edo-divisions!
                              (.. event -target -value)))}]]
      [:label [:span "Period (cents)"]
       [:input {:type "number"
                :step "any"
                :style {:display "block" :width 110}
                :value period
                :on-change (fn [event]
                             (set-edo-period!
                              (.. event -target -value)))}]]]
     [:button {:type "button"
               :on-click (fn [_] (generate-edo!))}
      "Generate EDO"]
     (when error
       [:p {:style {:color "red"}} error])
     (if result
       [:div
        [:h3 (format "%s-EDO · %sc preview"
                     (get-in result [:meta :edo/divisions])
                     (get-in result [:meta :edo/period-cents]))]
        [:div {:style {:overflow "auto"
                       :max-height 480}}
         [scale-preview/scale-table result]]
        [preview-controls
         {:generator-key :edo
          :scale-data result
          :preview? preview?
          :on-use use-edo-scale!}]]
       [:p {:style {:color "#666"
                    :font-size 12}}
        "Enter the number of equal divisions and the period in cents, then press Generate EDO."])]))

(defn- generated-scale-view
  [result preview? generator-key on-use hint]
  (if result
    [:div
     [:h3 "Preview"]
     [:div {:style {:overflow "auto"
                    :max-height 480}}
      [scale-preview/scale-table result]]
     [preview-controls
      {:generator-key generator-key
       :scale-data result
       :preview? preview?
       :on-use on-use}]]
    [:p {:style {:color "#666"
                 :font-size 12}}
     hint]))

(defn- custom-ratios-generator-content
  []
  (let [{:keys [ratios period result error preview?]} (:custom-ratios @editor-state)]
    [:div
     [:h2 {:style {:margin-top 0}} "Custom (ratios->scale) generator"]
     [:div {:style {:display "flex"
                    :gap 8
                    :flex-wrap "wrap"
                    :align-items "flex-end"
                    :margin "0 0 8px"}}
      [:label [:span "Ratios"]
       [:input {:type "text"
                :placeholder "1, 3, 5/4"
                :style {:display "block" :width 260}
                :value ratios
                :on-change (fn [event]
                             (set-extra-generator-input!
                              :custom-ratios
                              :ratios
                              (.. event -target -value)))}]]
      [:label [:span "Period"]
       [:input {:type "text"
                :placeholder "2"
                :style {:display "block" :width 80}
                :value period
                :on-change (fn [event]
                             (set-extra-generator-input!
                              :custom-ratios
                              :period
                              (.. event -target -value)))}]]]
     [:p {:style {:margin "0 0 8px"
                  :font-size 12
                  :color "#666"}}
      "Ratios may be integers or fractions; separators can be commas or spaces."]
     [:button {:type "button"
               :on-click (fn [_] (generate-custom-ratios!))}
      "Generate Custom"]
     (when error
       [:p {:style {:color "red"}} error])
     [generated-scale-view
      result preview? :custom-ratios use-custom-ratios-scale!
      "Enter ratios and a period, then press Generate Custom."]]))

(defn- tritriadic-generator-content
  []
  (let [{:keys [triad-ratios period result error preview?]} (:tritriadic @editor-state)]
    [:div
     [:h2 {:style {:margin-top 0}} "Tritriadic generator"]
     [:div {:style {:display "flex"
                    :gap 8
                    :flex-wrap "wrap"
                    :align-items "flex-end"
                    :margin "0 0 8px"}}
      [:label [:span "Triad ratios"]
       [:input {:type "text"
                :placeholder "1, 7/6, 3/2"
                :style {:display "block" :width 260}
                :value triad-ratios
                :on-change (fn [event]
                             (set-extra-generator-input!
                              :tritriadic
                              :triad-ratios
                              (.. event -target -value)))}]]
      [:label [:span "Period"]
       [:input {:type "text"
                :placeholder "2"
                :style {:display "block" :width 80}
                :value period
                :on-change (fn [event]
                             (set-extra-generator-input!
                              :tritriadic
                              :period
                              (.. event -target -value)))}]]]
     [:p {:style {:margin "0 0 8px"
                  :font-size 12
                  :color "#666"}}
      "Enter exactly three ratios; integers and fractions are both accepted."]
     [:button {:type "button"
               :on-click (fn [_] (generate-tritriadic!))}
      "Generate Tritriadic"]
     (when error
       [:p {:style {:color "red"}} error])
     [generated-scale-view
      result preview? :tritriadic use-tritriadic-scale!
      "Enter triad ratios and a period, then press Generate Tritriadic."]]))

(defn- cross-set-generator-content
  []
  (let [{:keys [sets period result error preview?]} (:cross-set @editor-state)]
    [:div
     [:h2 {:style {:margin-top 0}} "Cross-set generator"]
     [:label [:span "Period"]
      [:input {:type "text"
               :placeholder "2"
               :style {:display "block" :width 80}
               :value period
               :on-change (fn [event]
                            (set-extra-generator-input!
                             :cross-set
                             :period
                             (.. event -target -value)))}]]
     [:p {:style {:margin "8px 0"
                  :font-size 12
                  :color "#666"}}
      "Each set is a list of ratios; every combination multiplies one ratio from each set."]
     [:div
      (map-indexed
       (fn [index ratio-set]
         [:div {:key index
                :style {:display "flex"
                        :gap 8
                        :align-items "flex-end"
                        :margin "0 0 6px"}}
          [:label [:span (format "Ratio set %d" (inc index))]
           [:input {:type "text"
                    :style {:display "block" :width 260}
                    :value ratio-set
                    :on-change (fn [event]
                                 (set-cross-set-ratio!
                                  index
                                  (.. event -target -value)))}]]
          [:button {:type "button"
                    :disabled (= 1 (count sets))
                    :on-click (fn [_] (remove-cross-set! index))}
           "Remove"]])
       sets)]
     [:button {:type "button"
               :on-click (fn [_] (add-cross-set!))}
      "+ Add ratio set"]
     [:div {:style {:margin-top 8}}
      [:button {:type "button"
                :on-click (fn [_] (generate-cross-set!))}
       "Generate Cross-set"]]
     (when error
       [:p {:style {:color "red"}} error])
     [generated-scale-view
      result preview? :cross-set use-cross-set-scale!
      "Enter one or more ratio sets and a period, then press Generate Cross-set."]]))

(defn- diamond-generator-content
  []
  (let [{:keys [factors period result error preview?]} (:diamond @editor-state)]
    [:div
     [:h2 {:style {:margin-top 0}} "Diamond generator"]
     [:div {:style {:display "flex"
                    :gap 8
                    :flex-wrap "wrap"
                    :align-items "flex-end"
                    :margin "0 0 8px"}}
      [:label [:span "Factors"]
       [:input {:type "text"
                :placeholder "1, 3, 5, 7, 9"
                :style {:display "block" :width 260}
                :value factors
                :on-change (fn [event]
                             (set-extra-generator-input!
                              :diamond
                              :factors
                              (.. event -target -value)))}]]
      [:label [:span "Period"]
       [:input {:type "text"
                :placeholder "2"
                :style {:display "block" :width 80}
                :value period
                :on-change (fn [event]
                             (set-extra-generator-input!
                              :diamond
                              :period
                              (.. event -target -value)))}]]]
     [:p {:style {:margin "0 0 8px"
                  :font-size 12
                  :color "#666"}}
      "Factors may be integers or fractions; separators can be commas or spaces."]
     [:button {:type "button"
               :on-click (fn [_] (generate-diamond!))}
      "Generate Diamond"]
     (when error
       [:p {:style {:color "red"}} error])
     [generated-scale-view
      result preview? :diamond use-diamond-scale!
      "Enter factors and a period, then press Generate Diamond."]]))

(defn- ratio-mos-generator-content
  []
  (let [{:keys [generator period results selected-index error preview?]}
        (:ratio-mos @editor-state)
        selected (ratio-mos-selected @editor-state)]
    [:div
     [:h2 {:style {:margin-top 0}} "Ratio MOS generator"]
     [:div {:style {:display "flex"
                    :gap 8
                    :flex-wrap "wrap"
                    :align-items "flex-end"
                    :margin "0 0 8px"}}
      [:label [:span "Generator ratio"]
       [:input {:type "text"
                :placeholder "3/2"
                :style {:display "block" :width 120}
                :value generator
                :on-change (fn [event]
                             (set-ratio-mos-input!
                              :generator
                              (.. event -target -value)))}]]
      [:label [:span "Period"]
       [:input {:type "text"
                :placeholder "2"
                :style {:display "block" :width 80}
                :value period
                :on-change (fn [event]
                             (set-ratio-mos-input!
                              :period
                              (.. event -target -value)))}]]
      [:button {:type "button"
                :on-click (fn [_] (generate-ratio-mos!))}
       "Generate Ratio MOS"]]
     (when error
       [:p {:style {:color "red"}} error])
     (if (seq results)
       [:div
        [:label [:span "Scale"]
         [:select {:style {:display "block"
                           :width "100%"}
                   :value (if (some? selected-index)
                            (str selected-index)
                            "")
                   :on-change (fn [event]
                                (let [value (.. event -target -value)]
                                  (set-ratio-mos-selection!
                                   (when (seq value)
                                     (js/parseInt value 10)))))}
          (for [[index scale-data] (map-indexed vector results)]
            ^{:key index}
            [:option {:value (str index)}
             (ratio-mos-label scale-data)])]]
        (when selected
          [:div
           [:h3 "Preview"]
           [:div {:style {:overflow "auto"
                          :max-height 480}}
            [scale-preview/scale-table selected]]
           [preview-controls
            {:generator-key :ratio-mos
             :scale-data selected
             :preview? preview?
             :on-use use-ratio-mos-scale!}]])]
       [:p {:style {:color "#666"
                    :font-size 12}}
        "Enter a generator ratio and period, then press Generate Ratio MOS."])]))

(defn- cps-generator-content
  []
  (let [{:keys [factors set-size period result error preview?]} (:cps @editor-state)]
    [:div
     [:h2 {:style {:margin-top 0}} "CPS generator"]
     [cps-inputs/inputs
      {:factors factors
       :set-size set-size
       :period period
       :on-factors-change (fn [value] (set-cps-input! :factors value))
       :on-set-size-change (fn [value] (set-cps-input! :set-size value))
       :on-period-change (fn [value] (set-cps-input! :period value))}]
     [:button {:type "button"
               :on-click (fn [_] (generate-cps!))}
      "Generate CPS"]
     (when error
       [:p {:style {:color "red"}} error])
     (if result
       [:div
        [:h3 "Preview"]
        [:div {:style {:overflow "auto"
                       :max-height 480}}
         [cps-common/scale-table result]]
        [preview-controls
         {:generator-key :cps
          :scale-data result
          :preview? preview?
          :on-use use-cps-scale!}]]
       [:p {:style {:color "#666"
                    :font-size 12}}
        "Enter factors, a set size, and a period, then press Generate CPS."])]))

(defn- generator-modal
  []
  (let [state @editor-state
        generator-type (:generator-type state)]
    (modal/modal
     {:open? (:generator-modal-open? state)
      :close-fn close-generator-modal!
      :max-width "760px"
      :z-index 1100
      :stop-propagation? true
      :children
      (when (:generator-modal-open? state)
        (case generator-type
          :edo [edo-generator-content]
          :ratio-mos [ratio-mos-generator-content]
          :cps [cps-generator-content]
          :custom-ratios [custom-ratios-generator-content]
          :tritriadic [tritriadic-generator-content]
          :cross-set [cross-set-generator-content]
          :diamond [diamond-generator-content]
          [:p "Select a generator type."]))})))

(defn- add-step-option-button
  [{:keys [type label description]}]
  [:button {:type "button"
            :aria-label label
            :on-click (fn [_] (add-step! type))
            :style {:text-align "left"
                    :padding "8px 10px"
                    :border "1px solid #bbb"
                    :background "#fff"
                    :cursor "pointer"
                    :font-family "inherit"}}
   [:div {:style {:font-weight 600}} label]
   [:div {:style {:font-size 12
                  :color "#666"
                  :margin-top 2}}
    description]])

(defn- add-step-modal
  []
  (let [state @editor-state]
    (modal/modal
     {:open? (:add-step-modal-open? state)
      :close-fn close-add-step-modal!
      :max-width "520px"
      :z-index 1200
      :stop-propagation? true
      :children
      (when (:add-step-modal-open? state)
        [:div
         [:h2 {:style {:margin-top 0}} "Add transformation step"]
         [:p {:style {:font-size 13 :color "#555"}}
          "Choose the type of transformation to add."]
         [:div {:style {:display "flex"
                        :flex-direction "column"
                        :gap 6}}
          (for [option add-step-options]
            ^{:key (:type option)}
            [add-step-option-button option])]])})))

(defn- editor-layout
  []
  (let [state @editor-state
        scale-data (:scale-data state)
        steps (:steps state)]
    [:div
     [:div {:style {:display "flex"
                    :gap 16
                    :align-items "flex-start"
                    :padding "64px 16px 16px"
                    :min-height "100vh"
                    :box-sizing "border-box"}}
      [:div {:style {:flex "1"
                     :min-width 610
                     :min-height 600
                     :box-sizing "border-box"
                     :border "1px solid #999"
                     :display "flex"
                     :align-items "center"
                     :justify-content "center"}}
       (if (seq (:scale scale-data))
         [pitch-wheel/pitch-wheel-view {:scale-data scale-data}]
         [:div {:style {:text-align "center"
                        :color "#666"}}
          [:p "No scale loaded."]
          [:button {:type "button"
                    :on-click (fn [_] (open-generator-picker!))}
           "Choose a tuning"]])]
      (when (:scale-panel-open? state)
        [scale-ratios-panel])
      [:div {:style {:width 280
                     :flex-shrink 0
                     :min-height 600
                     :display "flex"
                     :flex-direction "column"}}
       [generator-block]
       [:div
        (for [[index step] (map-indexed vector steps)]
          ^{:key (:id step)}
          [transformation-step step
           (step-input-scale state index)
           (= (:id step) (:open-item state))])]
       [add-step-button]
       [:div {:style {:margin-top "auto"
                      :align-self "flex-end"
                      :padding-top 16}}
        [stairs-button]]]]
     [generator-modal]
     [add-step-modal]
     (when (:meru-favorites-open? state)
       [meru-picker/picker
        {:on-close close-meru-favorites!
         :on-choose use-meru-ring!
         :on-test-note player/play-test-note!}])]))

(def editor-shell
  (r/create-class
   {:component-did-mount
    (fn []
      (sync-scale-to-runtime!))
    :component-will-unmount
    (fn []
      (swap! editor-state
             (fn [state*]
               (-> state*
                   (assoc :generator-modal-open? false
                          :meru-favorites-open? false
                          :add-step-modal-open? false)
                   clear-generator-preview-flags)))
      (reset! meru/selected-horogram nil)
      (swap! meru/filter-data assoc :favorites-only? false)
      (sync-scale-to-runtime!))
    :reagent-render
    (fn []
      [editor-layout])}))

(defn main
  []
  [editor-shell])
