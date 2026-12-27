(ns wilson-tunings.editor.model
  "Pure editor state transitions and tab/session helpers.

  This namespace deliberately has no access to the Reagent atoms or browser
  side effects. The editor core applies these transitions and performs effects."
  (:require
   [clojure.string :as str]
   [erv.edo.core :as edo]
   [erv.mos.core :as mos]
   [erv.utils.conversions :as conv]
   [erv.utils.exact :as exact]
   [erv.utils.ratios :as ratios]
   [erv.utils.scale :as scale-utils]
   [wilson-tunings.cps-inputs :as cps-inputs]
   [wilson-tunings.editor.transform :as transform]
   [wilson-tunings.i18n :refer [tr]]
   [wilson-tunings.intervals :as intervals]
   [wilson-tunings.marwa :as marwa]
   [wilson-tunings.mos-inputs :as mos-inputs]))

(def generator-state-keys
  [:cps :edo :ratio-mos :custom-ratios :tritriadic :cross-set :diamond])

(def initial-tab-ui
  {:open-item :generator
   :generator-modal-open? false
   :meru-favorites-open? false
   :scale-archive-open? false
   :add-step-modal-open? false
   :export-modal-open? false
   :export nil
   :generator-preview nil
   :scale-panel-open? true})

(def ui-tab-keys
  (set (keys initial-tab-ui)))

(defn- strip-ui-keys
  [state]
  (apply dissoc state ui-tab-keys))

(defn- strip-legacy-preview-flags
  [state]
  (reduce (fn [state* generator-key]
            (if (map? (get state* generator-key))
              (update state* generator-key dissoc :preview?)
              state*))
          state
          generator-state-keys))

(def initial-tab-state
  {:name ""
   :description ""
   :generator-type :edo
   :visualizer :pitch-wheel
   :visualizer/source-tuning? false
   :lattice/coords-mode :auto
   :lattice/custom-edges #{}
   :lattice/hide-virtual-node-labels? false
   :edo {:divisions "12"
         :period "1200"
         :result nil
         :error nil}
   :ratio-mos {:generator "3/2"
               :period "2"
               :results []
               :selected-index nil
               :error nil}
   :cps {:factors "1,3,5,7"
         :set-size "2"
         :period 2
         :result nil
         :error nil}
   :custom-ratios {:ratios "1, 3, 5/4"
                   :period "2"
                   :result nil
                   :error nil}
   :tritriadic {:triad-ratios "1, 7/6, 3/2"
                :period "2"
                :result nil
                :error nil}
   :cross-set {:sets ["1, 3, 9"
                      "1, 5, 25"
                      "1, 7, 49"]
               :period "2"
               :result nil
               :error nil}
   :diamond {:factors "1, 3, 5, 7, 9"
             :period "2"
             :result nil
             :error nil}
   :selected nil
   :generator-scale-data nil
   :scale-data nil
   :steps []
   :next-step-id 1})

(defn normalize-tab-state
  [state]
  (let [state (if (map? state) state {})]
    (strip-legacy-preview-flags
     (strip-ui-keys
      (merge initial-tab-state
             state
             {:name (or (:name state) "")
              :description (or (:description state) "")})))))

(defn snapshot-tab-state
  [state]
  (-> (normalize-tab-state state)
      (dissoc :id)))

(defn normalize-scale-data
  [scale-data]
  (let [period (or (get-in scale-data [:meta :period])
                   (get-in scale-data [:meta :edo/period]))]
    (cond-> scale-data
      period (assoc-in [:meta :period] period)
      (nil? (get-in scale-data [:meta :supertuning]))
      (assoc-in [:meta :supertuning] (vec (:scale scale-data)))
      (nil? (get-in scale-data [:meta :supertuning/added-ratios]))
      (assoc-in [:meta :supertuning/added-ratios] []))))

(defn- ratio->number
  [ratio]
  (if (exact/exact? ratio)
    (exact/->native ratio)
    ratio))

(defn parse-whole-number
  [value]
  (let [text (str/trim (str value))]
    (when (re-matches #"\d+" text)
      (js/parseInt text 10))))

(defn- positive-rational-greater-than-one?
  [ratio]
  (and ratio
       (> (ratio->number ratio) 1)))

(defn generate-edo
  [state]
  (let [{:keys [divisions period]} (:edo state)
        divisions* (parse-whole-number divisions)
        period-cents (intervals/parse-cents period)]
    (if (and divisions*
             (>= divisions* 2)
             period-cents
             (> period-cents 0))
      {:result (normalize-scale-data
                (-> (edo/from-pattern (repeat divisions* 1)
                                      (conv/cents->ratio period-cents))
                    (assoc-in [:meta :edo/period-cents] period-cents)))
       :error nil}
      {:result nil
       :error (tr :editor.error.edo-invalid)})))

(defn generate-ratio-mos
  [state]
  (let [{:keys [generator period]} (:ratio-mos state)
        generator* (intervals/parse-ratio generator)
        period* (intervals/parse-ratio period)]
    (if (and (positive-rational-greater-than-one? generator*)
             (positive-rational-greater-than-one? period*))
      (try
        (let [results (vec (mos/gen->scale-data-vec generator* period*))]
          (if (seq results)
            {:results results
             :selected-index 0
             :error nil}
            {:results []
             :selected-index nil
             :error (tr :editor.error.ratio-mos-none)}))
        (catch :default error
          {:results []
           :selected-index nil
           :error (tr :editor.error.ratio-mos-generate {:error (or (.-message error) error)})}))
      {:results []
       :selected-index nil
       :error (tr :editor.error.ratio-mos-invalid)})))

(defn generate-custom-ratios
  [state]
  (let [{:keys [ratios period]} (:custom-ratios state)
        ratios* (intervals/parse-positive-ratio-list ratios)
        period* (intervals/parse-ratio period)]
    (cond
      (nil? ratios*)
      {:result nil
       :error (tr :editor.error.ratios-invalid)}

      (not (positive-rational-greater-than-one? period*))
      {:result nil :error (tr :editor.error.period-invalid)}

      :else
      (try
        (let [scale (vec (ratios/ratios->scale period* ratios*))]
          {:result {:meta {:scale :ratios
                           :period period*
                           :size (count scale)
                           :ratios ratios*}
                    :scale scale}
           :error nil})
        (catch :default error
          {:result nil
           :error (tr :editor.error.custom-generate {:error (or (.-message error) error)})})))))

(defn generate-tritriadic
  [state]
  (let [{:keys [triad-ratios period]} (:tritriadic state)
        triad* (intervals/parse-positive-ratio-list triad-ratios)
        period* (intervals/parse-ratio period)]
    (cond
      (nil? triad*)
      {:result nil
       :error (tr :editor.error.triad-invalid)}

      (not= 3 (count triad*))
      {:result nil :error (tr :editor.error.triad-count)}

      (not (positive-rational-greater-than-one? period*))
      {:result nil :error (tr :editor.error.period-invalid)}

      :else
      (try
        (let [raw (scale-utils/tritriadic period* triad*)
              scale (vec (:scale raw))
              result (-> raw
                         (assoc :scale scale)
                         (update :meta assoc
                                 :period period*
                                 :size (count scale)))]
          {:result result :error nil})
        (catch :default error
          {:result nil
           :error (tr :editor.error.tritriadic-generate {:error (or (.-message error) error)})})))))

(defn generate-cross-set
  [state]
  (let [{:keys [sets period]} (:cross-set state)
        parsed-sets (mapv intervals/parse-positive-ratio-list sets)
        period* (intervals/parse-ratio period)]
    (cond
      (or (empty? parsed-sets) (some nil? parsed-sets))
      {:result nil
       :error (tr :editor.error.cross-set-invalid)}

      (not (positive-rational-greater-than-one? period*))
      {:result nil :error (tr :editor.error.period-invalid)}

      :else
      (try
        (let [raw (apply scale-utils/cross-set period* parsed-sets)
              scale (vec (:scale raw))
              result (assoc raw :scale scale)]
          {:result result :error nil})
        (catch :default error
          {:result nil
           :error (tr :editor.error.cross-set-generate {:error (or (.-message error) error)})})))))

(defn generate-diamond
  [state]
  (let [{:keys [factors period]} (:diamond state)
        factors* (intervals/parse-positive-ratio-list factors)
        period* (intervals/parse-ratio period)]
    (cond
      (nil? factors*)
      {:result nil
       :error (tr :editor.error.factors-invalid)}

      (not (positive-rational-greater-than-one? period*))
      {:result nil :error (tr :editor.error.period-invalid)}

      :else
      (try
        (let [raw (scale-utils/diamond period* factors*)
              scale (vec (:scale raw))
              result (assoc raw :scale scale)]
          {:result result :error nil})
        (catch :default error
          {:result nil
           :error (tr :editor.error.diamond-generate {:error (or (.-message error) error)})})))))

(defn generate-cps
  [state]
  (let [{:keys [factors set-size period]} (:cps state)]
    (if (cps-inputs/valid-inputs? set-size factors period)
      {:result (cps-inputs/generate set-size factors period)
       :error nil}
      {:result nil
       :error (tr :editor.error.cps-invalid)})))

(defn entry-by-name
  [entries name]
  (some (fn [entry]
          (when (= name (:name entry))
            entry))
        entries))

(defn upsert-entry
  [entries entry]
  (let [entries (vec entries)
        index (first (keep-indexed
                      (fn [index existing]
                        (when (= (:name existing) (:name entry))
                          index))
                      entries))]
    (if (some? index)
      (assoc entries index entry)
      (conj entries entry))))

(defn remove-entry
  [entries name]
  (filterv #(not= name (:name %)) entries))

(defn share-name
  [state session kind]
  (case kind
    :scale (str/trim (or (:name state) ""))
    :session (str/trim
              (or (when-not (str/blank? (:session-name session))
                    (:session-name session))
                  (:name state)
                  ""))
    ""))

(defn share-request-started
  [requests kind token]
  (assoc requests kind {:token token :loading? true}))

(defn share-request-succeeded
  [requests kind token url]
  (if (= token (get-in requests [kind :token]))
    (assoc requests kind {:token token :url url})
    requests))

(defn share-request-failed
  [requests kind token message]
  (if (or (nil? token)
          (= token (get-in requests [kind :token])))
    (assoc requests kind {:token token :error message})
    requests))

(defn step-type
  [step]
  (or (:type step) :mos))

(defn step-enabled?
  [step]
  (not (false? (:enabled? step))))

(defn step-scale-dependent?
  [step]
  (case (step-type step)
    :mos true
    :select-degrees true
    :remove-degrees true
    :normalize-scale (not= :custom (:normalize-mode step))
    false))

(defn parse-degree-list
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

(defn valid-generator?
  [generator]
  (and (number? generator)
       (not (js/Number.isNaN generator))
       (js/Number.isFinite generator)
       (pos? (int generator))))

(defn mos-patterns-for
  [period generator]
  (when (and (number? period)
             (not (js/Number.isNaN period))
             (pos? (int period))
             (valid-generator? generator))
    (mapv vec (mos-inputs/generate (int period) (int generator)))))

(defn step-parent-pattern
  [step]
  (when-let [index (:pattern-index step)]
    (when (< index (count (:patterns step)))
      (nth (:patterns step) index))))

(defn submos-options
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

(defn marwa-sequence-options
  [parent-pattern]
  (when (seq parent-pattern)
    (vec (marwa/best-generator-sequences (vec parent-pattern)))))

(defn marwa-permutation-options
  [parent-pattern sequence-data remove-unisons?]
  (when (and parent-pattern sequence-data)
    (vec (:options (marwa/permutation-options
                    (vec parent-pattern)
                    sequence-data
                    remove-unisons?)))))

(defn normalize-submos-type
  [options selected-type]
  (let [types (set (map :type options))]
    (cond
      (contains? types selected-type) selected-type
      (contains? types :secondary) :secondary
      (contains? types :traverse) :traverse
      :else :secondary)))

(defn compute-workflow-data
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

(defn step-submos-of-type
  [step]
  (filter #(= (:submos-type step) (:type %)) (:submos step)))

(defn step-selected-submos
  [step]
  (when-let [index (:submos-index step)]
    (let [options (vec (step-submos-of-type step))]
      (when (and (<= 0 index) (< index (count options)))
        (nth options index)))))

(defn selected-marwa-sequence
  [step]
  (when-let [index (:marwa-sequence-index step)]
    (when (< index (count (:marwa-sequences step)))
      (nth (:marwa-sequences step) index))))

(defn refresh-marwa-permutations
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

(defn update-step-by-id
  [state id f]
  (update state :steps
          (fn [steps]
            (mapv (fn [step]
                    (if (= id (:id step)) (f step) step))
                  steps))))

(defn step-selected-marwa-permutation
  [step]
  (when-let [index (:marwa-permutation-index step)]
    (when (< index (count (:marwa-permutations step)))
      (nth (:marwa-permutations step) index))))

(defn step-pattern
  [step]
  (case (:workflow step)
    :submos
    (some-> (step-selected-submos step) :mos vec)

    :marwa
    (some-> (step-selected-marwa-permutation step) :scale vec)

    (step-parent-pattern step)))

(defn step-effective-pattern
  [step]
  (when-let [pattern (step-pattern step)]
    (transform/rotate-pattern pattern (:degrees-rotation step))))

(defn step-degrees
  [step]
  (when-let [pattern (step-pattern step)]
    (transform/mos-degrees pattern (:degrees-rotation step))))

(defn step-applied-and-current?
  [step]
  (let [result (:result step)
        type (step-type step)]
    (and (step-enabled? step)
         (some? result)
         (= type (or (:type result) :mos))
         (case type
           :mos
           (and (= (:generator result) (:generator step))
                (= (:mos-pattern result) (step-pattern step))
                (= (:rotation result) (:rotation step))
                (= (:degrees-rotation result)
                   (:degrees-rotation step)))

           :add-notes
           (= (:notes result) (:notes step))

           :select-degrees
           (= (:degrees result) (:degrees step))

           :remove-degrees
           (= (:degrees result) (:degrees step))

           :invert-scale
           true

           :normalize-scale
           (and (= (:normalize-mode result) (:normalize-mode step))
                (= (:normalize-degree result) (:normalize-degree step))
                (= (:normalize-custom result) (:normalize-custom step)))

           false))))

(defn step-index
  [steps id]
  (first (keep-indexed
          (fn [index step]
            (when (= id (:id step)) index))
          steps)))

(defn- chain-inputs
  [steps initial-scale]
  (loop [remaining (seq steps)
         current initial-scale
         blocked? false
         inputs []]
    (if-let [step (first remaining)]
      (let [input (when-not blocked? current)
            [next-current next-blocked?]
            (cond
              (not (step-enabled? step)) [current blocked?]
              blocked? [current true]
              (some? (:result step)) [(get-in step [:result :scale-data]) false]
              :else [current true])]
        (recur (next remaining)
               next-current
               next-blocked?
               (conj inputs input)))
      {:inputs inputs
       :scale-data current})))

(defn step-input-scale
  [state index]
  (when (some? index)
    (nth (:inputs (chain-inputs (:steps state)
                                (:generator-scale-data state)))
         index
         nil)))

(defn step-input-period
  [state index]
  (some-> (step-input-scale state index) :scale count))

(defn add-step-enabled?
  [state]
  (if-let [last-enabled (last (filter step-enabled? (:steps state)))]
    (step-applied-and-current? last-enabled)
    (some? (:generator-scale-data state))))

(defn new-step
  [type id]
  (assoc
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
     :degrees-rotation 0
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

    :invert-scale
    {:id id
     :type :invert-scale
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
     :error nil})
   :enabled? true))

(defn add-step
  [state type]
  (if (add-step-enabled? state)
    (let [id (:next-step-id state)]
      (-> state
          (update :steps conj (new-step type id))
          (assoc :next-step-id (inc id))))
    state))

(defn set-step-generator
  [state id generator]
  (let [steps (:steps state)
        index (step-index steps id)
        period (step-input-period state index)
        patterns (or (when (some? period)
                       (mos-patterns-for period generator))
                     [])]
    (update-step-by-id
     state
     id
     (fn [step]
       (compute-workflow-data
        (assoc step
               :generator generator
               :patterns patterns
               :pattern-index nil
               :error nil))))))

(defn normalize-reference
  [step input-scale]
  (case (:normalize-mode step)
    :custom (intervals/parse-interval (:normalize-custom step))
    (let [index (:normalize-degree step)
          notes (:scale input-scale)]
      (when (and (some? index)
                 (<= 0 index)
                 (< index (count notes)))
        (:bounded-ratio (nth notes index))))))

(defn step-transform
  [step input-scale]
  (case (step-type step)
    :mos
    (if-let [pattern (step-pattern step)]
      (let [result (transform/apply-mos input-scale
                                         {:pattern pattern
                                          :rotation (:rotation step)
                                          :degrees-rotation
                                          (:degrees-rotation step)})]
        {:result (assoc result
                        :type :mos
                        :generator (:generator step)
                        :mos-pattern pattern
                        :rotation (:rotation step)
                        :degrees-rotation (:degrees-rotation step))})
      {:error (tr :editor.error.select-pattern)})

    :add-notes
    (if-let [notes* (intervals/parse-interval-list (:notes step))]
      (let [result (transform/add-notes input-scale notes*)]
        {:result {:type :add-notes
                  :notes (:notes step)
                  :ratios notes*
                  :scale-data (:scale-data result)}})
      {:error (tr :editor.error.add-notes-invalid)})

    :select-degrees
    (let [degrees* (parse-degree-list (:degrees step))
          scale-size (count (:scale input-scale))]
      (cond
        (nil? degrees*)
        {:error (tr :editor.error.degrees-invalid)}

        (some #(>= % scale-size) degrees*)
        {:error (tr :editor.error.degree-out-of-range {:size scale-size})}

        :else
        (let [result (transform/select-degrees input-scale degrees*)
              scale-data (:scale-data result)]
          (if (seq (:scale scale-data))
            {:result {:type :select-degrees
                      :degrees (:degrees step)
                      :degree-indices degrees*
                      :scale-data scale-data}}
            {:error (tr :editor.error.select-degrees-empty)}))))

    :remove-degrees
    (let [degrees* (parse-degree-list (:degrees step))
          scale-size (count (:scale input-scale))]
      (cond
        (nil? degrees*)
        {:error (tr :editor.error.degrees-invalid)}

        (some #(>= % scale-size) degrees*)
        {:error (tr :editor.error.degree-out-of-range {:size scale-size})}

        :else
        (let [result (transform/remove-degrees input-scale degrees*)
              scale-data (:scale-data result)]
          (if (seq (:scale scale-data))
            {:result {:type :remove-degrees
                      :degrees (:degrees step)
                      :degree-indices degrees*
                      :scale-data scale-data}}
            {:error (tr :editor.error.remove-degrees-empty)}))))

    :invert-scale
    (let [result (transform/invert-scale input-scale)]
      {:result {:type :invert-scale
                :scale-data (:scale-data result)}})

    :normalize-scale
    (if-let [reference (normalize-reference step input-scale)]
      (let [result (transform/normalize-scale input-scale reference)]
        {:result {:type :normalize-scale
                  :normalize-mode (:normalize-mode step)
                  :normalize-degree (:normalize-degree step)
                  :normalize-custom (:normalize-custom step)
                  :normalize-ratio reference
                  :scale-data (:scale-data result)}})
      {:error (tr :editor.error.normalize-invalid)})

    {:error (tr :editor.error.unknown-transform)}))

(defn normalize-reference-from-result
  [result input-scale]
  (if (= :custom (:normalize-mode result))
    (:normalize-ratio result)
    (let [index (:normalize-degree result)
          notes (:scale input-scale)]
      (when (and (some? index)
                 (<= 0 index)
                 (< index (count notes)))
        (:bounded-ratio (nth notes index))))))

(defn reapply-result
  [step input-scale]
  (let [result (:result step)
        type (step-type step)]
    (case type
      :mos
      (let [transformed (transform/apply-mos
                         input-scale
                         {:pattern (:mos-pattern result)
                          :rotation (:rotation result)
                          :degrees-rotation (:degrees-rotation result)})]
        (assoc step :result
               (assoc result
                      :mos-degrees (:degrees transformed)
                      :scale-data (:scale-data transformed))))

      :add-notes
      (assoc-in step [:result :scale-data]
                (:scale-data (transform/add-notes input-scale (:ratios result))))

      :select-degrees
      (assoc-in step [:result :scale-data]
                (:scale-data (transform/select-degrees input-scale
                                                       (:degree-indices result))))

      :remove-degrees
      (assoc-in step [:result :scale-data]
                (:scale-data (transform/remove-degrees input-scale
                                                        (:degree-indices result))))

      :invert-scale
      (assoc-in step [:result :scale-data]
                (:scale-data (transform/invert-scale input-scale)))

      :normalize-scale
      (let [reference (normalize-reference-from-result result input-scale)
            transformed (transform/normalize-scale input-scale reference)]
        (assoc step :result
               (assoc result
                      :normalize-ratio reference
                      :scale-data (:scale-data transformed))))

      step)))

(defn recompute-applied-chain
  [steps input-scale-data]
  (loop [remaining (seq steps)
         updated []
         current input-scale-data]
    (if-let [step (first remaining)]
      (cond
        (not (step-enabled? step))
        (recur (next remaining)
               (conj updated (assoc step :result nil))
               current)

        (some? (:result step))
        (let [reapplied (reapply-result step current)]
          (recur (next remaining)
                 (conj updated reapplied)
                 (get-in reapplied [:result :scale-data])))

        :else
        {:steps (into updated remaining)
         :scale-data current})
      {:steps updated
       :scale-data current})))

(defn chain-current-scale-data
  [steps fallback]
  (:scale-data (chain-inputs steps fallback)))

(defn apply-step-plan
  ([state id]
   (apply-step-plan state id false))
  ([state id confirmed?]
   (let [steps (:steps state)
         index (step-index steps id)
         step (when (some? index) (nth steps index))
         input-scale-data (when (some? index) (step-input-scale state index))
         transformed (when (and step
                                input-scale-data
                                (seq (:scale input-scale-data)))
                       (try
                         (step-transform step input-scale-data)
                         (catch :default error
                           {:error (tr :editor.error.transformation-failed-detail {:error (or (.-message error) error)})})))
         error (cond
                 (nil? step) (tr :editor.error.transformation-not-found)
                 (not (step-enabled? step))
                 (tr :editor.error.step-disabled)
                 (nil? input-scale-data) (tr :editor.error.previous-no-scale)
                 (not (seq (:scale input-scale-data))) (tr :editor.error.previous-no-notes)
                 (:error transformed) (:error transformed)
                 (nil? (:result transformed)) (tr :editor.error.transformation-failed)
                 :else nil)]
     (if error
       {:error error
        :step-exists? (some? step)}
       (let [result (:result transformed)
             result-scale-data (:scale-data result)
             old-count (some-> (get-in step [:result :scale-data]) :scale count)
             new-count (count (:scale result-scale-data))
             size-changed? (not= old-count new-count)
             downstream (subvec steps (inc index))
             message (when (and (seq downstream) size-changed?)
                       (tr (if (= 1 (count downstream))
                             :editor.confirm.apply-step.one
                             :editor.confirm.apply-step.many)
                           {:count (count downstream)}))]
         (if (and message (not confirmed?))
           {:needs-confirm? true
            :message message}
           (let [result-step (assoc step :result result :error nil)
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
             {:needs-confirm? false
              :next-state (assoc state
                                 :steps new-steps
                                 :scale-data new-scale)
              :sync-runtime? true
              :runtime-scale-data new-scale})))))))

(defn- scale-content
  [scale-data]
  (when scale-data
    (mapv (comp ratio->number :bounded-ratio) (:scale scale-data))))

(defn- toggle-downstream-steps
  [steps old-inputs start-index current updated]
  (loop [index start-index
         current current
         updated updated]
    (if (>= index (count steps))
      {:steps updated
       :scale-data current}
      (let [old-step (nth steps index)
            old-input (nth old-inputs index nil)]
        (cond
          (not (step-enabled? old-step))
          (recur (inc index)
                 current
                 (if (some? (:result old-step))
                   (assoc updated index (assoc old-step :result nil))
                   updated))

          (nil? (:result old-step))
          {:steps (into updated (subvec steps index))
           :scale-data current}

          :else
          (let [input-changed? (not= (scale-content old-input)
                                     (scale-content current))
                broken? (and input-changed?
                             (step-scale-dependent? old-step))]
            (if broken?
              (recur (inc index)
                     current
                     (assoc updated index
                            (assoc old-step
                                   :enabled? false
                                   :result nil
                                   :error nil)))
              (let [reapplied (try
                                (reapply-result old-step current)
                                (catch :default _ nil))]
                (if reapplied
                  (recur (inc index)
                         (get-in reapplied [:result :scale-data])
                         (assoc updated index reapplied))
                  (recur (inc index)
                         current
                         (assoc updated index
                                (assoc old-step
                                       :enabled? false
                                       :result nil
                                       :error nil))))))))))))

(defn toggle-step-plan
  [state id]
  (let [steps (vec (:steps state))
        index (step-index steps id)
        step (when (some? index) (nth steps index))
        old-inputs (:inputs (chain-inputs steps (:generator-scale-data state)))
        input (when (some? index) (nth old-inputs index nil))]
    (if (nil? step)
      {:error (tr :editor.error.transformation-not-found)
       :step-exists? false}
      (let [enabling? (not (step-enabled? step))
            transformed (when enabling?
                          (when (and input (seq (:scale input)))
                            (try
                              (step-transform step input)
                              (catch :default error
                                {:error
                                 (tr :editor.error.transformation-failed-detail
                                     {:error (or (.-message error) error)})}))))
            error (when enabling?
                    (cond
                      (nil? input) (tr :editor.error.previous-no-scale)
                      (not (seq (:scale input)))
                      (tr :editor.error.previous-no-notes)
                      (:error transformed) (:error transformed)
                      (nil? (:result transformed))
                      (tr :editor.error.transformation-failed)))]
        (if error
          {:error error
           :step-exists? true}
          (let [target-step (if enabling?
                              (assoc step
                                     :enabled? true
                                     :result (:result transformed)
                                     :error nil)
                              (assoc step
                                     :enabled? false
                                     :result nil
                                     :error nil))
                updated (assoc steps index target-step)
                current (if enabling?
                          (get-in target-step [:result :scale-data])
                          input)
                downstream (toggle-downstream-steps
                            steps old-inputs (inc index) current updated)]
            {:next-state (assoc state
                                :steps (:steps downstream)
                                :scale-data (:scale-data downstream))
             :sync-runtime? true
             :runtime-scale-data (:scale-data downstream)}))))))

(defn remove-step-plan
  ([state id open-item]
   (remove-step-plan state id open-item false))
  ([state id open-item confirmed?]
   (let [steps (:steps state)
         index (step-index steps id)]
     (when (some? index)
       (let [downstream-count (- (count steps) (inc index))
             message (when (pos? downstream-count)
                       (tr (if (= 1 downstream-count)
                             :editor.confirm.remove-step.one
                             :editor.confirm.remove-step.many)
                           {:count downstream-count}))]
         (if (and message (not confirmed?))
           {:needs-confirm? true
            :message message}
           (let [remaining (subvec steps 0 index)
                 removed-ids (into #{id}
                                   (map :id (subvec steps (inc index))))
                 scale-data (chain-current-scale-data
                             remaining
                             (:generator-scale-data state))
                 new-open-item (if (contains? removed-ids open-item)
                                 (if (seq remaining)
                                   (:id (peek remaining))
                                   :generator)
                                 open-item)]
             {:needs-confirm? false
              :next-state (assoc state
                                 :steps remaining
                                 :scale-data scale-data)
              :open-item new-open-item
              :sync-runtime? (boolean (seq (:scale scale-data)))
              :runtime-scale-data scale-data})))))))

(defn generator-application
  [state scale-data selected]
  (let [scale-data (normalize-scale-data scale-data)
        steps (:steps state)
        old-scale-data (:generator-scale-data state)
        old-size (count (:scale old-scale-data))
        new-size (count (:scale scale-data))
        size-changed? (not= old-size new-size)
        generator-changed? (not= scale-data old-scale-data)
        clear-steps? (boolean (and (seq steps) size-changed?))
        recompute-steps? (boolean (and (seq steps)
                                       (not size-changed?)
                                       generator-changed?))
        recomputed (when recompute-steps?
                     (recompute-applied-chain steps scale-data))
        sync-runtime? (or (empty? steps) clear-steps? recompute-steps?)
        runtime-scale-data (when sync-runtime?
                             (if recompute-steps?
                               (:scale-data recomputed)
                               scale-data))
        next-state (cond-> (-> state
                               (assoc :selected selected
                                      :generator-scale-data scale-data
                                      :generator-type (:type selected)))
                     (or (empty? steps) clear-steps?)
                     (assoc :scale-data scale-data)
                     clear-steps?
                     (assoc :steps [])
                     recompute-steps?
                     (assoc :steps (:steps recomputed)
                            :scale-data (:scale-data recomputed)))]
    {:next-state next-state
     :clear-steps? clear-steps?
     :sync-runtime? sync-runtime?
     :runtime-scale-data runtime-scale-data}))

(defn generator-application-plan
  ([state scale-data selected]
   (generator-application-plan state scale-data selected false))
  ([state scale-data selected confirmed?]
   (let [{:keys [clear-steps?] :as application}
         (generator-application state scale-data selected)
         step-count (count (:steps state))]
     (if (and clear-steps? (not confirmed?))
       {:needs-confirm? true
        :message (tr (if (= 1 step-count)
                       :editor.confirm.generator.one
                       :editor.confirm.generator.many)
                     {:count step-count})}
       (assoc application :needs-confirm? false)))))
