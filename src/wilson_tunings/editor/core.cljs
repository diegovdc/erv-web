(ns wilson-tunings.editor.core
  (:require
   [clojure.string :as str]
   [erv.edo.core :as edo]
   [erv.utils.exact :as exact]
   [reagent.core :as r]
   [wilson-tunings.cps-inputs :as cps-inputs]
   [wilson-tunings.cps.common :as cps-common]
   [wilson-tunings.editor.transform :as transform]
   [wilson-tunings.meru-catalog.core :as meru]
   [wilson-tunings.meru-picker :as meru-picker]
   [wilson-tunings.modal :as modal]
   [wilson-tunings.mos-inputs :as mos-inputs]
   [wilson-tunings.player :as player]
   [wilson-tunings.runtime :as runtime]
   [wilson-tunings.utils :refer [format]]
   [wilson-tunings.visualizers.pitch-wheel :as pitch-wheel]))

(defonce editor-state
  (r/atom
   {:generator-type :mos
    :open-item :generator
    :generator-modal-open? false
    :meru-favorites-open? false
    :scale-panel-open? true
    :mos {:period 12
          :generator 5
          :result nil}
    :cps {:factors "1,3,5,7"
          :set-size "2"
          :period 2
          :result nil
          :error nil
          :preview? false}
    :selected nil
    :generator-scale-data nil
    :scale-data nil
    :steps []
    :next-step-id 1}))

(defn- normalize-scale-data
  [scale-data]
  (let [period (or (get-in scale-data [:meta :period])
                   (get-in scale-data [:meta :edo/period]))]
    (cond-> scale-data
      period (assoc-in [:meta :period] period))))

(defn- pattern->scale-data
  [pattern]
  (normalize-scale-data (edo/from-pattern (vec pattern))))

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

(defn- generate-mos!
  []
  (let [{:keys [period generator]} (:mos @editor-state)]
    (if (and (number? period)
             (number? generator)
             (not (js/Number.isNaN period))
             (not (js/Number.isNaN generator))
             (pos? (int period))
             (pos? (int generator)))
      (let [period* (int period)
            generator* (int generator)
            patterns (vec (mos-inputs/generate period* generator*))]
        (swap! editor-state update :mos assoc
               :result {:period period*
                        :generator generator*
                        :patterns patterns}
               :error nil))
      (swap! editor-state assoc-in [:mos :error]
             "Period and generator must be positive numbers."))))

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

(defn- step-pattern
  [step]
  (when-let [index (:pattern-index step)]
    (nth (:patterns step) index)))

(defn- step-degrees
  [step]
  (when-let [pattern (step-pattern step)]
    (transform/intervals->degrees pattern)))

(defn- step-summary
  [step]
  (if-let [pattern (step-pattern step)]
    (str "MOS [" (str/join ", " pattern) "] → degrees ["
         (str/join ", " (step-degrees step)) "]")
    "No MOS pattern selected."))

(defn- step-applied-and-current?
  [step]
  (let [result (:result step)]
    (and (some? result)
         (= (:generator result) (:generator step))
         (= (:mos-pattern result) (step-pattern step))
         (= (:rotation result) (:rotation step)))))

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

(defn- add-mos-step!
  []
  (let [state @editor-state]
    (when (add-step-enabled? state)
      (let [id (:next-step-id state)]
        (swap! editor-state
               (fn [state*]
                 (-> state*
                     (update :steps conj
                             {:id id
                              :type :mos
                              :generator nil
                              :patterns []
                              :pattern-index nil
                              :rotation 0
                              :result nil
                              :error nil})
                     (assoc :next-step-id (inc id)
                            :open-item id))))))))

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
                                 (assoc step
                                        :generator generator
                                        :patterns patterns
                                        :pattern-index nil
                                        :error nil)
                                 step))
                             steps*)))))))

(defn- set-step-pattern!
  [id pattern-index]
  (update-step! id
                (fn [step]
                  (assoc step :pattern-index pattern-index :error nil))))

(defn- set-step-rotation!
  [id rotation]
  (update-step! id
                (fn [step]
                  (assoc step :rotation rotation :error nil))))

(defn- recompute-applied-chain
  [steps input-scale-data]
  (let [[applied remaining] (split-with :result steps)
        [recomputed final-scale]
        (reduce
         (fn [[updated-steps current-scale] step]
           (let [result (:result step)
                 {:keys [degrees scale-data]}
                 (transform/apply-mos
                  current-scale
                  {:pattern (:mos-pattern result)
                   :rotation (:rotation result)})]
             [(conj updated-steps
                    (assoc step :result
                           (assoc result
                                  :mos-degrees degrees
                                  :scale-data scale-data)))
              scale-data]))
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
                 (cond-> (assoc state*
                                :selected selected
                                :generator-scale-data scale-data
                                :generator-type (:type selected)
                                :generator-modal-open? false
                                :meru-favorites-open? false)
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

(defn- use-mos-step!
  [result pattern]
  (let [pattern (vec pattern)]
    (apply-generator-scale!
     (pattern->scale-data pattern)
     {:type :mos
      :period (:period result)
      :generator (:generator result)
      :pattern pattern
      :summary (format "MOS %s/%s · %d notes · [%s]"
                       (:period result)
                       (:generator result)
                       (count pattern)
                       (str/join ", " pattern))})))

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

(defn- stop-cps-preview!
  []
  (when (get-in @editor-state [:cps :preview?])
    (swap! editor-state assoc-in [:cps :preview?] false)
    (sync-scale-to-runtime!)))

(defn- preview-cps!
  [result]
  (swap! editor-state assoc-in [:cps :preview?] true)
  (runtime/set-scale!
   {:context [result]
    :active-scale 0}))

(defn- generate-cps!
  []
  (let [{:keys [factors set-size period]} (:cps @editor-state)]
    (stop-cps-preview!)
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
  (stop-cps-preview!)
  (swap! editor-state
         (fn [state*]
           (-> state*
               (assoc-in [:cps key] value)
               (assoc-in [:cps :result] nil)
               (assoc-in [:cps :error] nil)
               (assoc-in [:cps :preview?] false)))))

(defn- close-generator-modal!
  []
  (stop-cps-preview!)
  (swap! editor-state assoc :generator-modal-open? false))

(defn- apply-step!
  [id]
  (let [state @editor-state
        steps (:steps state)
        index (step-index steps id)
        step (when (some? index) (nth steps index))
        input-scale-data (when (some? index) (step-input-scale state index))
        pattern (when step (step-pattern step))
        error (cond
                (nil? step) "Transformation step not found."
                (nil? input-scale-data) "The previous step has no scale."
                (not (seq (:scale input-scale-data))) "The previous step has no notes."
                (nil? pattern) "Select a MOS pattern."
                :else nil)]
    (if error
      (when step
        (update-step! id
                      (fn [step*]
                        (assoc step* :error error))))
      (try
        (let [result (transform/apply-mos
                      input-scale-data
                      {:pattern pattern
                       :rotation (:rotation step)})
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
                                     :result {:generator (:generator step)
                                              :mos-pattern pattern
                                              :rotation (:rotation step)
                                              :mos-degrees (:degrees result)
                                              :scale-data result-scale-data}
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
                :active-scale 0}))))
        (catch :default e
          (update-step! id
                        (fn [step*]
                          (assoc step* :error
                                 (str "Transformation failed: " e)))))))))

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

(defn- pattern-bars
  [pattern total]
  (let [unit (max 1 (Math/round (/ 260 (max 1 total))))]
    [:span {:style {:display "inline-block"
                    :white-space "nowrap"}}
     (map-indexed
      (fn [i interval]
        [:span {:key i
                :style {:display "inline-block"
                        :width (* unit interval)
                        :border-bottom "1px solid black"}}
         [:span {:style {:border-left "1px solid black"
                         :padding-left 3}}
          interval]])
      pattern)]))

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
          [:div (format "%d: %.6f"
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
          [:option {:value "mos"} "MOS"]
          [:option {:value "cps"} "CPS"]
          [:option {:value "meru"} "Meru"]]
         [:button {:type "button"
                   :on-click (fn [_] (open-generator-picker!))}
          (case (:generator-type state)
            :cps "Open CPS generator"
            :meru "Open Meru favorites"
            "Open MOS generator")]]])]))

(defn- step-header-summary
  [step]
  (str (step-summary step)
       (when (and (:result step)
                  (not (step-applied-and-current? step)))
         " · pending changes")))

(defn- pattern-label
  [index pattern]
  (str index " · [" (str/join ", " pattern) "] · " (count pattern) " notes"))

(defn- transformation-step
  [step input-scale open?]
  (let [id (:id step)
        period (some-> input-scale :scale count)
        patterns (:patterns step)
        pattern-index (:pattern-index step)]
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
        [:div {:style {:font-weight 600}} "MOS transformation"]
        [:div {:style {:font-size 12
                       :color "#555"
                       :margin-top 4}}
         (step-header-summary step)]]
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
         [:label "Transformation type"]
         [:select {:value (name (:type step))
                   :on-change (fn [event]
                                (update-step!
                                 id
                                 (fn [step*]
                                   (assoc step*
                                          :type (keyword
                                                 (.. event -target -value))))))}
          [:option {:value "mos"} "MOS"]]
         [:button {:type "button"
                   :on-click (fn [_] (apply-step! id))}
          "Transform"]]
        [:div {:class "wt__mos-form"}
         [mos-inputs/inputs
          {:period period
           :generator (:generator step)
           :on-generator-change (fn [value]
                                  (set-step-generator! id value))
           :period-read-only? true
           :period-help " (scale size from the previous step)"
           :nil-on-empty-generator? true}]]
        [:label [:span "MOS pattern"]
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
                                    rotation))))}]]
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
         [:div (step-summary step)]]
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
              :on-click (fn [_] (add-mos-step!))
              :title (cond
                       enabled? "Add a MOS transformation step"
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

(defn- mos-generator-content
  []
  (let [{:keys [period generator result error]} (:mos @editor-state)]
    [:div
     [:h2 {:style {:margin-top 0}} "MOS generator"]
     [:div {:class "wt__mos-form"}
      [mos-inputs/inputs
       {:period period
        :generator generator
        :on-period-change (fn [value]
                            (swap! editor-state
                                   (fn [state*]
                                     (-> state*
                                         (assoc-in [:mos :period] value)
                                         (assoc-in [:mos :error] nil)))))
        :on-generator-change (fn [value]
                               (swap! editor-state
                                      (fn [state*]
                                        (-> state*
                                            (assoc-in [:mos :generator] value)
                                            (assoc-in [:mos :error] nil)))))}]]
     [:button {:type "button"
               :on-click (fn [_] (generate-mos!))}
      "Generate"]
     (when error
       [:p {:style {:color "red"}} error])
     (if result
       [:div
        [:h3 (str "Step patterns for period " (:period result)
                  ", generator " (:generator result))]
        [:div
         (for [pattern (:patterns result)]
           (let [pattern (vec pattern)]
             ^{:key (pr-str pattern)}
             [:div {:style {:display "flex"
                            :align-items "center"
                            :gap 12
                            :padding "8px 0"
                            :border-top "1px solid #eee"}}
              [:span {:style {:width 70
                              :flex-shrink 0
                              :font-size 12}}
               (str (count pattern) " notes")]
              [:div {:style {:flex 1}}
               [pattern-bars pattern (:period result)]]
              [:button {:type "button"
                        :on-click (fn [_]
                                    (use-mos-step! result pattern))}
               "Use step"]]))]]
       [:p {:style {:color "#666"
                    :font-size 12}}
        "Enter a period and generator, then press Generate."])]))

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
        [:div {:style {:display "flex"
                       :gap 8
                       :flex-wrap "wrap"
                       :align-items "center"
                       :margin "8px 0"}}
         [:button {:type "button"
                   :on-click (fn [_] (preview-cps! result))}
          "Preview scale"]
         [:button {:type "button"
                   :disabled (not preview?)
                   :on-click (fn [_] (player/play-test-note!))}
          "Test note"]
         [:button {:type "button"
                   :on-click (fn [_] (use-cps-scale! result))}
          "Use this scale"]]
        [:p {:style {:margin "0 0 8px"
                     :font-size 12
                     :color "#666"}}
         (if preview?
           "Preview loaded into MIDI. Press Test note to listen, or play your MIDI controller."
           "To listen, press Preview scale, then Test note or play your MIDI controller.")]]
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
        (if (= :cps generator-type)
          [cps-generator-content]
          [mos-generator-content]))})))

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
                          :meru-favorites-open? false)
                   (assoc-in [:cps :preview?] false))))
      (reset! meru/selected-horogram nil)
      (swap! meru/filter-data assoc :favorites-only? false)
      (sync-scale-to-runtime!))
    :reagent-render
    (fn []
      [editor-layout])}))

(defn main
  []
  [editor-shell])
