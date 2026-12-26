(ns wilson-tunings.editor.generators
  "Reusable generator views. State and mutation remain in the editor core."
  (:require
   [erv.utils.conversions :as conv]
   [wilson-tunings.cps-inputs :as cps-inputs]
   [wilson-tunings.cps.common :as cps-common]
   [wilson-tunings.scale-preview :as scale-preview]
   [wilson-tunings.i18n :refer [tr]]
   [wilson-tunings.utils :refer [format]]))

(defn- ls-pattern-text
  [meta*]
  (let [pattern (:mos/pattern meta*)
        pattern-name (:mos/pattern.name meta*)]
    (if (string? pattern)
      (format "%dL%ds"
              (count (filter #(= \L %) pattern))
              (count (filter #(= \s %) pattern)))
      (or pattern-name ""))))

(defn ratio-mos-label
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
  (let [{:keys [results selected-index]} state]
    (when (and (some? selected-index)
               (<= 0 selected-index)
               (< selected-index (count results)))
      (nth results selected-index))))

(defn- preview-controls
  [{:keys [scale-data preview? on-preview on-test-note on-use]}]
  [:div
   [:div {:style {:display "flex"
                  :gap 8
                  :flex-wrap "wrap"
                  :align-items "center"
                  :margin "8px 0"}}
    [:button {:type "button"
              :on-click (fn [_] (on-preview scale-data)) :class "ui-button"}
     (tr :editor.generator.preview-scale)]
    [:button {:type "button"
              :disabled (not preview?)
              :on-click (fn [_] (on-test-note)) :class "ui-button"}
     (tr :editor.generator.test-note)]
    [:button {:type "button"
              :on-click (fn [_] (on-use scale-data)) :class "ui-button"}
     (tr :editor.generator.use-scale)]]
   [:p {:style {:margin "0 0 8px"
                :font-size "var(--text-xs)"
                :color "var(--color-ink-muted)"}}
    (if preview?
      (tr :editor.generator.preview-loaded
          {:test-note (tr :editor.generator.test-note)})
      (tr :editor.generator.preview-idle
          {:preview-scale (tr :editor.generator.preview-scale)
           :test-note (tr :editor.generator.test-note)}))]])

(defn edo-generator-content
  [{:keys [state on-divisions-change on-period-change on-generate
           on-preview on-test-note on-use]}]
  (let [{:keys [divisions period result error preview?]} state]
    [:div
     [:h2 {:style {:margin-top 0}} (tr :editor.generator.heading.edo)]
     [:div {:style {:display "flex"
                    :gap 8
                    :flex-wrap "wrap"
                    :align-items "flex-end"
                    :margin "0 0 8px"}}
      [:label [:span (tr :editor.generator.divisions)]
       [:input {:type "number"
                :min 2
                :step 1
                :style {:display "block" :width 90}
                :value divisions
                :on-change (fn [event]
                             (on-divisions-change
                              (.. event -target -value))) :class "ui-input w-auto"}]]
      [:label [:span (tr :editor.generator.period-cents)]
       [:input {:type "number"
                :step "any"
                :style {:display "block" :width 110}
                :value period
                :on-change (fn [event]
                             (on-period-change
                              (.. event -target -value))) :class "ui-input w-auto"}]]]
     [:button {:type "button"
               :on-click (fn [_] (on-generate)) :class "ui-button"}
      (tr :editor.generator.generate-edo)]
     (when error
       [:p {:style {:color "var(--color-danger)"}} error])
     (if result
       [:div
        [:h3 (tr :editor.generator.edo-preview
                     {:divisions (get-in result [:meta :edo/divisions])
                      :period (get-in result [:meta :edo/period-cents])})]
        [:div {:style {:overflow "auto"
                       :max-height 480}}
         [scale-preview/scale-table result]]
        [preview-controls
         {:scale-data result
          :preview? preview?
          :on-preview on-preview
          :on-test-note on-test-note
          :on-use on-use}]]
       [:p {:style {:color "var(--color-ink-muted)"
                    :font-size "var(--text-xs)"}}
        (tr :editor.generator.edo-hint)])]))

(defn- generated-scale-view
  [{:keys [result preview? on-preview on-test-note on-use hint]}]
  (if result
    [:div
     [:h3 (tr :editor.generator.preview)]
     [:div {:style {:overflow "auto"
                    :max-height 480}}
      [scale-preview/scale-table result]]
     [preview-controls
      {:scale-data result
       :preview? preview?
       :on-preview on-preview
       :on-test-note on-test-note
       :on-use on-use}]]
    [:p {:style {:color "var(--color-ink-muted)"
                 :font-size "var(--text-xs)"}}
     hint]))

(defn custom-ratios-generator-content
  [{:keys [state on-ratios-change on-period-change on-generate
           on-preview on-test-note on-use]}]
  (let [{:keys [ratios period result error preview?]} state]
    [:div
     [:h2 {:style {:margin-top 0}} (tr :editor.generator.heading.custom-ratios)]
     [:div {:style {:display "flex"
                    :gap 8
                    :flex-wrap "wrap"
                    :align-items "flex-end"
                    :margin "0 0 8px"}}
      [:label [:span (tr :editor.generator.ratios)]
       [:input {:type "text"
                :placeholder "1, 3, 5/4"
                :style {:display "block" :width 260}
                :value ratios
                :on-change (fn [event]
                             (on-ratios-change
                              (.. event -target -value))) :class "ui-input w-auto"}]]
      [:label [:span (tr :editor.generator.period)]
       [:input {:type "text"
                :placeholder "2"
                :style {:display "block" :width 80}
                :value period
                :on-change (fn [event]
                             (on-period-change
                              (.. event -target -value))) :class "ui-input w-auto"}]]]
     [:p {:style {:margin "0 0 8px"
                  :font-size "var(--text-xs)"
                  :color "var(--color-ink-muted)"}}
      (tr :editor.generator.ratios-help)]
     [:button {:type "button"
               :on-click (fn [_] (on-generate)) :class "ui-button"}
      (tr :editor.generator.generate-custom)]
     (when error
       [:p {:style {:color "var(--color-danger)"}} error])
     [generated-scale-view
      {:result result
       :preview? preview?
       :on-preview on-preview
       :on-test-note on-test-note
       :on-use on-use
       :hint (tr :editor.generator.custom-hint)}]]))

(defn tritriadic-generator-content
  [{:keys [state on-triad-ratios-change on-period-change on-generate
           on-preview on-test-note on-use]}]
  (let [{:keys [triad-ratios period result error preview?]} state]
    [:div
     [:h2 {:style {:margin-top 0}} (tr :editor.generator.heading.tritriadic)]
     [:div {:style {:display "flex"
                    :gap 8
                    :flex-wrap "wrap"
                    :align-items "flex-end"
                    :margin "0 0 8px"}}
      [:label [:span (tr :editor.generator.triad-ratios)]
       [:input {:type "text"
                :placeholder "1, 7/6, 3/2"
                :style {:display "block" :width 260}
                :value triad-ratios
                :on-change (fn [event]
                             (on-triad-ratios-change
                              (.. event -target -value))) :class "ui-input w-auto"}]]
      [:label [:span (tr :editor.generator.period)]
       [:input {:type "text"
                :placeholder "2"
                :style {:display "block" :width 80}
                :value period
                :on-change (fn [event]
                             (on-period-change
                              (.. event -target -value))) :class "ui-input w-auto"}]]]
     [:p {:style {:margin "0 0 8px"
                  :font-size "var(--text-xs)"
                  :color "var(--color-ink-muted)"}}
      (tr :editor.generator.triad-help)]
     [:button {:type "button"
               :on-click (fn [_] (on-generate)) :class "ui-button"}
      (tr :editor.generator.generate-tritriadic)]
     (when error
       [:p {:style {:color "var(--color-danger)"}} error])
     [generated-scale-view
      {:result result
       :preview? preview?
       :on-preview on-preview
       :on-test-note on-test-note
       :on-use on-use
       :hint (tr :editor.generator.tritriadic-hint)}]]))

(defn cross-set-generator-content
  [{:keys [state on-period-change on-set-ratio-change on-add-set
           on-remove-set on-generate on-preview on-test-note on-use]}]
  (let [{:keys [sets period result error preview?]} state]
    [:div
     [:h2 {:style {:margin-top 0}} (tr :editor.generator.heading.cross-set)]
     [:label [:span (tr :editor.generator.period)]
      [:input {:type "text"
               :placeholder "2"
               :style {:display "block" :width 80}
               :value period
               :on-change (fn [event]
                            (on-period-change
                             (.. event -target -value))) :class "ui-input w-auto"}]]
     [:p {:style {:margin "8px 0"
                  :font-size "var(--text-xs)"
                  :color "var(--color-ink-muted)"}}
      (tr :editor.generator.cross-set-help)]
     [:div
      (map-indexed
       (fn [index ratio-set]
         [:div {:key index
                :style {:display "flex"
                        :gap 8
                        :align-items "flex-end"
                        :margin "0 0 6px"}}
          [:label [:span (tr :editor.generator.ratio-set {:index (inc index)})]
           [:input {:type "text"
                    :style {:display "block" :width 260}
                    :value ratio-set
                    :on-change (fn [event]
                                 (on-set-ratio-change
                                  index
                                  (.. event -target -value))) :class "ui-input w-auto"}]]
          [:button {:type "button"
                    :disabled (= 1 (count sets))
                    :on-click (fn [_] (on-remove-set index)) :class "ui-button"}
           (tr :editor.action.remove)]])
       sets)]
     [:button {:type "button"
               :on-click (fn [_] (on-add-set)) :class "ui-button"}
      (tr :editor.generator.add-ratio-set)]
     [:div {:style {:margin-top 8}}
      [:button {:type "button"
                :on-click (fn [_] (on-generate)) :class "ui-button"}
       (tr :editor.generator.generate-cross-set)]]
     (when error
       [:p {:style {:color "var(--color-danger)"}} error])
     [generated-scale-view
      {:result result
       :preview? preview?
       :on-preview on-preview
       :on-test-note on-test-note
       :on-use on-use
       :hint (tr :editor.generator.cross-set-hint)}]]))

(defn diamond-generator-content
  [{:keys [state on-factors-change on-period-change on-generate
           on-preview on-test-note on-use]}]
  (let [{:keys [factors period result error preview?]} state]
    [:div
     [:h2 {:style {:margin-top 0}} (tr :editor.generator.heading.diamond)]
     [:div {:style {:display "flex"
                    :gap 8
                    :flex-wrap "wrap"
                    :align-items "flex-end"
                    :margin "0 0 8px"}}
      [:label [:span (tr :editor.generator.factors)]
       [:input {:type "text"
                :placeholder "1, 3, 5, 7, 9"
                :style {:display "block" :width 260}
                :value factors
                :on-change (fn [event]
                             (on-factors-change
                              (.. event -target -value))) :class "ui-input w-auto"}]]
      [:label [:span (tr :editor.generator.period)]
       [:input {:type "text"
                :placeholder "2"
                :style {:display "block" :width 80}
                :value period
                :on-change (fn [event]
                             (on-period-change
                              (.. event -target -value))) :class "ui-input w-auto"}]]]
     [:p {:style {:margin "0 0 8px"
                  :font-size "var(--text-xs)"
                  :color "var(--color-ink-muted)"}}
      (tr :editor.generator.factors-help)]
     [:button {:type "button"
               :on-click (fn [_] (on-generate)) :class "ui-button"}
      (tr :editor.generator.generate-diamond)]
     (when error
       [:p {:style {:color "var(--color-danger)"}} error])
     [generated-scale-view
      {:result result
       :preview? preview?
       :on-preview on-preview
       :on-test-note on-test-note
       :on-use on-use
       :hint (tr :editor.generator.diamond-hint)}]]))

(defn ratio-mos-generator-content
  [{:keys [state on-generator-change on-period-change on-selection-change
           on-generate on-preview on-test-note on-use]}]
  (let [{:keys [generator period results selected-index error preview?]} state
        selected (ratio-mos-selected state)]
    [:div
     [:h2 {:style {:margin-top 0}} (tr :editor.generator.heading.ratio-mos)]
     [:div {:style {:display "flex"
                    :gap 8
                    :flex-wrap "wrap"
                    :align-items "flex-end"
                    :margin "0 0 8px"}}
      [:label [:span (tr :editor.generator.generator-ratio)]
       [:input {:type "text"
                :placeholder "3/2"
                :style {:display "block" :width 120}
                :value generator
                :on-change (fn [event]
                             (on-generator-change
                              (.. event -target -value))) :class "ui-input w-auto"}]]
      [:label [:span (tr :editor.generator.period)]
       [:input {:type "text"
                :placeholder "2"
                :style {:display "block" :width 80}
                :value period
                :on-change (fn [event]
                             (on-period-change
                              (.. event -target -value))) :class "ui-input w-auto"}]]
      [:button {:type "button"
                :on-click (fn [_] (on-generate)) :class "ui-button"}
       (tr :editor.generator.generate-ratio-mos)]]
     (when error
       [:p {:style {:color "var(--color-danger)"}} error])
     (if (seq results)
       [:div
        [:label [:span (tr :editor.generator.scale)]
         [:select {:style {:display "block"
                           :width "100%"}
                   :value (if (some? selected-index)
                            (str selected-index)
                            "")
                   :on-change (fn [event]
                                (let [value (.. event -target -value)]
                                  (on-selection-change
                                   (when (seq value)
                                     (js/parseInt value 10))))) :class "ui-select w-auto"}
          (for [[index scale-data] (map-indexed vector results)]
            ^{:key index}
            [:option {:value (str index)}
             (ratio-mos-label scale-data)])]]
        (when selected
          [:div
           [:h3 (tr :editor.generator.preview)]
           [:div {:style {:overflow "auto"
                          :max-height 480}}
            [scale-preview/scale-table selected]]
           [preview-controls
            {:scale-data selected
             :preview? preview?
             :on-preview on-preview
             :on-test-note on-test-note
             :on-use on-use}]])]
       [:p {:style {:color "var(--color-ink-muted)"
                    :font-size "var(--text-xs)"}}
        (tr :editor.generator.ratio-mos-hint)])]))

(defn cps-generator-content
  [{:keys [state on-factors-change on-set-size-change on-period-change
           on-generate on-preview on-test-note on-use]}]
  (let [{:keys [factors set-size period result error preview?]} state]
    [:div
     [:h2 {:style {:margin-top 0}} (tr :editor.generator.heading.cps)]
     [cps-inputs/inputs
      {:factors factors
       :set-size set-size
       :period period
       :on-factors-change on-factors-change
       :on-set-size-change on-set-size-change
       :on-period-change on-period-change}]
     [:button {:type "button"
               :on-click (fn [_] (on-generate)) :class "ui-button"}
      (tr :editor.generator.generate-cps)]
     (when error
       [:p {:style {:color "var(--color-danger)"}} error])
     (if result
       [:div
        [:h3 (tr :editor.generator.preview)]
        [:div {:style {:overflow "auto"
                       :max-height 480}}
         [cps-common/scale-table result]]
        [preview-controls
         {:scale-data result
          :preview? preview?
          :on-preview on-preview
          :on-test-note on-test-note
          :on-use on-use}]]
       [:p {:style {:color "var(--color-ink-muted)"
                    :font-size "var(--text-xs)"}}
        (tr :editor.generator.cps-hint)])]))
