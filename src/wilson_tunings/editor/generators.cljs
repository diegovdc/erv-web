(ns wilson-tunings.editor.generators
  "Reusable generator views. State and mutation remain in the editor core."
  (:require
   [erv.utils.conversions :as conv]
   [wilson-tunings.cps-inputs :as cps-inputs]
   [wilson-tunings.cps.common :as cps-common]
   [wilson-tunings.scale-preview :as scale-preview]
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
     "Preview scale"]
    [:button {:type "button"
              :disabled (not preview?)
              :on-click (fn [_] (on-test-note)) :class "ui-button"}
     "Test note"]
    [:button {:type "button"
              :on-click (fn [_] (on-use scale-data)) :class "ui-button"}
     "Use this scale"]]
   [:p {:style {:margin "0 0 8px"
                :font-size "var(--text-xs)"
                :color "var(--color-ink-muted)"}}
    (if preview?
      "Preview loaded into MIDI. Press Test note to listen, or play your MIDI controller."
      "To listen, press Preview scale, then Test note or play your MIDI controller.")]])

(defn edo-generator-content
  [{:keys [state on-divisions-change on-period-change on-generate
           on-preview on-test-note on-use]}]
  (let [{:keys [divisions period result error preview?]} state]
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
                             (on-divisions-change
                              (.. event -target -value))) :class "ui-input w-auto"}]]
      [:label [:span "Period (cents)"]
       [:input {:type "number"
                :step "any"
                :style {:display "block" :width 110}
                :value period
                :on-change (fn [event]
                             (on-period-change
                              (.. event -target -value))) :class "ui-input w-auto"}]]]
     [:button {:type "button"
               :on-click (fn [_] (on-generate)) :class "ui-button"}
      "Generate EDO"]
     (when error
       [:p {:style {:color "var(--color-danger)"}} error])
     (if result
       [:div
        [:h3 (format "%s-EDO · %sc preview"
                     (get-in result [:meta :edo/divisions])
                     (get-in result [:meta :edo/period-cents]))]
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
        "Enter the number of equal divisions and the period in cents, then press Generate EDO."])]))

(defn- generated-scale-view
  [{:keys [result preview? on-preview on-test-note on-use hint]}]
  (if result
    [:div
     [:h3 "Preview"]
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
                             (on-ratios-change
                              (.. event -target -value))) :class "ui-input w-auto"}]]
      [:label [:span "Period"]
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
      "Ratios may be integers or fractions; separators can be commas or spaces."]
     [:button {:type "button"
               :on-click (fn [_] (on-generate)) :class "ui-button"}
      "Generate Custom"]
     (when error
       [:p {:style {:color "var(--color-danger)"}} error])
     [generated-scale-view
      {:result result
       :preview? preview?
       :on-preview on-preview
       :on-test-note on-test-note
       :on-use on-use
       :hint "Enter ratios and a period, then press Generate Custom."}]]))

(defn tritriadic-generator-content
  [{:keys [state on-triad-ratios-change on-period-change on-generate
           on-preview on-test-note on-use]}]
  (let [{:keys [triad-ratios period result error preview?]} state]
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
                             (on-triad-ratios-change
                              (.. event -target -value))) :class "ui-input w-auto"}]]
      [:label [:span "Period"]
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
      "Enter exactly three ratios; integers and fractions are both accepted."]
     [:button {:type "button"
               :on-click (fn [_] (on-generate)) :class "ui-button"}
      "Generate Tritriadic"]
     (when error
       [:p {:style {:color "var(--color-danger)"}} error])
     [generated-scale-view
      {:result result
       :preview? preview?
       :on-preview on-preview
       :on-test-note on-test-note
       :on-use on-use
       :hint "Enter triad ratios and a period, then press Generate Tritriadic."}]]))

(defn cross-set-generator-content
  [{:keys [state on-period-change on-set-ratio-change on-add-set
           on-remove-set on-generate on-preview on-test-note on-use]}]
  (let [{:keys [sets period result error preview?]} state]
    [:div
     [:h2 {:style {:margin-top 0}} "Cross-set generator"]
     [:label [:span "Period"]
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
                                 (on-set-ratio-change
                                  index
                                  (.. event -target -value))) :class "ui-input w-auto"}]]
          [:button {:type "button"
                    :disabled (= 1 (count sets))
                    :on-click (fn [_] (on-remove-set index)) :class "ui-button"}
           "Remove"]])
       sets)]
     [:button {:type "button"
               :on-click (fn [_] (on-add-set)) :class "ui-button"}
      "+ Add ratio set"]
     [:div {:style {:margin-top 8}}
      [:button {:type "button"
                :on-click (fn [_] (on-generate)) :class "ui-button"}
       "Generate Cross-set"]]
     (when error
       [:p {:style {:color "var(--color-danger)"}} error])
     [generated-scale-view
      {:result result
       :preview? preview?
       :on-preview on-preview
       :on-test-note on-test-note
       :on-use on-use
       :hint "Enter one or more ratio sets and a period, then press Generate Cross-set."}]]))

(defn diamond-generator-content
  [{:keys [state on-factors-change on-period-change on-generate
           on-preview on-test-note on-use]}]
  (let [{:keys [factors period result error preview?]} state]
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
                             (on-factors-change
                              (.. event -target -value))) :class "ui-input w-auto"}]]
      [:label [:span "Period"]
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
      "Factors may be integers or fractions; separators can be commas or spaces."]
     [:button {:type "button"
               :on-click (fn [_] (on-generate)) :class "ui-button"}
      "Generate Diamond"]
     (when error
       [:p {:style {:color "var(--color-danger)"}} error])
     [generated-scale-view
      {:result result
       :preview? preview?
       :on-preview on-preview
       :on-test-note on-test-note
       :on-use on-use
       :hint "Enter factors and a period, then press Generate Diamond."}]]))

(defn ratio-mos-generator-content
  [{:keys [state on-generator-change on-period-change on-selection-change
           on-generate on-preview on-test-note on-use]}]
  (let [{:keys [generator period results selected-index error preview?]} state
        selected (ratio-mos-selected state)]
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
                             (on-generator-change
                              (.. event -target -value))) :class "ui-input w-auto"}]]
      [:label [:span "Period"]
       [:input {:type "text"
                :placeholder "2"
                :style {:display "block" :width 80}
                :value period
                :on-change (fn [event]
                             (on-period-change
                              (.. event -target -value))) :class "ui-input w-auto"}]]
      [:button {:type "button"
                :on-click (fn [_] (on-generate)) :class "ui-button"}
       "Generate Ratio MOS"]]
     (when error
       [:p {:style {:color "var(--color-danger)"}} error])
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
                                  (on-selection-change
                                   (when (seq value)
                                     (js/parseInt value 10))))) :class "ui-select w-auto"}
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
            {:scale-data selected
             :preview? preview?
             :on-preview on-preview
             :on-test-note on-test-note
             :on-use on-use}]])]
       [:p {:style {:color "var(--color-ink-muted)"
                    :font-size "var(--text-xs)"}}
        "Enter a generator ratio and period, then press Generate Ratio MOS."])]))

(defn cps-generator-content
  [{:keys [state on-factors-change on-set-size-change on-period-change
           on-generate on-preview on-test-note on-use]}]
  (let [{:keys [factors set-size period result error preview?]} state]
    [:div
     [:h2 {:style {:margin-top 0}} "CPS generator"]
     [cps-inputs/inputs
      {:factors factors
       :set-size set-size
       :period period
       :on-factors-change on-factors-change
       :on-set-size-change on-set-size-change
       :on-period-change on-period-change}]
     [:button {:type "button"
               :on-click (fn [_] (on-generate)) :class "ui-button"}
      "Generate CPS"]
     (when error
       [:p {:style {:color "var(--color-danger)"}} error])
     (if result
       [:div
        [:h3 "Preview"]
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
        "Enter factors, a set size, and a period, then press Generate CPS."])]))
