(ns wilson-tunings.editor.visualizer-panel
  "Visualizer selector and canvas panel. Editor state stays in the core."
  (:require
   [erv.utils.conversions :as conv]
   [reagent.core :as r]
   [wilson-tunings.editor.transform :as transform]
   [wilson-tunings.lattice :as lattice-config]
   [wilson-tunings.utils :refer [format ratio-display]]
   [wilson-tunings.visualizers.intervalic-table :as intervalic-table]
   [wilson-tunings.visualizers.lattice :as lattice-view]
   [wilson-tunings.visualizers.pitch-wheel :as pitch-wheel]
   [wilson-tunings.i18n :refer [tr]]))

(defn- effective-lattice-coords-mode
  [coords-mode scale-data]
  (let [limit (lattice-config/prime-limit scale-data)]
    (if (= coords-mode :auto)
      (if (and limit (<= limit lattice-config/base-coord-limit))
        :default
        :limitless)
      coords-mode)))

(defn- lattice-visualizer?
  [visualizer]
  (or (= visualizer :lattice)
      (= visualizer :both)))

(defn- gear-icon
  []
  [:svg {:viewBox "0 0 24 24"
         :width 16
         :height 16
         :fill "currentColor"
         :aria-hidden "true"}
   [:path {:d "M19.14,12.94c0.04-0.31,0.06-0.63,0.06-0.94c0-0.32-0.02-0.64-0.07-0.94l2.03-1.58c0.18-0.14,0.23-0.41,0.12-0.61 l-1.92-3.32c-0.12-0.22-0.37-0.29-0.59-0.22l-2.39,0.96c-0.5-0.38-1.03-0.7-1.62-0.94L14.4,2.81c-0.04-0.24-0.24-0.41-0.48-0.41 h-3.84c-0.24,0-0.43,0.17-0.47,0.41L9.25,5.35C8.66,5.59,8.12,5.92,7.63,6.29L5.24,5.33c-0.22-0.08-0.47,0-0.59,0.22L2.74,8.87 C2.62,9.08,2.66,9.34,2.86,9.48l2.03,1.58C4.84,11.36,4.8,11.69,4.8,12s0.02,0.64,0.07,0.94l-2.03,1.58 c-0.18,0.14-0.23,0.41-0.12,0.61l1.92,3.32c0.12,0.22,0.37,0.29,0.59,0.22l2.39-0.96c0.5,0.38,1.03,0.7,1.62,0.94l0.36,2.54 c0.05,0.24,0.24,0.41,0.48,0.41h3.84c0.24,0,0.44-0.17,0.47-0.41l0.36-2.54c0.59-0.24,1.13-0.56,1.62-0.94l2.39,0.96 c0.22,0.08,0.47,0,0.59-0.22l1.92-3.32c0.12-0.22,0.07-0.47-0.12-0.61L19.14,12.94z M12,15.6c-1.98,0-3.6-1.62-3.6-3.6 s1.62-3.6,3.6-3.6s3.6,1.62,3.6,3.6S13.98,15.6,12,15.6z"}]])

(defn- visualizer-config-menu
  []
  (let [open? (r/atom false)]
    (fn [{:keys [lattice-visible? prime-limit source-tuning-available?
                 source-tuning-supported? source-tuning? coords-mode
                 hide-virtual-node-labels? coords-error intervals
                 selected-edges on-source-tuning-change on-coords-mode-change
                 on-hide-virtual-node-labels-change on-toggle-custom-edge]}]
      [:div {:style {:position "relative"
                     :flex "0 0 auto"}}
       [:button {:type "button"
                 :class "ui-icon-button"
                 :aria-label (tr :editor.visualizer.settings)
                 :title (tr :editor.visualizer.settings)
                 :aria-haspopup "dialog"
                 :aria-expanded (str (boolean @open?))
                 :data-testid "visualizer-settings-button"
                 :on-click (fn [_] (swap! open? not))}
        [gear-icon]]
       (when @open?
         [:<>
          [:div {:aria-hidden "true"
                 :data-testid "visualizer-settings-backdrop"
                 :on-click (fn [_] (reset! open? false))
                 :style {:position "fixed"
                         :top 0
                         :right 0
                         :bottom 0
                         :left 0
                         :z-index 1100}}]
          [:div {:role "dialog"
                 :aria-label (tr :editor.visualizer.settings)
                 :data-testid "visualizer-settings-menu"
                 :style {:position "absolute"
                         :top "calc(100% + 4px)"
                         :right 0
                         :z-index 1101
                         :min-width 250
                         :max-width 320
                         :padding 10
                         :background "var(--color-surface)"
                         :border "1px solid var(--color-line)"
                         :border-radius "var(--radius-ui, 6px)"
                         :box-shadow "0 8px 24px rgba(0,0,0,0.18)"
                         :color "var(--color-ink)"}}
           [:div {:style {:font-size "var(--text-xs)"
                          :font-weight 600
                          :margin-bottom 8}}
            (tr :editor.visualizer.settings)]
           [:div {:style {:display "flex"
                          :flex-direction "column"
                          :gap 8}}
            (when lattice-visible?
              [:p {:style {:margin 0
                           :font-size "var(--text-xs)"
                           :color "var(--color-ink-muted)"}}
               (tr :editor.visualizer.prime-limit
                   {:limit (or prime-limit 0)})])
            (when (and source-tuning-available?
                       source-tuning-supported?)
              [:label {:style {:display "flex"
                               :align-items "center"
                               :gap 4
                               :font-size "var(--text-xs)"}
                       :title (tr :editor.visualizer.source-tuning.help)}
               [:input {:type "checkbox"
                        :data-testid "visualizer-source-tuning"
                        :checked (boolean source-tuning?)
                        :on-change (fn [event]
                                     (on-source-tuning-change
                                      (.. event -target -checked))) :class "ui-check"}]
               (tr :editor.visualizer.source-tuning)])
            (when lattice-visible?
              [:label [:span (tr :editor.visualizer.lattice-coordinates)]
               [:select {:style {:display "block"}
                         :value (name coords-mode)
                         :on-change (fn [event]
                                      (on-coords-mode-change
                                       (keyword (.. event -target -value)))) :class "ui-select w-auto"}
                [:option {:value "default"} (tr :editor.visualizer.lattice-coordinates.default)]
                [:option {:value "limitless"} (tr :editor.visualizer.lattice-coordinates.limitless)]]])
            (when lattice-visible?
              [:label {:style {:display "flex"
                               :align-items "center"
                               :gap 4
                               :font-size "var(--text-xs)"}}
               [:input {:type "checkbox"
                        :data-testid "lattice-hide-virtual-node-labels"
                        :checked (boolean hide-virtual-node-labels?)
                        :on-change (fn [event]
                                     (on-hide-virtual-node-labels-change
                                      (.. event -target -checked))) :class "ui-check"}]
               (tr :editor.visualizer.hide-virtual-node-labels)])
            (when coords-error
              [:p {:style {:color "var(--color-danger)"
                           :font-size "var(--text-xs)"}}
               coords-error])
            #_[:div {:style {:margin-top 8}}
               [:div {:style {:font-size "var(--text-xs)"
                              :font-weight 600
                              :margin-bottom 4}}
                (tr :editor.visualizer.custom-edges)]
               (if (seq intervals)
                 [:div {:style {:max-height 120
                                :overflow "auto"
                                :border "1px solid var(--color-line-soft)"
                                :padding 4}}
                  (for [[index interval] (map-indexed vector intervals)]
                    ^{:key index}
                    [:label {:style {:display "block"
                                     :font-size "var(--text-xs)"}}
                     [:input {:type "checkbox"
                              :checked (contains? selected-edges interval)
                              :on-change (fn [event]
                                           (on-toggle-custom-edge
                                            interval
                                            (.. event -target -checked))) :class "ui-check"}]
                     " "
                     (format "%s · %sc"
                             (ratio-display interval)
                             (.toFixed (conv/ratio->cents interval) 1))])]
                 [:span {:style {:font-size "var(--text-xs)"
                                 :color "var(--color-ink-muted)"}}
                  (tr :editor.visualizer.no-intervals)])]]]])])))

(defn visualizer-panel
  [{:keys [scale-data selected-visualizer coords-mode custom-edges
           hide-virtual-node-labels? source-tuning? visualizer-theme
           on-visualizer-change on-coords-mode-change
           on-source-tuning-change on-hide-virtual-node-labels-change
           on-toggle-custom-edge on-open-generator]}]
  (let [has-scale? (boolean (seq (:scale scale-data)))
        ratio-based? (lattice-config/ratio-based-scale? scale-data)
        missing-source-notes
        (transform/source-tuning-missing-notes scale-data)
        source-tuning-available? (boolean (seq missing-source-notes))
        selected-visualizer (or selected-visualizer :pitch-wheel)
        visualizer (if (and (lattice-visualizer? selected-visualizer)
                            (not ratio-based?))
                     :pitch-wheel
                     selected-visualizer)
        source-tuning-supported? (not= visualizer :intervalic-table)
        show-source-tuning?
        (boolean (and source-tuning?
                      source-tuning-available?
                      source-tuning-supported?))
        lattice-scale-data (if show-source-tuning?
                             (transform/source-tuning-lattice-scale-data
                              scale-data)
                             scale-data)
        pitch-wheel-virtual-lines (when show-source-tuning?
                                    missing-source-notes)
        lattice-visible? (lattice-visualizer? visualizer)
        prime-limit (when lattice-visible?
                      (or (lattice-config/prime-limit lattice-scale-data) 0))
        config-options? (or lattice-visible?
                            (and source-tuning-available?
                                 source-tuning-supported?))
        coords-mode (when lattice-visible?
                      (effective-lattice-coords-mode
                       coords-mode
                       lattice-scale-data))
        coords-result (when lattice-visible?
                        (lattice-config/coords-for-mode
                         lattice-scale-data
                         coords-mode))
        coords-error (:error coords-result)
        coords (:coords coords-result)
        intervals (when (and ratio-based? lattice-visible?)
                    (lattice-config/scale-intervals lattice-scale-data))
        interval-set (set intervals)
        selected-edges (or custom-edges #{})
        effective-edges (into #{} (filter interval-set selected-edges))
        lattice-element (when lattice-visible?
                          (if coords-error
                            [:p {:style {:color "var(--color-danger)" :max-width 420}}
                             coords-error]
                            [lattice-view/lattice-view
                             {:scale-data lattice-scale-data
                              :coords coords
                              :custom-edges effective-edges
                              :visualizer-theme visualizer-theme
                              :virtual-node-labels
                              (not (boolean hide-virtual-node-labels?))}]))]
    [:div {:style {:flex "1"
                   :min-width 610
                   :min-height 600
                   :box-sizing "border-box"
                   :border "1px solid var(--color-line)"
                   :display "flex"
                   :flex-direction "column"}}
     (when has-scale?
       [:div {:style {:padding 8
                      :border-bottom "1px solid var(--color-line-soft)"}}
        [:div {:style {:display "flex"
                       :gap 12
                       :align-items "flex-start"
                       :flex-wrap "wrap"
                       :justify-content "space-between"}}
         [:label [:span (tr :editor.visualizer.label)]
          [:select {:style {:display "block"}
                    :value (name visualizer)
                    :on-change (fn [event]
                                 (on-visualizer-change
                                  (keyword (.. event -target -value)))) :class "ui-select w-auto"}
           [:option {:value "pitch-wheel"} (tr :editor.visualizer.pitch-wheel)]
           [:option {:value "lattice"
                     :disabled (not ratio-based?)}
            (tr :editor.visualizer.lattice)]
           [:option {:value "both"
                     :disabled (not ratio-based?)}
            (tr :editor.visualizer.both)]
           [:option {:value "intervalic-table"}
            (tr :editor.visualizer.intervalic-table)]]]
         (when config-options?
           [visualizer-config-menu
            {:lattice-visible? lattice-visible?
             :prime-limit prime-limit
             :source-tuning-available? source-tuning-available?
             :source-tuning-supported? source-tuning-supported?
             :source-tuning? source-tuning?
             :coords-mode coords-mode
             :hide-virtual-node-labels? hide-virtual-node-labels?
             :coords-error coords-error
             :intervals intervals
             :selected-edges selected-edges
             :on-source-tuning-change on-source-tuning-change
             :on-coords-mode-change on-coords-mode-change
             :on-hide-virtual-node-labels-change
             on-hide-virtual-node-labels-change
             :on-toggle-custom-edge on-toggle-custom-edge}])]])
     [:div {:style {:flex "1"
                    :display "flex"
                    :align-items "center"
                    :justify-content "center"
                    :overflow "auto"}}
      (cond
        (not has-scale?)
        [:div {:style {:text-align "center"
                       :color "var(--color-ink-muted)"}}
         [:p (tr :editor.visualizer.no-scale)]
         [:button {:type "button"
                   :on-click (fn [_] (on-open-generator)) :class "ui-button"}
          (tr :editor.visualizer.choose-tuning)]]

        (= visualizer :lattice)
        lattice-element

        (= visualizer :both)
        [:div {:style {:position "relative"
                       :width "100%"
                       :min-height 600
                       :display "flex"
                       :align-items "center"
                       :justify-content "center"}}
         lattice-element
         [:div {:data-testid "pitch-wheel-inset"
                :style {:position "absolute"
                        :top 8
                        :left 8
                        :z-index 2
                        :background "var(--color-surface)"
                        :border "1px solid var(--color-line)"
                        :padding 4
                        :box-shadow "0 1px 4px rgba(0,0,0,0.2)"}}
          [:div {:style {:font-size "var(--text-2xs)"
                         :font-weight 600
                         :margin-bottom 2}}
           (tr :editor.visualizer.pitch-wheel)]
          [pitch-wheel/pitch-wheel-view
           {:scale-data scale-data
            :virtual-lines pitch-wheel-virtual-lines
            :visualizer-theme visualizer-theme
            :compact? true}]]]

        (= visualizer :intervalic-table)
        [intervalic-table/intervalic-table-view
         {:scale-data scale-data
          :visualizer-theme visualizer-theme}]

        :else
        [pitch-wheel/pitch-wheel-view
         {:scale-data scale-data
          :visualizer-theme visualizer-theme
          :virtual-lines pitch-wheel-virtual-lines}])]]))
