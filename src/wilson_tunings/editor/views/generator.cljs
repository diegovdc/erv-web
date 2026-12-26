(ns wilson-tunings.editor.views.generator
  (:require
   [wilson-tunings.editor.actions
    :refer
    [add-cross-set! close-generator-modal! commit-scale-archive-scale! open-generator-picker!
     preview-scale! remove-cross-set! set-cps-input! set-cross-set-ratio! set-edo-divisions!
     set-edo-period! set-extra-generator-input! set-generator-rotation! set-ratio-mos-input!
     set-ratio-mos-selection! toggle-open-item! use-cps-scale! use-cross-set-scale!
     use-custom-ratios-scale! use-diamond-scale! use-edo-scale! use-ratio-mos-scale!
     use-tritriadic-scale!]]
   [wilson-tunings.editor.presentation
    :refer
    [generator-rotation generator-state ratio-entry-text selected-summary]]
   [re-frame.core :as rf]
   [wilson-tunings.editor.generators :as generators]
   [wilson-tunings.modal :as modal]
   [wilson-tunings.player :as player]
   [wilson-tunings.scale-archive :as scale-archive]
   [wilson-tunings.editor.subs]))

(def ^:private editor-state (rf/subscribe [:editor/document]))

(defn generator-rotation-control
  []
  (let [state @editor-state
        scale-data (:generator-scale-data state)
        rotation (generator-rotation scale-data)]
    [:label {:style {:display "block"
                     :margin-top 8}}
     [:span "Rotation"]
     [:input {:type "number"
              :data-testid "editor-generator-rotation"
              :title "Rotate the current generator scale; transformations are recomputed"
              :style {:display "block"
                      :width "100%"}
              :value rotation
              :on-change (fn [event]
                           (let [value (js/parseInt
                                        (.. event -target -value)
                                        10)]
                             (set-generator-rotation!
                              (if (js/Number.isNaN value)
                                0
                                value)))) :class "ui-input w-auto"}]]))


(defn scale-ratios-panel
  []
  (let [scale-data (:scale-data @editor-state)]
    [:div {:style {:width 190
                   :flex-shrink 0
                   :min-height 600
                   :box-sizing "border-box"
                   :border "1px solid var(--color-line)"
                   :padding 8}}
     [:div {:style {:font-weight 600
                    :margin-bottom 8}}
      "Scale ratios"]
     [:div {:style {:font-family "monospace"
                    :font-size "var(--text-xs)"
                    :line-height 1.5
                    :overflow "auto"
                    :max-height 560}}
      (if (seq (:scale scale-data))
        (for [[index note] (map-indexed vector (:scale scale-data))]
          ^{:key index}
          [:div {:data-testid "scale-ratios-entry"}
           (ratio-entry-text index note)])
        [:span {:style {:color "var(--color-ink-muted)"}} "No scale selected."])]]))


(defn generator-block
  []
  (let [state @editor-state
        tab-ui @(rf/subscribe [:editor/active-ui])
        open? (= :generator (:open-item tab-ui))]
    [:div {:style {:border "1px solid var(--color-line)"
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
                       :text-align "left"} :class "ui-button"}
      [:span "Tuning generator"]
      [:span (if open? "▾" "▸")]]
     [:div {:style {:font-size "var(--text-xs)"
                    :color "var(--color-ink-muted)"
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
                                 (rf/dispatch
                                  [:editor/set-generator-type
                                   (keyword
                                    (.. event -target -value))])) :class "ui-select w-auto"}
          [:option {:value "edo"} "EDO"]
          [:option {:value "ratio-mos"} "Ratio MOS"]
          [:option {:value "cps"} "CPS"]
          [:option {:value "custom-ratios"} "Custom (ratios->scale)"]
          [:option {:value "tritriadic"} "Tritriadic"]
          [:option {:value "cross-set"} "Cross-set"]
          [:option {:value "diamond"} "Diamond"]
          [:option {:value "meru"} "Meru"]
          [:option {:value "scale-archive"} "Scale Archive"]]
         [:button {:type "button"
                   :on-click (fn [_] (open-generator-picker!)) :class "ui-button"}
          (case (:generator-type state)
            :edo "Open EDO generator"
            :ratio-mos "Open Ratio MOS generator"
            :cps "Open CPS generator"
            :custom-ratios "Open Custom (ratios->scale) generator"
            :tritriadic "Open Tritriadic generator"
            :cross-set "Open Cross-set generator"
            :diamond "Open Diamond generator"
            :meru "Open Meru favorites"
            :scale-archive "Open Scale Archive"
            "Open generator")]]
        (when (and (not= :scale-archive (:generator-type state))
                   (some? (:generator-scale-data state)))
          [generator-rotation-control])
        (when (= :scale-archive (:generator-type state))
          [scale-archive/mini-browser
           {:on-commit commit-scale-archive-scale!}])])]))


(defn generator-modal
  []
  (let [state @editor-state
        tab-ui @(rf/subscribe [:editor/active-ui])
        generator-type (:generator-type state)]
    (modal/modal
     {:open? (:generator-modal-open? tab-ui)
      :close-fn close-generator-modal!
      :max-width "760px"
      :z-index 1100
      :stop-propagation? true
      :children
      (when (:generator-modal-open? tab-ui)
        (case generator-type
          :edo
          [generators/edo-generator-content
           {:state (generator-state state tab-ui :edo)
            :on-divisions-change set-edo-divisions!
            :on-period-change set-edo-period!
            :on-generate (fn [] (rf/dispatch [:editor/generate-edo]))
            :on-preview (fn [scale-data] (preview-scale! :edo scale-data))
            :on-test-note player/play-test-note!
            :on-use use-edo-scale!}]

          :ratio-mos
          [generators/ratio-mos-generator-content
           {:state (generator-state state tab-ui :ratio-mos)
            :on-generator-change (fn [value]
                                   (set-ratio-mos-input! :generator value))
            :on-period-change (fn [value]
                                (set-ratio-mos-input! :period value))
            :on-selection-change set-ratio-mos-selection!
            :on-generate (fn []
                           (rf/dispatch [:editor/generate-ratio-mos]))
            :on-preview (fn [scale-data]
                          (preview-scale! :ratio-mos scale-data))
            :on-test-note player/play-test-note!
            :on-use use-ratio-mos-scale!}]

          :cps
          [generators/cps-generator-content
           {:state (generator-state state tab-ui :cps)
            :on-factors-change (fn [value] (set-cps-input! :factors value))
            :on-set-size-change (fn [value] (set-cps-input! :set-size value))
            :on-period-change (fn [value] (set-cps-input! :period value))
            :on-generate (fn [] (rf/dispatch [:editor/generate-cps]))
            :on-preview (fn [scale-data] (preview-scale! :cps scale-data))
            :on-test-note player/play-test-note!
            :on-use use-cps-scale!}]

          :custom-ratios
          [generators/custom-ratios-generator-content
           {:state (generator-state state tab-ui :custom-ratios)
            :on-ratios-change (fn [value]
                                (set-extra-generator-input!
                                 :custom-ratios :ratios value))
            :on-period-change (fn [value]
                                (set-extra-generator-input!
                                 :custom-ratios :period value))
            :on-generate (fn []
                           (rf/dispatch [:editor/generate-custom-ratios]))
            :on-preview (fn [scale-data]
                          (preview-scale! :custom-ratios scale-data))
            :on-test-note player/play-test-note!
            :on-use use-custom-ratios-scale!}]

          :tritriadic
          [generators/tritriadic-generator-content
           {:state (generator-state state tab-ui :tritriadic)
            :on-triad-ratios-change (fn [value]
                                      (set-extra-generator-input!
                                       :tritriadic :triad-ratios value))
            :on-period-change (fn [value]
                                (set-extra-generator-input!
                                 :tritriadic :period value))
            :on-generate (fn []
                           (rf/dispatch [:editor/generate-tritriadic]))
            :on-preview (fn [scale-data]
                          (preview-scale! :tritriadic scale-data))
            :on-test-note player/play-test-note!
            :on-use use-tritriadic-scale!}]

          :cross-set
          [generators/cross-set-generator-content
           {:state (generator-state state tab-ui :cross-set)
            :on-period-change (fn [value]
                                (set-extra-generator-input!
                                 :cross-set :period value))
            :on-set-ratio-change set-cross-set-ratio!
            :on-add-set add-cross-set!
            :on-remove-set remove-cross-set!
            :on-generate (fn []
                           (rf/dispatch [:editor/generate-cross-set]))
            :on-preview (fn [scale-data]
                          (preview-scale! :cross-set scale-data))
            :on-test-note player/play-test-note!
            :on-use use-cross-set-scale!}]

          :diamond
          [generators/diamond-generator-content
           {:state (generator-state state tab-ui :diamond)
            :on-factors-change (fn [value]
                                 (set-extra-generator-input!
                                  :diamond :factors value))
            :on-period-change (fn [value]
                                (set-extra-generator-input!
                                 :diamond :period value))
            :on-generate (fn []
                           (rf/dispatch [:editor/generate-diamond]))
            :on-preview (fn [scale-data]
                          (preview-scale! :diamond scale-data))
            :on-test-note player/play-test-note!
            :on-use use-diamond-scale!}]

          [:p "Select a generator type."]))})))

