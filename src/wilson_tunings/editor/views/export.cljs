(ns wilson-tunings.editor.views.export
  (:require
   [wilson-tunings.editor.actions
    :refer
    [add-normalize-step! close-export-modal! export-scale! set-export-field!]]
   [re-frame.core :as rf]
   [wilson-tunings.modal :as modal]
   [wilson-tunings.editor.subs]
   [wilson-tunings.i18n :refer [tr]]))

(defn export-modal
  []
  (let [tab-ui @(rf/subscribe [:editor/active-ui])
        export-data (or (:export tab-ui) {})
        format (:format export-data)]
    (modal/modal
     {:open? (:export-modal-open? tab-ui)
      :close-fn close-export-modal!
      :max-width "560px"
      :z-index 1300
      :stop-propagation? true
      :children
      (when (:export-modal-open? tab-ui)
        [:div
         [:h2 {:style {:margin-top 0}} (tr :editor.export.title)]
         [:label [:span (tr :editor.export.format)]
          [:select {:style {:display "block"
                            :width "100%"}
                    :value (if format (name format) "scl")
                    :on-change (fn [event]
                                 (rf/dispatch
                                  [:editor/set-export-format
                                   (keyword
                                    (.. event -target -value))])) :class "ui-select w-auto"}
           [:option {:value "scl"} (tr :editor.export.format.scl)]
           [:option {:value "scl-kbm"} (tr :editor.export.format.scl-kbm)]]]
         [:label {:style {:display "block" :margin-top 8}}
          [:span (tr :editor.export.scl-name)]
          [:input {:type "text"
                   :style {:display "block"
                           :width "100%"}
                   :value (:name export-data)
                   :on-change (fn [event]
                                (set-export-field!
                                 :name
                                 (.. event -target -value))) :class "ui-input w-auto"}]]
         [:label {:style {:display "block" :margin-top 8}}
          [:span (tr :editor.export.description)]
          [:textarea {:rows 4
                      :style {:display "block"
                              :width "100%"
                              :box-sizing "border-box"
                              :font-family "inherit"}
                      :value (:description export-data)
                      :on-change (fn [event]
                                   (set-export-field!
                                    :description
                                    (.. event -target -value))) :class "ui-textarea w-auto"}]]
         (when (= format :scl-kbm)
           [:div
            [:p {:style {:font-size "var(--text-xs)"
                         :color "var(--color-ink-muted)"
                         :margin "12px 0 4px"}}
             (tr :editor.export.kbm-options)]
            [:label [:span (tr :editor.export.middle-note)]
             [:input {:type "number"
                      :min 0
                      :max 127
                      :style {:display "block"
                              :width "100%"}
                      :value (:kbm-middle-note export-data)
                      :on-change (fn [event]
                                   (set-export-field!
                                    :kbm-middle-note
                                    (.. event -target -value))) :class "ui-input w-auto"}]]
            [:label {:style {:display "block" :margin-top 8}}
             [:span (tr :editor.export.frequency)]
             [:input {:type "number"
                      :min 0
                      :step "any"
                      :style {:display "block"
                              :width "100%"}
                      :value (:kbm-frequency export-data)
                      :on-change (fn [event]
                                   (set-export-field!
                                    :kbm-frequency
                                    (.. event -target -value))) :class "ui-input w-auto"}]]
            [:label {:style {:display "block" :margin-top 8}}
             [:span (tr :editor.export.mapping-degrees)]
             [:input {:type "text"
                      :style {:display "block"
                              :width "100%"}
                      :value (:kbm-degrees export-data)
                      :on-change (fn [event]
                                   (set-export-field!
                                    :kbm-degrees
                                    (.. event -target -value))) :class "ui-input w-auto"}]]
            [:p {:style {:font-size "var(--text-xs)"
                         :color "var(--color-ink-muted)"
                         :margin "4px 0 0"}}
             (tr :editor.export.degrees-help)]])
         (when (:warning export-data)
           [:div {:role "alert"
                  :style {:margin-top 12
                          :padding 8
                          :border "1px solid var(--color-danger)"
                          :background "var(--color-danger-soft)"}}
            [:p {:style {:margin "0 0 8px"}}
             (:warning export-data)]
            [:button {:type "button"
                      :on-click (fn [_] (add-normalize-step!)) :class "ui-button"}
             (tr :editor.export.add-normalize)]])
         (when (:error export-data)
           [:p {:role "alert"
                :style {:color "var(--color-danger)"}}
            (:error export-data)])
         [:div {:style {:margin-top 12}}
          [:button {:type "button"
                    :on-click (fn [_] (export-scale!)) :class "ui-button"}
           (if (= format :scl-kbm)
             (tr :editor.export.download-scl-kbm)
             (tr :editor.export.download-scl))]]])})))
