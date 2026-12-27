(ns wilson-tunings.editor.views.share
  (:require
   [re-frame.core :as rf]
   [wilson-tunings.modal :as modal]
   [wilson-tunings.editor.subs]
   [wilson-tunings.i18n :refer [tr]]))

(defn share-link-block
  [kind title button-label copy-label link-label]
  (let [{:keys [loading? url error]}
        (get @(rf/subscribe [:editor/share-requests]) kind)]
    [:div {:style {:margin-top 16}}
     [:h3 {:style {:margin "0 0 6px"}} title]
     [:button {:type "button"
               :disabled (boolean loading?)
               :on-click (fn [_]
                           (rf/dispatch
                            [:editor/generate-share-link kind])) :class "ui-button"}
      button-label]
     (when loading?
       [:p {:style {:color "var(--color-ink-muted)"}} (tr :editor.share.generating)])
     (when error
       [:p {:role "alert"
            :style {:color "var(--color-danger)"}}
        error])
     (when url
       [:div {:style {:margin-top 8}}
        [:label {:style {:display "block"}}
         [:span link-label]
         [:input {:type "text"
                  :read-only true
                  :value url
                  :style {:width "100%"
                          :box-sizing "border-box"
                          :margin-top 4} :class "ui-input w-auto"}]]
        [:button {:type "button"
                  :on-click (fn [_]
                              (rf/dispatch [:editor/copy-text url])) :class "ui-button"}
         copy-label]])]))


(defn share-modal
  []
  (let [open? @(rf/subscribe [:editor/share-dialog-open?])]
    (modal/modal
     {:open? open?
      :close-fn (fn [] (rf/dispatch [:editor/close-share-dialog]))
      :max-width "760px"
      :z-index 1400
      :stop-propagation? true
      :children
      (when open?
        [:div
         [:h2 {:style {:margin-top 0}} (tr :editor.share.title)]
         [:p
          (tr :editor.share.description)]
         [:p
          (tr :editor.share.persistence)]
         (share-link-block
          :scale
          (tr :editor.share.current-tab)
          (tr :editor.share.generate-current)
          (tr :editor.share.copy-current)
          (tr :editor.share.current-link))
         (share-link-block
          :session
          (tr :editor.share.whole-session)
          (tr :editor.share.generate-session)
          (tr :editor.share.copy-session)
          (tr :editor.share.session-link))])})))
