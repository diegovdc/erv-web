(ns wilson-tunings.editor.views.share
  (:require
   [re-frame.core :as rf]
   [wilson-tunings.modal :as modal]
   [wilson-tunings.editor.subs]))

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
       [:p {:style {:color "var(--color-ink-muted)"}} "Generating link..."])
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
         [:h2 {:style {:margin-top 0}} "Share"]
         [:p
          "Share links are generated only when requested. They are stored in MongoDB and use a shortcode."]
         (share-link-block
          :scale
          "Current tab"
          "Generate current tab link"
          "Copy current tab link"
          "Current tab link")
         (share-link-block
          :session
          "Whole session"
          "Generate whole session link"
          "Copy session link"
          "Whole session link")])})))

