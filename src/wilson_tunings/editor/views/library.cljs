(ns wilson-tunings.editor.views.library
  (:require
   [wilson-tunings.editor.actions
    :refer
    [delete-scale-entry! delete-session-entry! export-collection-edn! export-collection-json!
     export-collection-zip! load-scale-entry! load-session-entry! submit-scale-save-dialog!
     submit-session-save-dialog!]]
   [re-frame.core :as rf]
   [wilson-tunings.modal :as modal]
   [wilson-tunings.scale-explorer :as scale-explorer]
   [wilson-tunings.editor.subs]))

(def ^:private editor-state (rf/subscribe [:editor/document]))

(defn scale-save-modal
  []
  (let [dialog @(rf/subscribe [:editor/scale-save-dialog])
        library @(rf/subscribe [:editor/scale-library])
        name (or (:name @editor-state) "")]
    (modal/modal
     {:open? (some? dialog)
      :close-fn (fn [] (rf/dispatch [:editor/close-scale-save-dialog]))
      :max-width "480px"
      :z-index 1400
      :stop-propagation? true
      :children
      (when dialog
        (if (:confirm? dialog)
          [:div
           [:h2 {:style {:margin-top 0}} "Replace saved scale?"]
           [:p
            (str "A scale named \"" name "\" already exists. Replace it?")]
           [:div {:style {:display "flex"
                          :gap 8
                          :justify-content "flex-end"}}
            [:button {:type "button"
                      :on-click (fn [_] (submit-scale-save-dialog!
                                          dialog library)) :class "ui-button"}
             "Replace"]
            [:button {:type "button"
                      :on-click (fn [_] (rf/dispatch
                                         [:editor/close-scale-save-dialog])) :class "ui-button"}
             "Cancel"]]]
          [:div
           [:h2 {:style {:margin-top 0}} "Save scale to library"]
           [:p
            "Name: "
            [:strong name]]
           [:label {:style {:display "flex"
                            :flex-direction "column"
                            :gap 4}}
            [:span "Description"]
            [:textarea {:value (or (:description dialog) "")
                        :rows 4
                        :aria-label "Description"
                        :on-change (fn [event]
                                     (rf/dispatch
                                      [:editor/set-scale-save-description
                                       (.. event -target -value)])) :class "ui-textarea w-auto"}]]
           (when (:error dialog)
             [:p {:role "alert"
                  :style {:color "var(--color-danger)"}}
              (:error dialog)])
           [:div {:style {:display "flex"
                          :gap 8
                          :justify-content "flex-end"
                          :margin-top 12}}
            [:button {:type "button"
                      :on-click (fn [_] (submit-scale-save-dialog!
                                          dialog library)) :class "ui-button"}
             "Save"]
            [:button {:type "button"
                      :on-click (fn [_] (rf/dispatch
                                         [:editor/close-scale-save-dialog])) :class "ui-button"}
             "Cancel"]]]))})))


(defn scale-library-modal
  []
  (let [entries @(rf/subscribe [:editor/scale-library])
        filters @(rf/subscribe [:editor/scale-explorer-filters])
        open? @(rf/subscribe [:editor/scale-library-open?])
        status @(rf/subscribe [:editor/collection-export-status])
        filtered (scale-explorer/filtered-entries entries filters)
        page-count (scale-explorer/page-count filtered)
        page (min @(rf/subscribe [:editor/scale-explorer-page])
                 (dec page-count))
        page-entries (scale-explorer/page-entries filtered page)]
    (modal/modal
     {:open? open?
      :close-fn (fn [] (rf/dispatch [:editor/close-scale-explorer]))
      :max-width "760px"
      :z-index 1400
      :stop-propagation? true
      :children
      (when open?
        [:div
         [:h2 {:style {:margin-top 0}} "Scale explorer"]
         [:p {:style {:margin "0 0 8px"
                      :font-size "var(--text-xs)"
                      :color "var(--color-ink-muted)"}}
          "Browse your saved scales."]
         (if (seq entries)
           [:div
            [:div {:data-testid "scale-explorer-export"
                   :style {:margin-bottom 12
                           :padding-bottom 12
                           :border-bottom "1px solid var(--color-line-soft)"}}
             [:h3 {:style {:margin "0 0 4px"
                           :font-size "var(--text-sm)"}}
              "Export collection"]
             [:p {:style {:margin "0 0 8px"
                          :font-size "var(--text-xs)"
                          :color "var(--color-ink-muted)"}}
              "Download all saved scales, regardless of the filters above."]
             [:div {:style {:display "flex"
                            :gap 8
                            :flex-wrap "wrap"}}
                      [:button {:type "button"
                                :data-testid "scale-explorer-export-edn"
                                :on-click (fn [_] (export-collection-edn!
                                                   entries)) :class "ui-button"}
               "Export collection as EDN"]
                      [:button {:type "button"
                                :data-testid "scale-explorer-export-json"
                                :on-click (fn [_] (export-collection-json!
                                                   entries)) :class "ui-button"}
               "Export collection as JSON"]
                      [:button {:type "button"
                                :data-testid "scale-explorer-export-zip"
                                :on-click (fn [_] (export-collection-zip!
                                                   entries)) :class "ui-button"}
               "Download collection as .scl + .kbm zip"]]
             (when status
               [:p {:role "status"
                    :data-testid "scale-explorer-export-status"
                    :style {:margin "8px 0 0"
                            :font-size "var(--text-xs)"
                            :color "var(--color-ink-muted)"}}
                status])]
            [:div {:style {:display "flex"
                           :gap 8
                           :flex-wrap "wrap"
                           :align-items "flex-end"
                           :margin-bottom 8}}
             [:label {:style {:display "flex"
                              :flex-direction "column"
                              :gap 2
                              :font-size "var(--text-xs)"}}
              [:span "Size"]
              [:input {:type "number"
                       :min 1
                       :data-testid "scale-explorer-size"
                       :style {:width 80}
                       :value (:size filters)
                       :on-change (fn [event]
                                    (rf/dispatch
                                     [:editor/set-scale-explorer-filter
                                      :size
                                      (.. event -target -value)])) :class "ui-input w-auto"}]]
             [:label {:style {:display "flex"
                              :flex-direction "column"
                              :gap 2
                              :font-size "var(--text-xs)"
                              :flex "1 1 180px"}}
              [:span "Name or description"]
              [:input {:type "text"
                       :data-testid "scale-explorer-search"
                       :style {:width "100%"
                               :box-sizing "border-box"}
                       :value (:text filters)
                       :on-change (fn [event]
                                    (rf/dispatch
                                     [:editor/set-scale-explorer-filter
                                      :text
                                      (.. event -target -value)])) :class "ui-input w-auto"}]]
             [:div {:style {:display "flex"
                            :flex-direction "column"
                            :gap 2
                            :font-size "var(--text-xs)"}}
              [:label {:for "scale-explorer-rational"} "Rational?"]
              [:select {:id "scale-explorer-rational"
                        :data-testid "scale-explorer-rational"
                        :value (case (:rational filters)
                                 :any "any"
                                 true "true"
                                 false "false")
                        :on-change (fn [event]
                                     (rf/dispatch
                                      [:editor/set-scale-explorer-filter
                                       :rational
                                       (case (.. event -target -value)
                                         "true" true
                                         "false" false
                                         :any)])) :class "ui-select w-auto"}
               [:option {:value "any"} "Any"]
               [:option {:value "true"} "Rational"]
               [:option {:value "false"} "Non-rational"]]]
             [:span {:data-testid "scale-explorer-count"
                     :style {:font-size "var(--text-xs)"
                             :color "var(--color-ink-muted)"
                             :padding-bottom 4}}
              (str (count filtered)
                   " matching scale"
                   (when (not= 1 (count filtered)) "s"))]]
            (if (seq filtered)
              (for [[index entry] (map-indexed vector page-entries)]
                ^{:key (str "scale-library-" index)}
                [:div {:data-testid (str "scale-library-entry-" index)
                       :style {:border-bottom "1px solid var(--color-line-soft)"
                               :padding "8px 0"}}
                 [:div
                  [:span {:style {:margin-right 8}}
                   (str "#"
                        (inc (+ (* page scale-explorer/page-size)
                                index)))]
                  [:strong (:name entry)]
                  [:span {:style {:margin-left 8
                                  :color "var(--color-ink-muted)"}}
                   (str (scale-explorer/entry-size entry)
                        " notes · "
                        (if (scale-explorer/entry-rational? entry)
                          "rational"
                          "non-rational"))]]
                 [:p {:style {:margin "4px 0"}}
                  (or (:description entry) "")]
                 [:div {:style {:display "flex"
                                :gap 8}}
                  [:button {:type "button"
                            :on-click (fn [_] (load-scale-entry! entry)) :class "ui-button"}
                   "Load"]
                  [:button {:type "button"
                            :on-click (fn [_] (delete-scale-entry! entry)) :class "ui-button"}
                   "Delete"]]])
              [:p "No saved scales match these filters."])
            (when (seq filtered)
              [:div {:style {:display "flex"
                             :gap 8
                             :align-items "center"
                             :margin-top 8}}
               [:button {:type "button"
                         :disabled (zero? page)
                         :on-click (fn [_]
                                     (rf/dispatch
                                      [:editor/set-scale-explorer-page
                                       (max 0 (dec page))])) :class "ui-button"}
                "Previous"]
               [:span (str "Page " (inc page) " of " page-count)]
               [:button {:type "button"
                         :disabled (>= page (dec page-count))
                         :on-click (fn [_]
                                     (rf/dispatch
                                      [:editor/set-scale-explorer-page
                                       (min (dec page-count)
                                            (inc page))])) :class "ui-button"}
                "Next"]])]
           [:p "No saved scales yet."])])})))


(defn session-save-modal
  []
  (let [dialog @(rf/subscribe [:editor/session-save-dialog])
        library @(rf/subscribe [:editor/session-library])]
    (modal/modal
     {:open? (some? dialog)
      :close-fn (fn [] (rf/dispatch [:editor/close-session-save-dialog]))
      :max-width "480px"
      :z-index 1400
      :stop-propagation? true
      :children
      (when dialog
        (if (:confirm? dialog)
          [:div
           [:h2 {:style {:margin-top 0}} "Replace saved session?"]
           [:p
            (str "A session named \"" (:name dialog)
                 "\" already exists. Replace it?")]
           [:div {:style {:display "flex"
                          :gap 8
                          :justify-content "flex-end"}}
            [:button {:type "button"
                      :on-click (fn [_] (submit-session-save-dialog!
                                          dialog library)) :class "ui-button"}
             "Replace"]
            [:button {:type "button"
                      :on-click (fn [_] (rf/dispatch
                                         [:editor/close-session-save-dialog])) :class "ui-button"}
             "Cancel"]]]
          [:div
           [:h2 {:style {:margin-top 0}} "Save session to library"]
           [:label {:style {:display "flex"
                            :flex-direction "column"
                            :gap 4}}
            [:span "Session name"]
            [:input {:type "text"
                     :value (or (:name dialog) "")
                     :on-change (fn [event]
                                  (rf/dispatch
                                   [:editor/set-session-save-name
                                    (.. event -target -value)])) :class "ui-input w-auto"}]]
           [:label {:style {:display "flex"
                            :flex-direction "column"
                            :gap 4
                            :margin-top 8}}
            [:span "Description"]
            [:textarea {:value (or (:description dialog) "")
                        :rows 4
                        :aria-label "Description"
                        :on-change (fn [event]
                                     (rf/dispatch
                                      [:editor/set-session-save-description
                                       (.. event -target -value)])) :class "ui-textarea w-auto"}]]
           (when (:error dialog)
             [:p {:role "alert"
                  :style {:color "var(--color-danger)"}}
              (:error dialog)])
           [:div {:style {:display "flex"
                          :gap 8
                          :justify-content "flex-end"
                          :margin-top 12}}
            [:button {:type "button"
                      :on-click (fn [_] (submit-session-save-dialog!
                                          dialog library)) :class "ui-button"}
             "Save"]
            [:button {:type "button"
                      :on-click (fn [_] (rf/dispatch
                                         [:editor/close-session-save-dialog])) :class "ui-button"}
             "Cancel"]]]))})))


(defn session-library-modal
  []
  (let [entries @(rf/subscribe [:editor/session-library])
        open? @(rf/subscribe [:editor/session-library-open?])]
    (modal/modal
     {:open? open?
      :close-fn (fn [] (rf/dispatch [:editor/close-session-library]))
      :max-width "640px"
      :z-index 1400
      :stop-propagation? true
      :children
      (when open?
        [:div
         [:h2 {:style {:margin-top 0}} "Session library"]
         (if (seq entries)
           (for [[index entry] (map-indexed vector entries)]
             ^{:key (str "session-library-" index)}
             [:div {:data-testid (str "session-library-entry-" index)
                    :style {:border-bottom "1px solid var(--color-line-soft)"
                            :padding "8px 0"}}
              [:div
               [:span {:style {:margin-right 8}}
                (str "#" (inc index))]
               [:strong (:name entry)]
               [:span {:style {:margin-left 8
                               :color "var(--color-ink-muted)"}}
                (str (count (:tabs entry)) " tabs")]]
              [:p {:style {:margin "4px 0"}}
               (or (:description entry) "")]
              [:div {:style {:display "flex"
                             :gap 8}}
               [:button {:type "button"
                         :on-click (fn [_] (load-session-entry! entry)) :class "ui-button"}
                "Load"]
               [:button {:type "button"
                         :on-click (fn [_] (delete-session-entry! entry)) :class "ui-button"}
                "Delete"]]])
           [:p "No saved sessions yet."])])})))

