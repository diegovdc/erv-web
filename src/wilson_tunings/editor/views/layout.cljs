(ns wilson-tunings.editor.views.layout
  (:require
   [wilson-tunings.editor.actions
    :refer
    [add-tab! close-meru-favorites! close-scale-archive! delete-current-tab! open-export-modal!
     open-generator-picker! open-scale-save-dialog! open-session-save-dialog! switch-tab!
     send-scale-to-surge! toggle-custom-edge! use-meru-ring! use-scale-archive-scale!]]
   [wilson-tunings.editor.views.generator
    :refer
    [generator-block generator-modal scale-ratios-panel]]
   [wilson-tunings.editor.views.steps
    :refer
    [add-step-button add-step-modal transformation-step]]
   [wilson-tunings.editor.views.export
    :refer
    [export-modal]]
   [wilson-tunings.editor.views.library
    :refer
    [scale-library-modal scale-save-modal session-library-modal session-save-modal]]
   [wilson-tunings.editor.views.share
    :refer
    [share-modal]]
   [clojure.string :as str]
   [re-frame.core :as rf]
   [wilson-tunings.editor.model :as model]
   [wilson-tunings.editor.visualizer-panel :as visualizer-panel]
   [wilson-tunings.meru-picker :as meru-picker]
   [wilson-tunings.player :as player]
   [wilson-tunings.scale-archive :as scale-archive]
   [wilson-tunings.site-icon :as site-icon]
   [wilson-tunings.surge-bridge :as surge-bridge]
   [wilson-tunings.editor.subs]
   [wilson-tunings.i18n :refer [tr]]))

(def ^:private editor-state (rf/subscribe [:editor/document]))

(defn stairs-icon
  []
  [:svg {:viewBox "0 0 24 24"
         :width 24
         :height 24
         :aria-hidden "true"}
   [:path {:d "M15,5V9H11V13H7V17H3V20H10V16H14V12H18V8H22V5H15Z"
           :fill "currentColor"}]])


(defn stairs-button
  []
  [:button {:type "button"
            :aria-label (tr :editor.layout.stairs.aria)
            :title (tr :editor.layout.stairs.title)
            :on-click (fn [_]
                        (rf/dispatch [:editor/toggle-scale-panel]))
            :style {:padding 4
                    :border "none"
                    :background "none"
                    :cursor "pointer"
                    :color "var(--color-ink)"} :class "ui-icon-button"}
   [stairs-icon]])

(defn surge-send-panel
  []
  (let [{:keys [state message]} @surge-bridge/status
        scale-data (:scale-data @editor-state)
        has-scale? (boolean (seq (:scale scale-data)))
        busy? (contains? #{:connecting :sending} state)]
    [:div {:data-testid "editor-surge-panel"
           :style {:margin-top 8
                   :padding-top 8
                   :border-top "1px solid var(--color-line-soft)"}}
     [:div {:style {:font-weight 600
                    :font-size "var(--text-xs)"
                    :margin-bottom 4}}
      (tr :editor.surge.title)]
     [:button {:type "button"
               :data-testid "editor-send-to-surge"
               :disabled (or (not has-scale?) busy?)
               :on-click (fn [_] (send-scale-to-surge!))
               :style {:width "100%"
                       :padding "6px 8px"
                       :text-align "left"
                       :cursor (if (and has-scale? (not busy?))
                                 "pointer"
                                 "default")
                       :opacity (if (and has-scale? (not busy?)) 1 0.5)}
               :class "ui-button"}
      (case state
        :connecting (tr :editor.surge.connecting)
        :sending (tr :editor.surge.sending)
        (tr :editor.surge.send))]
     [:p {:style {:font-size "var(--text-2xs)"
                  :color (if (= state :error)
                           "var(--color-danger)"
                           "var(--color-ink-muted)")
                  :margin "4px 0 0"}}
      (or message (tr :editor.surge.help))]]))


(defn session-header
  []
  (let [session @(rf/subscribe [:editor/session])
        tabs (vec (or @(rf/subscribe [:editor/tabs]) []))
        active-tab-id @(rf/subscribe [:editor/active-tab-id])
        name (or (:name @editor-state) "")
        tab-count (count tabs)]
    [:div {:data-testid "editor-session-header"
           :style {:display "flex"
                   :gap 12
                   :align-items "flex-start"
                   :margin-bottom 8}}
     [site-icon/home-link]
     [:div {:style {:display "flex"
                    :gap 12
                    :flex-wrap "wrap"
                    :align-items "flex-end"
                    :flex "1 1 auto"}}
     [:div {:style {:display "flex"
                    :gap 4
                    :flex-wrap "wrap"
                    :align-items "center"
                    :flex "0 0 auto"}}
      [:div {:role "tablist"
             :aria-label (tr :editor.tabs.list-aria)
             :data-testid "scale-tabs"
             :style {:display "flex"
                     :gap 4
                     :flex-wrap "wrap"}}
       (for [[index tab] (map-indexed vector tabs)]
         (let [active? (= (:id tab) active-tab-id)]
           ^{:key (:id tab)}
           [:button {:type "button"
                     :role "tab"
                     :title (tr :editor.tabs.switch {:number (inc index)})
                     :aria-selected active?
                     :on-click (fn [_] (switch-tab! (:id tab)))
                     :class (str "ui-tab"
                                 (when active? " ui-tab--active")
                                 " ui-tab--cycle ui-tab--cycle-"
                                 (inc (mod index 6)))
                     :style {:min-width 28
                             :padding "4px 8px"}}
            (str (inc index))]))]
      [:button {:type "button"
                :title (tr :editor.tabs.add)
                :on-click (fn [_] (add-tab!))
                :class "ui-button"
                :style {:padding "4px 8px"
                        :cursor "pointer"}}
       "+"]
      [:button {:type "button"
                :disabled (<= tab-count 1)
                :on-click (fn [_] (delete-current-tab!))
                :class "ui-button"
                :style {:padding "4px 8px"
                        :cursor (if (<= tab-count 1) "default" "pointer")
                        :opacity (if (<= tab-count 1) 0.5 1)}}
       (tr :editor.tabs.delete)]]
     [:div {:style {:display "flex"
                    :gap 4
                    :align-items "flex-end"
                    :flex "1 1 260px"}}
      [:label {:style {:flex "1"
                       :min-width 0
                       :display "flex"
                       :flex-direction "column"
                       :gap 2}}
       [:span {:style {:font-size "var(--text-xs)"}} (tr :editor.scale.name)]
       [:input {:type "text"
                 :value name
                 :data-testid "scale-name"
                 :on-change (fn [event]
                             (rf/dispatch
                              [:editor/set-name
                               (.. event -target -value)]))
                :style {:width "100%"
                        :box-sizing "border-box"
                        :padding "4px 6px"} :class "ui-input w-auto"}]]
      [:button {:type "button"
                :disabled (str/blank? name)
                :title (if (str/blank? name)
                         (tr :editor.scale.name-required-title)
                         (tr :editor.scale.save-title))
                :on-click (fn [_] (open-scale-save-dialog!))
                :style {:padding "4px 6px"
                        :cursor (if (str/blank? name) "default" "pointer")
                        :opacity (if (str/blank? name) 0.5 1)} :class "ui-button"}
       (tr :editor.scale.save-to-library)]]
     [:div {:style {:display "flex"
                    :gap 4
                    :flex-wrap "wrap"
                    :align-items "center"
                    :flex "0 0 auto"}}
      [:button {:type "button"
                :on-click (fn [_] (rf/dispatch [:editor/open-scale-explorer])) :class "ui-button"}
       (tr :editor.scale.library)]
      [:button {:type "button"
                :on-click (fn [_] (open-session-save-dialog! session)) :class "ui-button"}
       (tr :editor.session.save)]
      [:button {:type "button"
                :on-click (fn [_] (rf/dispatch [:editor/open-session-library])) :class "ui-button"}
       (tr :editor.session.library)]
      [:button {:type "button"
                :on-click (fn [_] (rf/dispatch [:editor/open-share-dialog])) :class "ui-button"}
       (tr :editor.share.title)]]]]))


(defn editor-layout
  []
  (let [state @editor-state
        tab-ui @(rf/subscribe [:editor/active-ui])
        visualizer-theme @(rf/subscribe [:theme/visualizer])
        steps (:steps state)]
    [:div
     [:div {:style {:padding "16px 80px 0 16px"
                    :box-sizing "border-box"}}
      [session-header]]
     [:div {:style {:display "flex"
                    :gap 16
                    :align-items "flex-start"
                    :padding "8px 16px 16px"
                    :min-height "100vh"
                    :box-sizing "border-box"}}
      [visualizer-panel/visualizer-panel
       {:scale-data (:scale-data state)
        :selected-visualizer (:visualizer state)
        :coords-mode (:lattice/coords-mode state)
        :custom-edges (:lattice/custom-edges state)
        :hide-virtual-node-labels?
        (:lattice/hide-virtual-node-labels? state)
        :source-tuning? (:visualizer/source-tuning? state)
        :visualizer-theme visualizer-theme
        :on-visualizer-change (fn [visualizer]
                                (rf/dispatch
                                 [:editor/set-visualizer visualizer]))
        :on-coords-mode-change (fn [mode]
                                 (rf/dispatch
                                  [:editor/set-coords-mode mode]))
        :on-source-tuning-change (fn [enabled?]
                                   (rf/dispatch
                                    [:editor/set-source-tuning enabled?]))
        :on-hide-virtual-node-labels-change
        (fn [hidden?]
          (rf/dispatch
           [:editor/set-hide-virtual-node-labels hidden?]))
        :on-toggle-custom-edge toggle-custom-edge!
        :on-open-generator open-generator-picker!}]
      (when (:scale-panel-open? tab-ui)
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
           (model/step-input-scale state index)
           (= (:id step) (:open-item tab-ui))])]
       [add-step-button]
       [:button {:type "button"
                 :disabled (not (seq (:scale (:scale-data state))))
                 :on-click (fn [_] (open-export-modal!))
                 :style {:width "100%"
                         :margin-top 8
                         :padding "6px 8px"
                         :border "1px solid var(--color-line)"
                         :background "var(--color-surface)"
                         :cursor (if (seq (:scale (:scale-data state)))
                                   "pointer"
                                   "default")
                         :opacity (if (seq (:scale (:scale-data state)))
                                    1
                                    0.5)
                         :text-align "left"} :class "ui-button"}
        (tr :editor.export.title)]
       [surge-send-panel]
       [:div {:style {:margin-top "auto"
                      :align-self "flex-end"
                      :padding-top 16}}
        [stairs-button]]]]
     [generator-modal]
     [add-step-modal]
     [export-modal]
     [scale-save-modal]
     [scale-library-modal]
     [session-save-modal]
     [session-library-modal]
     [share-modal]
    (when (:meru-favorites-open? tab-ui)
       [meru-picker/picker
        {:on-close close-meru-favorites!
         :on-choose use-meru-ring!
         :on-test-note player/play-test-note!}])
    (when (:scale-archive-open? tab-ui)
      [scale-archive/picker
       {:on-close close-scale-archive!
        :on-choose use-scale-archive-scale!
        :on-test-note player/play-test-note!}])]))
