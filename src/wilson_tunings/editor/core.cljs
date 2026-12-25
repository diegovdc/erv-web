(ns wilson-tunings.editor.core
  (:require
   [wilson-tunings.editor.actions
    :refer
    [add-cross-set! add-normalize-step! add-step! add-tab! close-add-step-modal! close-export-modal!
     close-generator-modal! close-meru-favorites! close-scale-archive! commit-scale-archive-scale!
     delete-current-tab! delete-scale-entry! delete-session-entry! export-collection-edn!
     export-collection-json! export-collection-zip! export-scale! load-scale-entry!
     load-session-entry! open-add-step-modal! open-export-modal! open-generator-picker!
     open-scale-save-dialog! open-session-save-dialog! preview-scale! remove-cross-set!
     set-cps-input! set-cross-set-ratio! set-edo-divisions! set-edo-period! set-export-field!
     set-extra-generator-input! set-generator-rotation! set-ratio-mos-input! set-ratio-mos-selection!
     set-step-degrees! set-step-degrees-rotation! set-step-generator!
     set-step-marwa-permutation-index! set-step-marwa-sequence-index! set-step-normalize-custom!
     set-step-normalize-degree! set-step-normalize-mode! set-step-notes! set-step-pattern!
     set-step-remove-unisons! set-step-rotation! set-step-submos-index! set-step-submos-type!
     set-step-workflow! submit-scale-save-dialog! submit-session-save-dialog! switch-tab!
     toggle-custom-edge! toggle-open-item! use-cps-scale! use-cross-set-scale!
     use-custom-ratios-scale! use-diamond-scale! use-edo-scale! use-meru-ring! use-ratio-mos-scale!
     use-scale-archive-scale! use-tritriadic-scale!]]
   [wilson-tunings.editor.presentation
    :refer
    [add-step-options generator-rotation generator-state normalize-note-label pattern-label
     ratio-entry-text selected-summary step-header-summary step-summary transform-type-label]]
   [clojure.string :as str]
   [re-frame.core :as rf]
   [reagent.core :as r]
   [wilson-tunings.editor.generators :as generators]
   [wilson-tunings.editor.model :as model]
   [wilson-tunings.editor.subs]
   [wilson-tunings.editor.visualizer-panel :as visualizer-panel]
   [wilson-tunings.meru-catalog.core :as meru]
   [wilson-tunings.meru-picker :as meru-picker]
   [wilson-tunings.modal :as modal]
   [wilson-tunings.mos-inputs :as mos-inputs]
   [wilson-tunings.lattice :as lattice-config]
   [wilson-tunings.player :as player]
   [wilson-tunings.scale-archive :as scale-archive]
   [wilson-tunings.scale-explorer :as scale-explorer]
   [wilson-tunings.utils :refer [format]]))

(def editor-state (rf/subscribe [:editor/document]))

(defn- generator-rotation-control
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
                                value))))}]]))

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
          [:div {:data-testid "scale-ratios-entry"}
           (ratio-entry-text index note)])
        [:span {:style {:color "#666"}} "No scale selected."])]]))

(defn- generator-block
  []
  (let [state @editor-state
        tab-ui @(rf/subscribe [:editor/active-ui])
        open? (= :generator (:open-item tab-ui))]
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
                                 (rf/dispatch
                                  [:editor/set-generator-type
                                   (keyword
                                    (.. event -target -value))]))}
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
                   :on-click (fn [_] (open-generator-picker!))}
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

(defn- workflow-controls
  [step]
  (let [id (:id step)
        workflow (:workflow step)
        patterns (:patterns step)
        pattern-index (:pattern-index step)
        submos-types (->> (:submos step)
                          (map :type)
                          distinct
                          (sort-by #(case % :secondary 0 :traverse 1 2))
                          vec)
        submos-options (vec (model/step-submos-of-type step))
        submos-index (:submos-index step)
        sequences (:marwa-sequences step)
        sequence-index (:marwa-sequence-index step)
        permutations (:marwa-permutations step)
        permutation-index (:marwa-permutation-index step)]
    [:div
     [:label [:span "Workflow"]
      [:select {:style {:display "block"
                        :width "100%"}
                :value (name workflow)
                :on-change (fn [event]
                             (set-step-workflow!
                              id
                              (keyword
                               (.. event -target -value))))}
       [:option {:value "mos"} "MOS"]
       [:option {:value "submos"} "SubMOS"]
       [:option {:value "marwa"} "Marwa"]]]
     [:label [:span (if (= workflow :mos) "MOS pattern" "Parent MOS")]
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
     (when (= workflow :submos)
       [:div
        (if (seq submos-types)
          [:label [:span "SubMOS type"]
           [:select {:style {:display "block"
                             :width "100%"}
                     :value (name (:submos-type step))
                     :on-change (fn [event]
                                  (set-step-submos-type!
                                   id
                                   (keyword
                                    (.. event -target -value))))}
            (for [type submos-types]
              ^{:key type}
              [:option {:value (name type)}
               (case type
                 :secondary "Secondary MOS"
                 :traverse "Traverse MOS"
                 (name type))])]]
          [:p {:style {:font-size 12 :color "#666"}}
           "Choose a parent MOS and generator to search SubMOS."])
        (when (seq submos-options)
          [:label [:span "SubMOS"]
           [:select {:style {:display "block"
                             :width "100%"}
                     :disabled (empty? submos-options)
                     :value (if (some? submos-index)
                              (str submos-index)
                              "")
                     :on-change (fn [event]
                                  (let [value (.. event -target -value)]
                                    (set-step-submos-index!
                                     id
                                     (when (seq value)
                                       (js/parseInt value 10)))))}
            [:option {:value ""} "Select a subMOS"]
            (for [[index option] (map-indexed vector submos-options)]
              ^{:key index}
              [:option {:value (str index)}
               (format "%d notes · [%s]"
                       (count (:mos option))
                       (str/join " " (:mos option)))])]])])
     (when (= workflow :marwa)
       [:div
        [:label [:span "Generator sequence"]
         [:select {:style {:display "block"
                           :width "100%"}
                   :disabled (empty? sequences)
                   :value (if (some? sequence-index)
                            (str sequence-index)
                            "")
                   :on-change (fn [event]
                                (let [value (.. event -target -value)]
                                  (set-step-marwa-sequence-index!
                                   id
                                   (when (seq value)
                                     (js/parseInt value 10)))))}
          [:option {:value ""}
           (if (empty? sequences)
             "No generator sequences"
             "Select a generator sequence")]
          (for [[index sequence-data] (map-indexed vector sequences)]
            ^{:key index}
            [:option {:value (str index)}
             (format "%s · [%s]"
                     (:generator sequence-data)
                     (str/join " " (:sequence sequence-data)))])]]
        [:label [:span "Permutation"]
         [:select {:style {:display "block"
                           :width "100%"}
                   :disabled (empty? permutations)
                   :value (if (some? permutation-index)
                            (str permutation-index)
                            "")
                   :on-change (fn [event]
                                (let [value (.. event -target -value)]
                                  (set-step-marwa-permutation-index!
                                   id
                                   (when (seq value)
                                     (js/parseInt value 10)))))}
          [:option {:value ""}
           (if (empty? permutations)
             "Select a generator sequence first"
             "Select a permutation")]
          (for [[index option] (map-indexed vector permutations)]
            ^{:key index}
            [:option {:value (str index)}
             (if (:original? option)
               (format "Original · [%s]"
                       (str/join " " (:scale option)))
               (format "Permutation %d · [%s]"
                       index
                       (str/join " " (:scale option))))])]]
        [:label [:span "Remove unisons"]
         [:input {:type "checkbox"
                  :checked (:remove-unisons? step)
                  :on-change (fn [event]
                               (set-step-remove-unisons!
                                id
                                (.. event -target -checked)))}]]])]))

(defn- mos-step-controls
  [step input-scale]
  (let [id (:id step)
        period (some-> input-scale :scale count)]
    [:div
     [:div {:class "wt__mos-form"}
      [mos-inputs/inputs
       {:period period
        :generator (:generator step)
        :on-generator-change (fn [value]
                               (set-step-generator! id value))
        :period-read-only? true
        :period-help " (scale size from the previous step)"
        :nil-on-empty-generator? true}]]
     [workflow-controls step]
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
     [:label {:style {:display "block" :margin-top 8}}
      [:span "Rotate degrees"]
      [:input {:type "number"
               :title "Cyclically rotate the selected degree pattern before applying it"
               :style {:display "block"
                       :width "100%"}
               :value (:degrees-rotation step)
               :on-change (fn [event]
                            (let [rotation (js/parseInt
                                            (.. event -target -value)
                                            10)]
                              (set-step-degrees-rotation!
                               id
                               (if (js/Number.isNaN rotation)
                                0
                                rotation))))}]]]))

(defn- add-notes-step-controls
  [step]
  (let [id (:id step)]
    [:div
     [:label [:span "Notes"]
      [:textarea {:rows 3
                  :placeholder "3/2, 700c"
                  :style {:display "block"
                          :width "100%"
                          :box-sizing "border-box"
                          :font-family "inherit"}
                  :value (:notes step)
                  :on-change (fn [event]
                               (set-step-notes!
                                id
                                (.. event -target -value)))}]]
     [:p {:style {:margin "4px 0 0"
                  :font-size 12
                  :color "#666"}}
      "One or more notes separated by commas, spaces, or newlines. Use ratios/floats or cents like 700c."]]))

(defn- degree-step-controls
  [step hint]
  (let [id (:id step)]
    [:div
     [:label [:span "Degrees"]
      [:input {:type "text"
               :placeholder "1, 3, 5"
               :style {:display "block"
                       :width "100%"}
               :value (:degrees step)
               :on-change (fn [event]
                            (set-step-degrees!
                             id
                             (.. event -target -value)))}]]
     [:p {:style {:margin "4px 0 0"
                  :font-size 12
                  :color "#666"}}
      hint]]))

(defn- normalize-step-controls
  [step input-scale]
  (let [id (:id step)
        mode (:normalize-mode step)
        value (if (= mode :custom)
                "custom"
                (if (some? (:normalize-degree step))
                  (str (:normalize-degree step))
                  ""))]
    [:div
     [:label [:span "Note to normalize"]
      [:select {:style {:display "block"
                        :width "100%"}
                :value value
                :on-change (fn [event]
                             (let [selected (.. event -target -value)]
                               (cond
                                 (= selected "custom")
                                 (set-step-normalize-mode! id :custom)

                                 (seq selected)
                                 (set-step-normalize-degree!
                                  id
                                  (js/parseInt selected 10))

                                 :else
                                 (set-step-normalize-degree! id nil))))}
       [:option {:value ""} "Select a note"]
       (for [[index note] (map-indexed vector (:scale input-scale))]
         ^{:key index}
         [:option {:value (str index)}
          (normalize-note-label index note)])
       [:option {:value "custom"} "Custom ratio or cents"]]]
     (when (= mode :custom)
       [:label {:style {:display "block" :margin-top 8}}
        [:span "Custom ratio or cents"]
        [:input {:type "text"
                 :placeholder "3/2 or 700c"
                 :style {:display "block"
                         :width "100%"}
                 :value (:normalize-custom step)
                 :on-change (fn [event]
                              (set-step-normalize-custom!
                               id
                               (.. event -target -value)))}]])]))

(defn- step-controls
  [step input-scale]
  (case (model/step-type step)
    :mos [mos-step-controls step input-scale]
    :add-notes [add-notes-step-controls step]
    :select-degrees [degree-step-controls
                     step
                     "Degree numbers to keep, separated by commas or spaces."]
    :remove-degrees [degree-step-controls
                     step
                     "Degree numbers to remove, separated by commas or spaces."]
    :invert-scale
    [:p {:style {:margin 0
                 :font-size 12
                 :color "#666"}}
     "Reflects each note by its reciprocal within the scale period."]
    :normalize-scale [normalize-step-controls step input-scale]
    nil))

(defn- transformation-step
  [step input-scale open?]
  (let [id (:id step)]
    [:div {:id (str "editor-step-" id)
           :style {:border "1px solid #999"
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
        [:div {:style {:font-weight 600}}
         (transform-type-label (model/step-type step))]
        [:div {:style {:font-size 12
                       :color "#555"
                       :margin-top 4}}
         (step-header-summary step input-scale)]]
       [:span (if open? "▾" "▸")]]
      [:button {:type "button"
                :on-click (fn [_] (rf/dispatch [:editor/remove-step id]))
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
         [:span "Transformation type"]
         [:strong (transform-type-label (model/step-type step))]
         [:button {:type "button"
                   :on-click (fn [_] (rf/dispatch [:editor/apply-step id]))}
          "Transform"]]
        (step-controls step input-scale)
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
         [:div (step-summary step input-scale)]]
        (when (:error step)
          [:p {:style {:color "red"
                       :font-size 12}}
           (:error step)])])]))

(defn- add-step-button
  []
  (let [state @editor-state
        enabled? (model/add-step-enabled? state)]
    [:button {:type "button"
              :disabled (not enabled?)
              :on-click (fn [_] (open-add-step-modal!))
              :title (cond
                       enabled? "Add a transformation step"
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
                        (rf/dispatch [:editor/toggle-scale-panel]))
            :style {:padding 4
                    :border "none"
                    :background "none"
                    :cursor "pointer"
                    :color "#111"}}
   [stairs-icon]])

(defn- generator-modal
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

(defn- add-step-option-button
  [{:keys [type label description]}]
  [:button {:type "button"
            :aria-label label
            :on-click (fn [_] (add-step! type))
            :style {:text-align "left"
                    :padding "8px 10px"
                    :border "1px solid #bbb"
                    :background "#fff"
                    :cursor "pointer"
                    :font-family "inherit"}}
   [:div {:style {:font-weight 600}} label]
   [:div {:style {:font-size 12
                  :color "#666"
                  :margin-top 2}}
    description]])

(defn- add-step-modal
  []
  (let [tab-ui @(rf/subscribe [:editor/active-ui])]
    (modal/modal
     {:open? (:add-step-modal-open? tab-ui)
      :close-fn close-add-step-modal!
      :max-width "520px"
      :z-index 1200
      :stop-propagation? true
      :children
      (when (:add-step-modal-open? tab-ui)
        [:div
         [:h2 {:style {:margin-top 0}} "Add transformation step"]
         [:p {:style {:font-size 13 :color "#555"}}
          "Choose the type of transformation to add."]
         [:div {:style {:display "flex"
                        :flex-direction "column"
                        :gap 6}}
          (for [option add-step-options]
            ^{:key (:type option)}
            [add-step-option-button option])]])})))

(defn- export-modal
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
         [:h2 {:style {:margin-top 0}} "Export scale"]
         [:label [:span "Format"]
          [:select {:style {:display "block"
                            :width "100%"}
                    :value (if format (name format) "scl")
                    :on-change (fn [event]
                                 (rf/dispatch
                                  [:editor/set-export-format
                                   (keyword
                                    (.. event -target -value))]))}
           [:option {:value "scl"} "Scala .scl"]
           [:option {:value "scl-kbm"} "Scala .scl + .kbm"]]]
         [:label {:style {:display "block" :margin-top 8}}
          [:span "SCL name"]
          [:input {:type "text"
                   :style {:display "block"
                           :width "100%"}
                   :value (:name export-data)
                   :on-change (fn [event]
                                (set-export-field!
                                 :name
                                 (.. event -target -value)))}]]
         [:label {:style {:display "block" :margin-top 8}}
          [:span "Description"]
          [:textarea {:rows 4
                      :style {:display "block"
                              :width "100%"
                              :box-sizing "border-box"
                              :font-family "inherit"}
                      :value (:description export-data)
                      :on-change (fn [event]
                                   (set-export-field!
                                    :description
                                    (.. event -target -value)))}]]
         (when (= format :scl-kbm)
           [:div
            [:p {:style {:font-size 12
                         :color "#555"
                         :margin "12px 0 4px"}}
             "KBM options"]
            [:label [:span "Middle/reference note (MIDI)"]
             [:input {:type "number"
                      :min 0
                      :max 127
                      :style {:display "block"
                              :width "100%"}
                      :value (:kbm-middle-note export-data)
                      :on-change (fn [event]
                                   (set-export-field!
                                    :kbm-middle-note
                                    (.. event -target -value)))}]]
            [:label {:style {:display "block" :margin-top 8}}
             [:span "Reference frequency (Hz)"]
             [:input {:type "number"
                      :min 0
                      :step "any"
                      :style {:display "block"
                              :width "100%"}
                      :value (:kbm-frequency export-data)
                      :on-change (fn [event]
                                   (set-export-field!
                                    :kbm-frequency
                                    (.. event -target -value)))}]]
            [:label {:style {:display "block" :margin-top 8}}
             [:span "Mapping degrees"]
             [:input {:type "text"
                      :style {:display "block"
                              :width "100%"}
                      :value (:kbm-degrees export-data)
                      :on-change (fn [event]
                                   (set-export-field!
                                    :kbm-degrees
                                    (.. event -target -value)))}]]
            [:p {:style {:font-size 12
                         :color "#555"
                         :margin "4px 0 0"}}
             "Degrees are indices into the supertuning. The .kbm maps only the final scale's degrees."]])
         (when (:warning export-data)
           [:div {:role "alert"
                  :style {:margin-top 12
                          :padding 8
                          :border "1px solid #d99"
                          :background "#fff6f6"}}
            [:p {:style {:margin "0 0 8px"}}
             (:warning export-data)]
            [:button {:type "button"
                      :on-click (fn [_] (add-normalize-step!))}
             "Add normalize step"]])
         (when (:error export-data)
           [:p {:role "alert"
                :style {:color "red"}}
            (:error export-data)])
         [:div {:style {:margin-top 12}}
          [:button {:type "button"
                    :on-click (fn [_] (export-scale!))}
           (if (= format :scl-kbm)
             "Download .scl + .kbm"
             "Download .scl")]]])})))

(defn- session-header
  []
  (let [session @(rf/subscribe [:editor/session])
        tabs (vec (or @(rf/subscribe [:editor/tabs]) []))
        active-tab-id @(rf/subscribe [:editor/active-tab-id])
        name (or (:name @editor-state) "")
        tab-count (count tabs)]
    [:div {:style {:display "flex"
                   :gap 12
                   :flex-wrap "wrap"
                   :align-items "flex-end"
                   :margin-bottom 8}}
     [:div {:style {:display "flex"
                    :gap 4
                    :flex-wrap "wrap"
                    :align-items "center"
                    :flex "0 0 auto"}}
      [:div {:role "tablist"
             :aria-label "Scale tabs"
             :data-testid "scale-tabs"
             :style {:display "flex"
                     :gap 4
                     :flex-wrap "wrap"}}
       (for [[index tab] (map-indexed vector tabs)]
         (let [active? (= (:id tab) active-tab-id)]
           ^{:key (:id tab)}
           [:button {:type "button"
                     :role "tab"
                     :title (str "Switch to tab " (inc index))
                     :aria-selected active?
                     :on-click (fn [_] (switch-tab! (:id tab)))
                     :style {:min-width 28
                             :padding "4px 8px"
                             :border "1px solid #999"
                             :background (if active? "#333" "#fff")
                             :color (if active? "#fff" "#333")
                             :cursor "pointer"}}
            (str (inc index))]))]
      [:button {:type "button"
                :title "Add tab"
                :on-click (fn [_] (add-tab!))
                :style {:padding "4px 8px"
                        :cursor "pointer"}}
       "+"]
      [:button {:type "button"
                :disabled (<= tab-count 1)
                :on-click (fn [_] (delete-current-tab!))
                :style {:padding "4px 8px"
                        :cursor (if (<= tab-count 1) "default" "pointer")
                        :opacity (if (<= tab-count 1) 0.5 1)}}
       "Delete tab"]]
     [:div {:style {:display "flex"
                    :gap 4
                    :align-items "flex-end"
                    :flex "1 1 260px"}}
      [:label {:style {:flex "1"
                       :min-width 0
                       :display "flex"
                       :flex-direction "column"
                       :gap 2}}
       [:span {:style {:font-size 12}} "Scale name"]
       [:input {:type "text"
                 :value name
                 :data-testid "scale-name"
                 :on-change (fn [event]
                             (rf/dispatch
                              [:editor/set-name
                               (.. event -target -value)]))
                :style {:width "100%"
                        :box-sizing "border-box"
                        :padding "4px 6px"}}]]
      [:button {:type "button"
                :disabled (str/blank? name)
                :title (if (str/blank? name)
                         "Enter a scale name first"
                         "Save this scale to the library")
                :on-click (fn [_] (open-scale-save-dialog!))
                :style {:padding "4px 6px"
                        :cursor (if (str/blank? name) "default" "pointer")
                        :opacity (if (str/blank? name) 0.5 1)}}
       "Save to library"]]
     [:div {:style {:display "flex"
                    :gap 4
                    :flex-wrap "wrap"
                    :align-items "center"
                    :flex "0 0 auto"}}
      [:button {:type "button"
                :on-click (fn [_] (rf/dispatch [:editor/open-scale-explorer]))}
       "Scale library"]
      [:button {:type "button"
                :on-click (fn [_] (open-session-save-dialog! session))}
       "Save session"]
      [:button {:type "button"
                :on-click (fn [_] (rf/dispatch [:editor/open-session-library]))}
       "Session library"]
      [:button {:type "button"
                :on-click (fn [_] (rf/dispatch [:editor/open-share-dialog]))}
       "Share"]]]))

(defn- scale-save-modal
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
                                          dialog library))}
             "Replace"]
            [:button {:type "button"
                      :on-click (fn [_] (rf/dispatch
                                         [:editor/close-scale-save-dialog]))}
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
                                       (.. event -target -value)]))}]]
           (when (:error dialog)
             [:p {:role "alert"
                  :style {:color "red"}}
              (:error dialog)])
           [:div {:style {:display "flex"
                          :gap 8
                          :justify-content "flex-end"
                          :margin-top 12}}
            [:button {:type "button"
                      :on-click (fn [_] (submit-scale-save-dialog!
                                          dialog library))}
             "Save"]
            [:button {:type "button"
                      :on-click (fn [_] (rf/dispatch
                                         [:editor/close-scale-save-dialog]))}
             "Cancel"]]]))})))

(defn- scale-library-modal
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
                      :font-size 12
                      :color "#666"}}
          "Browse your saved scales."]
         (if (seq entries)
           [:div
            [:div {:data-testid "scale-explorer-export"
                   :style {:margin-bottom 12
                           :padding-bottom 12
                           :border-bottom "1px solid #ddd"}}
             [:h3 {:style {:margin "0 0 4px"
                           :font-size 14}}
              "Export collection"]
             [:p {:style {:margin "0 0 8px"
                          :font-size 12
                          :color "#666"}}
              "Download all saved scales, regardless of the filters above."]
             [:div {:style {:display "flex"
                            :gap 8
                            :flex-wrap "wrap"}}
                      [:button {:type "button"
                                :data-testid "scale-explorer-export-edn"
                                :on-click (fn [_] (export-collection-edn!
                                                   entries))}
               "Export collection as EDN"]
                      [:button {:type "button"
                                :data-testid "scale-explorer-export-json"
                                :on-click (fn [_] (export-collection-json!
                                                   entries))}
               "Export collection as JSON"]
                      [:button {:type "button"
                                :data-testid "scale-explorer-export-zip"
                                :on-click (fn [_] (export-collection-zip!
                                                   entries))}
               "Download collection as .scl + .kbm zip"]]
             (when status
               [:p {:role "status"
                    :data-testid "scale-explorer-export-status"
                    :style {:margin "8px 0 0"
                            :font-size 12
                            :color "#555"}}
                status])]
            [:div {:style {:display "flex"
                           :gap 8
                           :flex-wrap "wrap"
                           :align-items "flex-end"
                           :margin-bottom 8}}
             [:label {:style {:display "flex"
                              :flex-direction "column"
                              :gap 2
                              :font-size 12}}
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
                                      (.. event -target -value)]))}]]
             [:label {:style {:display "flex"
                              :flex-direction "column"
                              :gap 2
                              :font-size 12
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
                                      (.. event -target -value)]))}]]
             [:div {:style {:display "flex"
                            :flex-direction "column"
                            :gap 2
                            :font-size 12}}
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
                                         :any)]))}
               [:option {:value "any"} "Any"]
               [:option {:value "true"} "Rational"]
               [:option {:value "false"} "Non-rational"]]]
             [:span {:data-testid "scale-explorer-count"
                     :style {:font-size 12
                             :color "#666"
                             :padding-bottom 4}}
              (str (count filtered)
                   " matching scale"
                   (when (not= 1 (count filtered)) "s"))]]
            (if (seq filtered)
              (for [[index entry] (map-indexed vector page-entries)]
                ^{:key (str "scale-library-" index)}
                [:div {:data-testid (str "scale-library-entry-" index)
                       :style {:border-bottom "1px solid #ddd"
                               :padding "8px 0"}}
                 [:div
                  [:span {:style {:margin-right 8}}
                   (str "#"
                        (inc (+ (* page scale-explorer/page-size)
                                index)))]
                  [:strong (:name entry)]
                  [:span {:style {:margin-left 8
                                  :color "#666"}}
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
                            :on-click (fn [_] (load-scale-entry! entry))}
                   "Load"]
                  [:button {:type "button"
                            :on-click (fn [_] (delete-scale-entry! entry))}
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
                                       (max 0 (dec page))]))}
                "Previous"]
               [:span (str "Page " (inc page) " of " page-count)]
               [:button {:type "button"
                         :disabled (>= page (dec page-count))
                         :on-click (fn [_]
                                     (rf/dispatch
                                      [:editor/set-scale-explorer-page
                                       (min (dec page-count)
                                            (inc page))]))}
                "Next"]])]
           [:p "No saved scales yet."])])})))

(defn- session-save-modal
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
                                          dialog library))}
             "Replace"]
            [:button {:type "button"
                      :on-click (fn [_] (rf/dispatch
                                         [:editor/close-session-save-dialog]))}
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
                                    (.. event -target -value)]))}]]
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
                                       (.. event -target -value)]))}]]
           (when (:error dialog)
             [:p {:role "alert"
                  :style {:color "red"}}
              (:error dialog)])
           [:div {:style {:display "flex"
                          :gap 8
                          :justify-content "flex-end"
                          :margin-top 12}}
            [:button {:type "button"
                      :on-click (fn [_] (submit-session-save-dialog!
                                          dialog library))}
             "Save"]
            [:button {:type "button"
                      :on-click (fn [_] (rf/dispatch
                                         [:editor/close-session-save-dialog]))}
             "Cancel"]]]))})))

(defn- session-library-modal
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
                    :style {:border-bottom "1px solid #ddd"
                            :padding "8px 0"}}
              [:div
               [:span {:style {:margin-right 8}}
                (str "#" (inc index))]
               [:strong (:name entry)]
               [:span {:style {:margin-left 8
                               :color "#666"}}
                (str (count (:tabs entry)) " tabs")]]
              [:p {:style {:margin "4px 0"}}
               (or (:description entry) "")]
              [:div {:style {:display "flex"
                             :gap 8}}
               [:button {:type "button"
                         :on-click (fn [_] (load-session-entry! entry))}
                "Load"]
               [:button {:type "button"
                         :on-click (fn [_] (delete-session-entry! entry))}
                "Delete"]]])
           [:p "No saved sessions yet."])])})))

(defn- share-link-block
  [kind title button-label copy-label link-label]
  (let [{:keys [loading? url error]}
        (get @(rf/subscribe [:editor/share-requests]) kind)]
    [:div {:style {:margin-top 16}}
     [:h3 {:style {:margin "0 0 6px"}} title]
     [:button {:type "button"
               :disabled (boolean loading?)
               :on-click (fn [_]
                           (rf/dispatch
                            [:editor/generate-share-link kind]))}
      button-label]
     (when loading?
       [:p {:style {:color "#666"}} "Generating link..."])
     (when error
       [:p {:role "alert"
            :style {:color "red"}}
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
                          :margin-top 4}}]]
        [:button {:type "button"
                  :on-click (fn [_]
                              (rf/dispatch [:editor/copy-text url]))}
         copy-label]])]))

(defn- share-modal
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

(defn- editor-layout
  []
  (let [state @editor-state
        tab-ui @(rf/subscribe [:editor/active-ui])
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
                         :border "1px solid #999"
                         :background "#fff"
                         :cursor (if (seq (:scale (:scale-data state)))
                                   "pointer"
                                   "default")
                         :opacity (if (seq (:scale (:scale-data state)))
                                    1
                                    0.5)
                         :text-align "left"}}
        "Export scale"]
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

(def editor-shell
   (r/create-class
   {:component-did-mount
    (fn []
      (rf/dispatch [:editor/load-libraries])
      (rf/dispatch [:editor/load-shared-link])
      (rf/dispatch [:editor/sync-current-runtime]))
    :component-did-update
    (fn [_ _ _ _]
      (let [{:keys [scale-data visualizer]} @editor-state]
        (when (and (contains? #{:lattice :both} visualizer)
                   (not (lattice-config/ratio-based-scale? scale-data)))
          (rf/dispatch [:editor/set-visualizer :pitch-wheel]))))
    :component-will-unmount
    (fn []
      (rf/dispatch [:editor/close-scale-save-dialog])
      (rf/dispatch [:editor/close-scale-explorer])
      (rf/dispatch [:editor/close-session-save-dialog])
      (rf/dispatch [:editor/close-session-library])
      (rf/dispatch [:editor/close-share-dialog])
      (rf/dispatch [:editor/close-overlays])
      (reset! meru/selected-horogram nil)
      (swap! meru/filter-data assoc :favorites-only? false)
      (rf/dispatch [:editor/sync-current-runtime]))
    :reagent-render
    (fn []
      [editor-layout])}))

(defn main
  []
  [editor-shell])
