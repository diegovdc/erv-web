(ns wilson-tunings.editor.views.steps
  (:require
   [wilson-tunings.editor.actions
    :refer
    [add-step! close-add-step-modal! open-add-step-modal! set-step-degrees!
     set-step-degrees-rotation! set-step-generator! set-step-marwa-permutation-index!
     set-step-marwa-sequence-index! set-step-normalize-custom! set-step-normalize-degree!
     set-step-normalize-mode! set-step-notes! set-step-pattern! set-step-remove-unisons!
     set-step-rotation! set-step-submos-index! set-step-submos-type! set-step-workflow!
     toggle-open-item!]]
   [wilson-tunings.editor.presentation
    :refer
    [add-step-options normalize-note-label pattern-label step-header-summary step-summary
     transform-type-label]]
   [clojure.string :as str]
   [re-frame.core :as rf]
   [wilson-tunings.editor.model :as model]
   [wilson-tunings.modal :as modal]
   [wilson-tunings.mos-inputs :as mos-inputs]
   [wilson-tunings.utils :refer [format]]
   [wilson-tunings.editor.subs]))

(def ^:private editor-state (rf/subscribe [:editor/document]))

(defn workflow-controls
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
                               (.. event -target -value)))) :class "ui-select w-auto"}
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
                                  (js/parseInt value 10))))) :class "ui-select w-auto"}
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
                                    (.. event -target -value)))) :class "ui-select w-auto"}
            (for [type submos-types]
              ^{:key type}
              [:option {:value (name type)}
               (case type
                 :secondary "Secondary MOS"
                 :traverse "Traverse MOS"
                 (name type))])]]
          [:p {:style {:font-size "var(--text-xs)" :color "var(--color-ink-muted)"}}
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
                                       (js/parseInt value 10))))) :class "ui-select w-auto"}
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
                                     (js/parseInt value 10))))) :class "ui-select w-auto"}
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
                                     (js/parseInt value 10))))) :class "ui-select w-auto"}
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
                                (.. event -target -checked))) :class "ui-check"}]]])]))


(defn mos-step-controls
  [step input-scale]
  (let [id (:id step)
        period (some-> input-scale :scale count)]
    [:div
     [:div {:class "wt__mos-form mb-2.5"}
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
                                rotation)))) :class "ui-input w-auto"}]]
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
                                rotation)))) :class "ui-input w-auto"}]]]))


(defn add-notes-step-controls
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
                                (.. event -target -value))) :class "ui-textarea w-auto"}]]
     [:p {:style {:margin "4px 0 0"
                  :font-size "var(--text-xs)"
                  :color "var(--color-ink-muted)"}}
      "One or more notes separated by commas, spaces, or newlines. Use ratios/floats or cents like 700c."]]))


(defn degree-step-controls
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
                             (.. event -target -value))) :class "ui-input w-auto"}]]
     [:p {:style {:margin "4px 0 0"
                  :font-size "var(--text-xs)"
                  :color "var(--color-ink-muted)"}}
      hint]]))


(defn normalize-step-controls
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
                                 (set-step-normalize-degree! id nil)))) :class "ui-select w-auto"}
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
                               (.. event -target -value))) :class "ui-input w-auto"}]])]))


(defn step-controls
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
                 :font-size "var(--text-xs)"
                 :color "var(--color-ink-muted)"}}
     "Reflects each note by its reciprocal within the scale period."]
    :normalize-scale [normalize-step-controls step input-scale]
    nil))


(defn transformation-step
  [step input-scale open?]
  (let [id (:id step)]
    [:div {:id (str "editor-step-" id)
           :style {:border "1px solid var(--color-line)"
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
                        :text-align "left"} :class "ui-button"}
       [:div {:style {:min-width 0}}
        [:div {:style {:font-weight 600}}
         (transform-type-label (model/step-type step))]
        [:div {:style {:font-size "var(--text-xs)"
                       :color "var(--color-ink-muted)"
                       :margin-top 4}}
         (step-header-summary step input-scale)]]
       [:span (if open? "▾" "▸")]]
      [:button {:type "button"
                :on-click (fn [_] (rf/dispatch [:editor/remove-step id]))
                :title "Remove this transformation"
                :style {:flex-shrink 0
                        :padding "2px 6px"
                        :border "1px solid var(--color-line-soft)"
                        :background "var(--color-surface)"
                        :cursor "pointer"
                        :font-size "var(--text-2xs)"} :class "ui-button"}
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
                   :on-click (fn [_] (rf/dispatch [:editor/apply-step id])) :class "ui-button"}
          "Transform"]]
        (step-controls step input-scale)
        [:div {:style {:margin-top 8
                       :padding 6
                       :border "1px solid var(--color-line-soft)"
                       :background "var(--color-surface-muted)"
                       :font-size "var(--text-xs)"
                       :max-height 120
                       :overflow "auto"}}
         [:div {:style {:font-weight 600
                        :margin-bottom 4}}
          "Summary"]
         [:div (step-summary step input-scale)]]
        (when (:error step)
          [:p {:style {:color "var(--color-danger)"
                       :font-size "var(--text-xs)"}}
           (:error step)])])]))


(defn add-step-button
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
                      :border "1px dashed var(--color-line)"
                      :background "none"
                      :cursor (if enabled? "pointer" "default")
                      :opacity (if enabled? 1 0.5)
                      :text-align "left"} :class "ui-button"}
     "+ Add new step"]))


(defn add-step-option-button
  [{:keys [type label description]}]
  [:button {:type "button"
            :aria-label label
            :on-click (fn [_] (add-step! type))
            :style {:text-align "left"
                    :padding "8px 10px"
                    :border "1px solid var(--color-line-soft)"
                    :background "var(--color-surface)"
                    :cursor "pointer"
                    :font-family "inherit"} :class "ui-button"}
   [:div {:style {:font-weight 600}} label]
   [:div {:style {:font-size "var(--text-xs)"
                  :color "var(--color-ink-muted)"
                  :margin-top 2}}
    description]])


(defn add-step-modal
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
         [:p {:style {:font-size "var(--text-xs)" :color "var(--color-ink-muted)"}}
          "Choose the type of transformation to add."]
         [:div {:style {:display "flex"
                        :flex-direction "column"
                        :gap 6}}
          (for [option add-step-options]
            ^{:key (:type option)}
            [add-step-option-button option])]])})))
