(ns wilson-tunings.meru-picker
  (:require
   [reagent.core :as r]
   [wilson-tunings.meru-catalog.core :as meru]
   [wilson-tunings.modal :as modal]
   [wilson-tunings.utils :refer [format href]]))

(defonce picker-mounted? (r/atom false))
(defonce picker-initialized? (r/atom false))
(def picker-horogram-size 360)

(defn- init-picker!
  []
  (reset! meru/filter-data {:search-mode :filters
                            :generator-units :cents
                            :favorites-only? true})
  (reset! meru/display-data-page 0)
  (meru/search-favorites-with-filters!)
  (reset! picker-initialized? true))

(defn- start-picker!
  []
  (reset! picker-mounted? true)
  (reset! picker-initialized? false)
  (reset! meru/selected-horogram nil)
  (meru/ensure-data!
   (fn []
     (when @picker-mounted?
       (init-picker!)))))

(defn- cleanup-picker!
  []
  (reset! picker-mounted? false)
  (reset! picker-initialized? false)
  (reset! meru/selected-horogram nil)
  (swap! meru/filter-data assoc :favorites-only? false)
  (reset! meru/search-message nil))

(defn- selected-ring-index
  [series]
  (let [info @meru/loaded-scale-info
        source-id [(:coefs series) (:g series)]
        ring-index (:ring-index info)]
    (when (and info
               (= source-id (:source-id info))
               (integer? ring-index)
               (< ring-index (count (:scales series))))
      ring-index)))

(defn- ring-selector
  [series]
  (let [scales (:scales series)
        source-id [(:coefs series) (:g series)]
        current-index (selected-ring-index series)]
    [:label {:style {:display "flex"
                     :align-items "center"
                     :gap 8
                     :margin "8px 0"
                     :font-size "var(--text-xs)"}}
     [:span "Ring to preview"]
     [:select {:aria-label "Ring to preview"
               :disabled (empty? scales)
               :value (if (some? current-index)
                        (str current-index)
                        "")
               :on-change (fn [event]
                            (let [value (.. event -target -value)]
                              (when (seq value)
                                (let [index (js/parseInt value 10)]
                                  (when-let [scale (get scales index)]
                                    (meru/load-scale-for-ring!
                                     source-id scale index)))))) :class "ui-select w-auto"}
      [:option {:value ""} "Select a ring"]
      (for [[index scale] (map-indexed vector scales)]
        ^{:key index}
        [:option {:value (str index)}
         (format "Ring %d from center · %d notes"
                 (inc index)
                 (count scale))])]]))

(defn- ring-preview-info
  [series]
  (let [{:keys [ring-index ring-size] :as selected}
        (meru/selected-scl-scale series)]
    [:p {:style {:margin "4px 0"
                 :font-size "var(--text-xs)"}}
     (if selected
       (format "Previewing ring %d from center (%d notes) in MIDI."
               (inc ring-index)
               ring-size)
       "No ring is being previewed.")]))

(defn- ring-actions
  [{:keys [series on-choose on-test-note]}]
  (let [selected (meru/selected-scl-scale series)]
    [:div {:style {:display "flex"
                   :align-items "center"
                   :gap 8
                   :flex-wrap "wrap"
                   :margin "8px 0"}}
     [:button {:type "button"
               :disabled (not selected)
               :on-click (fn [_]
                           (when (and selected on-test-note)
                             (on-test-note))) :class "ui-button"}
      "Test note"]
     [:button {:type "button"
               :disabled (not selected)
               :on-click (fn [_]
                           (when selected
                             (on-choose selected))) :class "ui-button"}
      "Use selected ring as tuning"]
     (when-not selected
       [:span {:style {:font-size "var(--text-xs)"
                       :color "var(--color-ink-muted)"}}
        "Select a ring to preview it first."])]))

(defn- favorite-series-detail
  [{:keys [series on-choose on-test-note]}]
  (let [{:keys [coefs g scales generating? color-mode ls-patterns]} series
        source-id [coefs g]]
    [:div
     [meru/horogram-formula-title {:series series}]
     [meru/horogram-generator-summary series]
     [:p {:style {:margin "8px 0"
                  :font-size "var(--text-xs)"
                  :color "var(--color-ink-muted)"}}
      "Choose a ring to preview it. Clicking a colored cell in the horogram also works. Press Test note to listen."]
     (if (or generating? (seq scales))
       [:div {:style {:display "flex"
                      :justify-content "center"
                      :margin "8px 0"}}
        [meru/horogram-area
         {:scales scales
          :source-id source-id
          :color-mode color-mode
          :ls-patterns ls-patterns
          :size picker-horogram-size}]]
       [:p "No MOS scales available for this series."])
     [ring-selector series]
     [ring-preview-info series]
     [ring-actions {:series series
                    :on-choose on-choose
                    :on-test-note on-test-note}]
     ^{:key (str source-id)} [meru/recurrent-series-controls
                              {:series series
                               :show-extra-controls? false}]]))

(defn- picker-content
  [{:keys [on-close on-choose on-test-note]}]
  (let [ready? @meru/ready?
        initialized? @picker-initialized?
        favorites @meru/favorites
        results @meru/display-data
        series @meru/selected-horogram]
    [:div
     [:h2 {:style {:margin-top 0}} "Meru favorites"]
     [:p {:style {:margin "0 0 8px"
                  :font-size "var(--text-xs)"
                  :color "var(--color-ink-muted)"}}
      "Showing only your favorite Meru formulas."]
     (cond
       (or (not ready?) (not initialized?))
       [:p "Loading Meru data..."]

       (empty? favorites)
       [:div
        [:p "You haven't favorited any Meru formulas yet."]
        [:p "Go to the Meru catalog and favorite some formulas, then return here."]
        [:a {:class "ui-link"
             :href (href :routes/meru-catalog)
             :on-click (fn [_] (on-close))}
         "Open the Meru catalog"]]

       series
       [:div
        [:button {:type "button"
                  :on-click (fn [_] (reset! meru/selected-horogram nil)) :class "ui-button"}
         "Back to favorites"]
        [favorite-series-detail
         {:series series
          :on-choose on-choose
          :on-test-note on-test-note}]]

       :else
       [:div
        [meru/filters {:hide-search-mode? true
                       :on-search meru/search-favorites-with-filters!}]
        [:p {:style {:margin "8px 0"
                     :font-size "var(--text-xs)"
                     :color "var(--color-ink-muted)"}}
         "Select a favorite's horogram icon to open its rings and seeding controls."]
        (if (empty? results)
          [:p "No favorites match these filters."]
          [meru/paged-data-view])])]))

(defn- picker-modal
  [props]
  (let [{:keys [on-close]} props]
    (modal/modal
     {:open? true
      :close-fn on-close
      :max-width "760px"
      :z-index 1000
      :children
      [picker-content props]})))

(defonce picker-component
  (r/create-class
   {:component-did-mount
    (fn []
      (start-picker!))
    :component-will-unmount
    (fn []
      (cleanup-picker!))
    :reagent-render
    (fn [props]
      [picker-modal props])}))

(defn picker
  [props]
  [picker-component props])
