(ns wilson-tunings.meru-picker
  (:require
   [reagent.core :as r]
   [wilson-tunings.meru-catalog.core :as meru]
   [wilson-tunings.modal :as modal]
   [wilson-tunings.i18n :refer [tr]]
   [wilson-tunings.utils :refer [href]]))

(defonce picker-mounted? (r/atom false))
(defonce picker-initialized? (r/atom false))
(def picker-horogram-size 360)

(defn- search-picker!
  []
  (if (:favorites-only? @meru/filter-data)
    (meru/search-favorites-with-filters!)
    (meru/search-all-with-filters!)))

(defn- set-favorites-only!
  [value]
  (swap! meru/filter-data assoc :favorites-only? value)
  (reset! meru/selected-horogram nil)
  (search-picker!))

(defn- init-picker!
  []
  (reset! meru/filter-data {:search-mode :filters
                            :generator-units :cents
                            :favorites-only? true})
  (reset! meru/display-data-page 0)
  (search-picker!)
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
     [:span (tr :meru-picker.ring-to-preview)]
     [:select {:aria-label (tr :meru-picker.ring-to-preview)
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
      [:option {:value ""} (tr :meru-picker.select-ring)]
      (for [[index scale] (map-indexed vector scales)]
        ^{:key index}
        [:option {:value (str index)}
         (tr :meru-picker.ring-option
             {:ring (inc index)
              :count (count scale)})])]]))

(defn- ring-preview-info
  [series]
  (let [{:keys [ring-index ring-size] :as selected}
        (meru/selected-scl-scale series)]
    [:p {:style {:margin "4px 0"
                 :font-size "var(--text-xs)"}}
     (if selected
       (tr :meru-picker.previewing
           {:ring (inc ring-index)
            :count ring-size})
       (tr :meru-picker.no-preview))]))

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
      (tr :meru-picker.test-note)]
     [:button {:type "button"
               :disabled (not selected)
               :on-click (fn [_]
                           (when selected
                             (on-choose selected))) :class "ui-button"}
      (tr :meru-picker.use-ring)]
     (when-not selected
       [:span {:style {:font-size "var(--text-xs)"
                       :color "var(--color-ink-muted)"}}
        (tr :meru-picker.select-ring-first)])]))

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
      (tr :meru-picker.choose-ring-help
          {:test-note (tr :meru-picker.test-note)})]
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
       [:p (tr :meru-picker.no-mos-scales)])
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
        favorites-only? (:favorites-only? @meru/filter-data)
        results @meru/display-data
        series @meru/selected-horogram]
    [:div
     [:h2 {:style {:margin-top 0}}
      (tr (if favorites-only?
            :meru-picker.title
            :meru-picker.title-all))]
     [:p {:style {:margin "0 0 8px"
                  :font-size "var(--text-xs)"
                  :color "var(--color-ink-muted)"}}
      (tr (if favorites-only?
            :meru-picker.subtitle
            :meru-picker.subtitle-all))]
     (when (and ready? initialized?)
       [:label {:style {:display "flex"
                        :align-items "center"
                        :gap 4
                        :margin "0 0 8px"
                        :font-size "var(--text-xs)"}}
        [:input {:type "checkbox"
                 :checked (not favorites-only?)
                 :data-testid "meru-picker-show-all"
                 :on-change (fn [event]
                              (set-favorites-only!
                               (not (.. event -target -checked)))) :class "ui-check"}]
        (tr :meru-picker.show-all)])
     (cond
       (or (not ready?) (not initialized?))
       [:p (tr :meru-picker.loading)]

       (and favorites-only? (empty? favorites))
       [:div
        [:p (tr :meru-picker.no-favorites)]
        [:p (tr :meru-picker.empty-help)]
        [:a {:class "ui-link"
             :href (href :routes/meru-catalog)
             :on-click (fn [_] (on-close))}
         (tr :meru-picker.open-catalog)]]

       series
       [:div
        [:button {:type "button"
                  :on-click (fn [_] (reset! meru/selected-horogram nil)) :class "ui-button"}
         (tr (if favorites-only?
               :meru-picker.back-to-favorites
               :meru-picker.back-to-results))]
        [favorite-series-detail
         {:series series
          :on-choose on-choose
          :on-test-note on-test-note}]]

       :else
       [:div
        [meru/filters {:hide-search-mode? true
                       :on-search search-picker!}]
        [:p {:style {:margin "8px 0"
                     :font-size "var(--text-xs)"
                     :color "var(--color-ink-muted)"}}
         (tr (if favorites-only?
               :meru-picker.favorites-help
               :meru-picker.all-help))]
        (if (empty? results)
          [:p (tr (if favorites-only?
                    :meru-picker.no-favorites-match
                    :meru-picker.no-matches))]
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
