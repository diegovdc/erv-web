(ns wilson-tunings.mos-horogram
  (:require
   [clojure.string :as str]
   [erv.edo.core :as edo]
   [erv.visualizers.horogram.v1.horogram :as horogram]
   [re-frame.core :as rf]
   [reagent.core :as r]
   [wilson-tunings.runtime :as runtime]
   [wilson-tunings.i18n :refer [tr]]
   [wilson-tunings.themes :as themes]))

(def horogram-id :mos-horogram)
(def horogram-host-id "mos-horogram-canvas")
(def horogram-size 500)

(defn- renderable-pattern?
  ;; A single-note scale has no interval for the horogram to draw or click.
  [pattern]
  (> (count pattern) 1))

(defn- pattern->scale-data
  [pattern]
  ;; from-pattern maps the integer pattern into a 2/1 (1200-cent) period.
  (assoc-in (edo/from-pattern pattern 2) [:meta :period] 2))

(defn- load-scale-to-synth!
  [scale-data]
  (runtime/set-scale!
   {:context [scale-data]
    :active-scale 0}))

(defn load-pattern-to-synth!
  [pattern]
  (load-scale-to-synth! (pattern->scale-data pattern)))

(defn- prepare
  [mos]
  (let [rings (keep-indexed
               (fn [index pattern]
                 (when (renderable-pattern? pattern)
                   {:mos-index index
                    :pattern pattern}))
               mos)]
    {:patterns (mapv :pattern rings)
     :scale-data (mapv (fn [{:keys [mos-index pattern]}]
                         (assoc-in (pattern->scale-data pattern)
                                   [:meta :mos-index]
                                   mos-index))
                       rings)}))

(defn- pattern->base-colors
  [pattern colors]
  (let [s (apply min pattern)]
    (mapv (fn [interval]
            (if (= interval s)
              (:base-small colors)
              (:base-large colors)))
          pattern)))

(defn- ring-index-for
  [scale-data mos-index]
  (some (fn [[index data]]
          (when (= mos-index (get-in data [:meta :mos-index]))
            index))
        (map-indexed vector scale-data)))

(defn- draw!
  [this]
  (let [{:keys [mos selected-index on-ring-click size]} (r/props this)
        {:keys [scale-data patterns]} (prepare mos)
        colors (themes/visualizer-colors
                @(rf/subscribe [:theme/visualizer]))
        ring-index (ring-index-for scale-data selected-index)
        selected-style (when (some? ring-index)
                         {:ring-border-colors
                          {ring-index (:selected-ring colors)}
                          :ring-label-outline-colors
                          {ring-index (:background colors)}})]
    (if (seq scale-data)
      (horogram/draw-horogram
       (merge
        {:id horogram-id
         :host horogram-host-id
         :scale-data scale-data
         :title (tr :mos-horogram.title)
         :width (or size horogram-size)
         :height (or size horogram-size)
         :frame-rate 24
         ;; Keep the horogram library's default line width.
         :base-cell-colors (mapv #(pattern->base-colors % colors) patterns)
         :on-click (fn [{:keys [index scale-data]}]
                     (load-scale-to-synth! scale-data)
                     (when on-ring-click
                       (let [mos-index (get-in scale-data [:meta :mos-index])]
                         (on-ring-click (if (some? mos-index) mos-index index)))))}
        selected-style))
      (horogram/close-horogram! horogram-id))))

(def horogram-view
  (r/create-class
   {:component-did-mount draw!
    :component-did-update
    (fn [this old-argv _old-state _old-snapshot]
      (let [old-props (first old-argv)
            new-props (r/props this)]
        (when (or (not= (:mos old-props) (:mos new-props))
                  (not= (:selected-index old-props)
                        (:selected-index new-props))
                  (not= (:size old-props) (:size new-props)))
          (draw! this))))
    :component-will-unmount
    (fn [_]
      (horogram/close-horogram! horogram-id))
    :reagent-render
    (fn [{:keys [size] :or {size horogram-size}}]
      [:div {:id horogram-host-id
             :data-testid "mos-horogram"
             :style {:position "relative"
                     :width size
                     :height size}}])}))

(defn view-selector
  [radio-name view on-change]
  [:div {:class "mb-2.5 flex flex-wrap items-center gap-4"}
   [:span {:class "ui-meta"} (tr :mos-horogram.view)]
   [:label
    [:input {:type "radio"
             :name radio-name
             :value "horogram"
             :checked (= view :horogram)
             :on-change (fn [_] (on-change :horogram))
             :class "ui-check"}]
    (str " " (tr :mos-horogram.horogram))]
   [:label
    [:input {:type "radio"
             :name radio-name
             :value "table"
             :checked (= view :table)
             :on-change (fn [_] (on-change :table))
             :class "ui-check"}]
    (str " " (tr :mos-horogram.table))]])

(defn selected-ring-actions
  [{:keys [mos selected-index on-secondary on-marwa]}]
  (when (and (integer? selected-index)
             (<= 0 selected-index)
             (< selected-index (count mos)))
    (let [pattern (nth mos selected-index)]
      [:div {:class "mb-2.5 flex flex-wrap items-center justify-center gap-2"
             :data-testid "mos-ring-actions"}
       [:span {:class "ui-meta" :data-testid "mos-pattern"}
        (tr :mos-horogram.pattern
             {:pattern (str/join ", " pattern)
              :count (count pattern)})]
       [:button {:class "ui-button"
                 :on-click (fn [_] (on-secondary selected-index))}
        (tr :mos.generate-secondary)]
       [:button {:class "ui-button"
                 :on-click (fn [_] (on-marwa pattern))}
        (tr :mos.marwa-permutations)]])))
