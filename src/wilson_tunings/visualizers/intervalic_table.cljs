(ns wilson-tunings.visualizers.intervalic-table
  (:require
   [clojure.string :as str]
   [erv.utils.conversions :as conv]
   [erv.utils.exact :as exact]
   [erv.utils.scale :as scale]
   [reagent.core :as r]
   [wilson-tunings.i18n :refer [tr]]
   [wilson-tunings.themes :as themes]
   [wilson-tunings.runtime :as runtime]))

(def table-id "editor-intervalic-table")
(def visualizer-id ::intervalic-table)

(defonce cell-grid (atom []))
(defonce active-degree-counts (atom {}))
(defonce table-size (atom 0))

(defn- interval-key
  [ratio]
  (if (exact/exact? ratio)
    (str "exact:" (exact/exact->string ratio))
    (str "native:" ratio)))

(defn- cents-text
  [ratio]
  (.toFixed (conv/ratio->cents ratio) 1))

(defn table-data
  "Build the mode-by-degree intervalic table data.

  Each row is a rotation of the scale. If an interval key occurs in more than
  one column across all modes, every occurrence is marked as repeated."
  [{:keys [scale]}]
  (let [notes (vec scale)
        mode-count (count notes)]
    (if (zero? mode-count)
      {:mode-count 0
       :rows []
       :variety []
       :period-text ""}
      (let [period (:bounding-period (first notes))
            modes (mapv (fn [mode-index]
                          (mapv (fn [note]
                                  (:bounded-ratio note))
                                (scale/rotate-scale mode-index notes)))
                        (range mode-count))
            keyed-modes (mapv (fn [mode]
                                (mapv (fn [ratio]
                                        {:ratio ratio
                                         :key (interval-key ratio)
                                         :text (cents-text ratio)})
                                      mode))
                              modes)
            key->columns (reduce
                           (fn [result mode]
                             (reduce
                              (fn [result [column {:keys [key]}]]
                                (update result key (fnil conj #{}) column))
                              result
                              (map-indexed vector mode)))
                           {}
                           keyed-modes)
            repeated? (fn [key]
                        (> (count (get key->columns key)) 1))
            rows (mapv (fn [mode-index mode]
                         {:mode mode-index
                          :cells (mapv (fn [{:keys [ratio key text]}]
                                         {:ratio ratio
                                          :key key
                                          :text text
                                          :repeated? (repeated? key)})
                                       mode)})
                       (range mode-count)
                       keyed-modes)
            variety (mapv (fn [column]
                            (count (set (map (fn [mode]
                                               (:key (nth mode column)))
                                             keyed-modes))))
                          (range mode-count))]
        {:mode-count mode-count
         :rows rows
         :variety variety
         :period-text (when period
                        (cents-text period))}))))

(defn- ratio-label
  [ratio]
  (if (exact/exact? ratio)
    (exact/exact->string ratio)
    (str ratio)))

(defn- cell-title
  [{:keys [ratio repeated?]}]
  (tr (if repeated?
        :intervalic-table.ratio-repeated
        :intervalic-table.ratio)
      {:ratio (ratio-label ratio)
       :cents (cents-text ratio)}))

(defn degree-column
  "The column where scale degree `degree` appears in `mode`."
  [degree mode size]
  (mod (- degree mode) size))

(defn- set-degree-highlight!
  [degree active?]
  (let [size @table-size
        grid @cell-grid]
    (when (pos? size)
      (doseq [mode (range size)]
        (when-let [cell (get-in grid
                                [mode (degree-column degree mode size)])]
          (.toggle (.-classList cell) "is-active" (boolean active?)))))))

(defn- clear-active-state!
  []
  (doseq [degree (keys @active-degree-counts)]
    (set-degree-highlight! degree false))
  (reset! active-degree-counts {}))

(defn- increment-degree!
  [degree]
  (let [counts (swap! active-degree-counts update degree (fnil inc 0))
        count* (get counts degree)]
    (when (= 1 count*)
      (set-degree-highlight! degree true))))

(defn- decrement-degree!
  [degree]
  (let [counts (swap! active-degree-counts update degree
                      (fn [count]
                        (dec (or count 0))))
        count* (get counts degree)]
    (when (<= count* 0)
      (swap! active-degree-counts dissoc degree)
      (set-degree-highlight! degree false))))

(defn- note-degree
  [payload]
  (let [size @table-size
        degree (:degree payload)]
    (when (and (pos? size)
               (some? degree))
      (mod degree size))))

(defn- add-note!
  [payload]
  (when-let [degree (note-degree payload)]
    (increment-degree! degree)))

(defn- remove-note!
  [payload]
  (when-let [degree (note-degree payload)]
    (when (contains? @active-degree-counts degree)
      (decrement-degree! degree))))

(defn- notes-added!
  [notes]
  (doseq [note notes]
    (add-note! note)))

(defn- notes-removed!
  [notes]
  (doseq [note notes]
    (remove-note! note)))

(def visualizer-adapter
  {:id visualizer-id
   :on-scale-change (fn [_]
                      (clear-active-state!))
   :on-notes-added notes-added!
   :on-notes-removed notes-removed!
   :on-notes-cleared (fn []
                       (clear-active-state!))})

(defn- rebuild-cells!
  []
  (let [table (js/document.getElementById table-id)
        cells (if table
                (array-seq
                 (js/document.querySelectorAll
                  (str "#" table-id " .wt-intervalic-cell")))
                [])
        size @table-size
        grid (vec (repeat size (vec (repeat size nil))))]
    (reset! cell-grid
            (reduce
             (fn [result cell]
               (let [mode (js/parseInt
                           (.getAttribute cell "data-mode") 10)
                     column (js/parseInt
                             (.getAttribute cell "data-column") 10)]
                 (assoc-in result [mode column] cell)))
             grid
             cells))))

(defn- sync-table-state!
  [scale-data]
  (let [data (table-data scale-data)]
    (reset! table-size (:mode-count data))
    (rebuild-cells!)))

(defn- css-color
  [color]
  (str "rgb(" (str/join ", " color) ")"))

(defn- table-css
  [visualizer-theme]
  (let [{:keys [highlight-cool highlight-warm]}
        (themes/visualizer-colors visualizer-theme)
        active-color (str "color-mix(in srgb, "
                          (css-color highlight-cool)
                          " 25%, white)")
        repeated-color (css-color highlight-warm)]
    (str ".wt-intervalic-table { border-collapse: collapse; font-family: var(--font-mono); font-size: var(--text-2xs); }\n"
         ".wt-intervalic-table th, .wt-intervalic-table td { border: 1px solid var(--color-line-soft); padding: 2px 5px; text-align: right; white-space: nowrap; }\n"
         ".wt-intervalic-table thead th { position: sticky; top: 0; background: var(--color-surface-muted); z-index: 1; }\n"
         ".wt-intervalic-table .wt-intervalic-mode { position: sticky; left: 0; background: var(--color-surface); text-align: left; z-index: 2; }\n"
         ".wt-intervalic-table thead .wt-intervalic-mode { background: var(--color-surface-muted); z-index: 3; }\n"
         ".wt-intervalic-table .wt-intervalic-variety th, .wt-intervalic-table .wt-intervalic-variety td { background: var(--color-surface-muted); font-weight: 600; }\n"
         ".wt-intervalic-table .wt-intervalic-cell.is-active { background: " active-color "; }\n"
         ".wt-intervalic-table .wt-intervalic-cell.is-repeated { outline: 2px solid " repeated-color "; outline-offset: -2px; }\n"
         ".wt-intervalic-table .wt-intervalic-period { background: var(--color-surface-muted); }")))

(defn- table-view
  [{:keys [scale-data visualizer-theme]}]
  (let [{:keys [mode-count rows variety period-text]}
        (table-data scale-data)]
    [:div {:data-testid "intervalic-table"
           :style {:width "100%"
                   :align-self "stretch"
                   :display "flex"
                   :flex-direction "column"}}
     [:style (table-css visualizer-theme)]
     [:div {:class "ui-meta mb-2"}
      (tr :intervalic-table.help)]
     [:div {:style {:overflow "auto"
                    :max-height 560
                    :border "1px solid var(--color-line-soft)"}}
      [:table {:id table-id
               :class "wt-intervalic-table"
               :aria-label (tr :editor.visualizer.intervalic-table)}
       [:thead
        [:tr
         [:th {:class "wt-intervalic-mode"} (tr :intervalic-table.mode)]
         (for [column (range mode-count)]
           ^{:key column}
           [:th {:title (tr :intervalic-table.scale-degree {:degree column})} column])
         [:th {:title (tr :intervalic-table.period)} (str "(" mode-count ")")]]]
       [:tbody
        (for [{:keys [mode cells]} rows]
          ^{:key mode}
          [:tr
           [:th {:class "wt-intervalic-mode"
                 :scope "row"} mode]
           (for [[column cell] (map-indexed vector cells)]
             ^{:key column}
             [:td {:class (str "wt-intervalic-cell"
                               (when (:repeated? cell)
                                 " is-repeated"))
                 :data-interval-key (:key cell)
                   :data-mode mode
                   :data-column column
                   :title (cell-title cell)}
              (:text cell)])
           [:td {:class "wt-intervalic-period"
                 :title (tr :intervalic-table.period)} period-text]])]
       [:tfoot
        [:tr {:class "wt-intervalic-variety"}
         [:th {:class "wt-intervalic-mode"} (tr :intervalic-table.variety)]
         (for [[column variety-count] (map-indexed vector variety)]
           ^{:key column}
           [:td {:title (tr :intervalic-table.distinct-column {:column column})}
            variety-count])
         [:td {:title (tr :intervalic-table.period)} 1]]]]]]))

(def intervalic-table-view
  (r/create-class
   {:component-did-mount
    (fn [this]
      (clear-active-state!)
      (sync-table-state! (:scale-data (r/props this)))
      (runtime/register-visualizer! visualizer-adapter))
    :component-did-update
    (fn [this old-argv _old-state _old-snapshot]
      (let [old-props (first old-argv)
            new-props (r/props this)]
        (when (not= (:scale-data old-props)
                    (:scale-data new-props))
          (clear-active-state!)
          (sync-table-state! (:scale-data new-props)))))
    :component-will-unmount
    (fn []
      (runtime/unregister-visualizer! visualizer-id)
      (clear-active-state!)
      (reset! cell-grid [])
      (reset! table-size 0))
    :reagent-render
    (fn [props]
      [table-view props])}))
