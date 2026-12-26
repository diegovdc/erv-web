(ns wilson-tunings.visualizers.pitch-wheel
  (:require
   [erv.visualizers.pitch-wheel.v1.pitch-wheel :as pitch-wheel]
   [reagent.core :as r]
   [wilson-tunings.runtime :as runtime]
   [wilson-tunings.themes :as themes]))

(def pitch-wheel-id :editor-pitch-wheel)
(def host-id "editor-pitch-wheel")
(def visualizer-id ::pitch-wheel)

(defonce wheel-state (atom nil))
(defonce highlight-theme (atom :spectrum))

(defn- normalize-scale-data
  [scale-data]
  (let [period (or (get-in scale-data [:meta :period])
                   (get-in scale-data [:meta :edo/period]))]
    (cond-> scale-data
      period (assoc-in [:meta :period] period))))

(defn- draw!
  [scale-data text-type virtual-lines theme]
  (when (seq (:scale scale-data))
    (reset! highlight-theme theme)
    (when-let [state* @wheel-state]
      (pitch-wheel/remove-all-played-ratios state*))
    (let [colors (themes/visualizer-colors theme)]
      (reset! wheel-state
              (pitch-wheel/draw!
               {:id pitch-wheel-id
                :host host-id
                :scale-data (normalize-scale-data scale-data)
                :text-type text-type
                :virtual-lines (vec (or virtual-lines []))
                :background-color (:background colors)
                :line-color (:line colors)})))))

(defn- active-scale-matches?
  []
  (when-let [scale-data (runtime/active-scale-data)]
    (when-let [state* @wheel-state]
      (let [wheel @state*
            note-ratios (set (map :bounded-ratio
                                  (:scale+added-notes wheel)))
            player-ratios (set (map :bounded-ratio
                                    (:scale scale-data)))]
        (and (seq note-ratios)
             (seq player-ratios)
             (= (:period wheel)
                (get-in scale-data [:meta :period]))
             (= note-ratios player-ratios))))))

(defn- notes-added!
  [notes]
  (when (and @wheel-state (active-scale-matches?))
    (let [state* @wheel-state]
      (doseq [{:keys [note ratio degree]} notes]
        (pitch-wheel/add-played-ratio state*
                                      {:ratio ratio
                                       :group-id note
                                       :color (themes/highlight-color
                                               @highlight-theme degree)})))))

(defn- refresh-highlights!
  []
  (notes-added! (runtime/active-note-payloads)))

(defn- notes-removed!
  [notes]
  (when-let [state* @wheel-state]
    (doseq [{:keys [note ratio]} notes]
      (pitch-wheel/remove-played-ratio state*
                                       {:ratio ratio
                                        :group-id note}))))

(defn- notes-cleared!
  []
  (when-let [state* @wheel-state]
    (pitch-wheel/remove-all-played-ratios state*)))

(def visualizer-adapter
  {:id visualizer-id
   :on-scale-change (fn [_]
                      (notes-cleared!))
   :on-notes-added notes-added!
   :on-notes-removed notes-removed!
   :on-notes-cleared notes-cleared!})

(def pitch-wheel-view
  (r/create-class
   {:component-did-mount
    (fn [this]
      (draw! (:scale-data (r/props this))
             (:text-type (r/props this))
             (:virtual-lines (r/props this))
             (:visualizer-theme (r/props this)))
      (refresh-highlights!)
      (runtime/register-visualizer! visualizer-adapter))
    :component-did-update
    (fn [this old-argv _old-state _old-snapshot]
      (let [old-props (first old-argv)
            new-props (r/props this)]
        (when (or (not= (:scale-data old-props) (:scale-data new-props))
                  (not= (:text-type old-props) (:text-type new-props))
                  (not= (:virtual-lines old-props)
                        (:virtual-lines new-props))
                  (not= (:visualizer-theme old-props)
                        (:visualizer-theme new-props)))
          (draw! (:scale-data new-props)
                 (:text-type new-props)
                 (:virtual-lines new-props)
                 (:visualizer-theme new-props))
          (refresh-highlights!))))
    :component-will-unmount
    (fn []
      (runtime/unregister-visualizer! visualizer-id)
      (when-let [state* @wheel-state]
        (pitch-wheel/remove-all-played-ratios state*))
      (pitch-wheel/close-pitch-wheel! pitch-wheel-id)
      (reset! wheel-state nil))
    :reagent-render
    (fn [props]
      (if (:compact? props)
        [:div {:data-testid "editor-pitch-wheel-compact"
               :style {:width 240
                       :height 240
                       :overflow "hidden"}}
         [:div {:id host-id
                :style {:width 600
                        :height 600
                        :transform "scale(0.4)"
                        :transform-origin "top left"}}]]
        [:div {:id host-id}]))}))
