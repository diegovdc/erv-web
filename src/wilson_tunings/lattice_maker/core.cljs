(ns wilson-tunings.lattice-maker.core
  (:require
   [erv.utils.core :refer [period-reduce]]
   [erv.utils.exact :as exact.utils]
   [erv.utils.ratios :refer [ratios->scale]]
   [erv.visualizers.lattice.v1.lattice :as lattice]
   [re-frame.core :as rf]
   [reagent.core :as r]
   [wilson-tunings.intervals :as intervals]
   [wilson-tunings.modal :as modal]
   [wilson-tunings.i18n :refer [tr]]
   [wilson-tunings.site-icon :as site-icon]
   [wilson-tunings.runtime :as runtime]
   [wilson-tunings.themes :as themes]
   [wilson-tunings.utils :refer [set-body-scrolling!]]))

(defonce scale-string (r/atom "45/44
35/33
12/11
9/8
7/6
105/88
5/4
14/11
4/3
15/11
140/99
35/24
3/2
14/9
35/22
5/3
56/33
7/4
20/11
15/8
21/11
2/1"))

(defonce period-string (r/atom "2/1"))

(defonce lattice-state (atom nil))

(defonce lattice-ratios
  (atom (vec (intervals/parse-ratio-list @scale-string))))

(defonce text-type (r/atom :ratios))

(defonce lattice-period (atom (intervals/parse-ratio @period-string)))
(def lattice-id :lattice-maker)
(def lattice-visualizer-id ::lattice)

(defonce lattice-scale-matched? (atom false))
(defonce lattice-node-index (atom {}))

(defn parse-period
  [period-string]
  (intervals/parse-ratio period-string))

(defn ratio-key
  [ratio]
  (exact.utils/->native (period-reduce @lattice-period ratio)))

(defn ratio-set
  [ratios]
  (set (map ratio-key ratios)))

(defn exact-ratio-scale?
  [scale]
  (every? (comp exact.utils/exact? :bounded-ratio) scale))

(defn active-scale-matches-lattice?
  []
  (when-let [scale-data (runtime/active-scale-data)]
    (and (= (exact.utils/->native @lattice-period)
            (some-> scale-data
                    :scale
                    first
                    :bounding-period
                    exact.utils/->native))
         (exact-ratio-scale? (:scale scale-data))
         (= (ratio-set (map :bounded-ratio (:scale scale-data)))
            (ratio-set @lattice-ratios)))))

(defn lattice-scale-data
  []
  {:meta {:period @lattice-period}
   :scale (ratios->scale @lattice-period @lattice-ratios)})

(defn rebuild-lattice-node-index!
  []
  (reset! lattice-node-index
          (if-let [state @lattice-state]
            (reduce (fn [index {:keys [ratio]}]
                      (update index
                              (ratio-key ratio)
                              (fnil conj [])
                              ratio))
                    {}
                    (:data @state))
            {})))

(defn lattice-notes-added!
  [notes]
  (when (and @lattice-scale-matched?
             @lattice-state)
    (let [state @lattice-state
          node-index @lattice-node-index
          theme @(rf/subscribe [:theme/visualizer])]
      (doseq [{:keys [note ratio degree]} notes
              lattice-ratio (get node-index (ratio-key ratio))]
        (lattice/add-played-ratio state
                                  {:ratio lattice-ratio
                                   :group-id note
                                   :color (themes/highlight-color theme degree)})))))

(defn update-lattice-scale-match!
  []
  (reset! lattice-scale-matched?
          (boolean (active-scale-matches-lattice?))))

(defn lattice-notes-removed!
  [notes]
  (when (and @lattice-scale-matched?
             @lattice-state)
    (let [state @lattice-state
          node-index @lattice-node-index]
      (doseq [{:keys [note ratio]} notes
              lattice-ratio (get node-index (ratio-key ratio))]
        (lattice/remove-played-ratio state
                                     {:ratio lattice-ratio
                                      :group-id note})))))

(defn lattice-notes-cleared!
  []
  (when-let [state @lattice-state]
    (lattice/remove-all-played-ratios state)))

(defn refresh-lattice-highlights!
  []
  (update-lattice-scale-match!)
  (when-let [state @lattice-state]
    (lattice/remove-all-played-ratios state)
    (when @lattice-scale-matched?
      (lattice-notes-added! (runtime/active-note-payloads)))))

(defn load-scale-to-midi!
  []
  (when (seq @lattice-ratios)
    (runtime/set-scale!
     {:context [(lattice-scale-data)]
      :active-scale 0})))

(def lattice-adapter
  {:id lattice-visualizer-id
   :on-scale-change (fn [_]
                      (update-lattice-scale-match!))
   :on-notes-added lattice-notes-added!
   :on-notes-removed lattice-notes-removed!
   :on-notes-cleared lattice-notes-cleared!})

(defn set-text-type!
  [text-type*]
  (reset! text-type text-type*)
  (when-let [state @lattice-state]
    (swap! state assoc :text-type text-type*)
    (lattice/update-ratios! state
                            (mapv :ratio (:data @state)))))

(defn draw-lattice!
  []
  (let [colors (themes/visualizer-colors
                @(rf/subscribe [:theme/visualizer]))]
    (lattice/draw-lattice
     {:id lattice-id
      :host "lattice-canvas"
      :ratios @lattice-ratios
      :period @lattice-period
      :width (- js/window.innerWidth 16)
      :height js/window.innerHeight
      :text-type @text-type
      :background-color (:background colors)
      :line-color (:line colors)
      :frame-rate 24})))

(def lattice-view
  (r/create-class
   {:component-did-mount
    (fn []
      (let [state (draw-lattice!)]
        (reset! lattice-state state)
        (rebuild-lattice-node-index!)
        (reset! lattice-scale-matched? false)
        (runtime/register-visualizer! lattice-adapter)))
    :component-will-unmount
    (fn []
      (runtime/unregister-visualizer! lattice-visualizer-id)
      (when-let [state @lattice-state]
        (lattice/remove-all-played-ratios state))
      (lattice/close-lattice! lattice-id)
      (reset! lattice-state nil)
      (reset! lattice-node-index {})
      (reset! lattice-scale-matched? false))
    :reagent-render
    (fn []
      [:div {:id "lattice-canvas"}])}))

(defonce scale-modal-open? (r/atom false))

(defn update-lattice!
  []
  (let [ratios (vec (intervals/parse-ratio-list @scale-string))
        period (parse-period @period-string)
        state @lattice-state
        period-changed? (and state
                             (not= (exact.utils/->native period)
                                   (exact.utils/->native (:period @state))))]
    (reset! lattice-ratios ratios)
    (reset! lattice-period period)
    (cond
      (and state period-changed?)
      (reset! lattice-state (draw-lattice!))
      state
      (lattice/update-ratios! state ratios))
    (rebuild-lattice-node-index!)
    (refresh-lattice-highlights!)))

(defn main
  []
  [:div
   [site-icon/page-heading (tr :lattice-maker.title)]
   [:button {:on-click (fn [] (reset! scale-modal-open? true)) :class "ui-button"} (tr :lattice-maker.edit-scale)]
   [:button {:type "button"
             :disabled (empty? @lattice-ratios)
             :title (tr :lattice-maker.load-midi-title)
             :style {:margin-left 8}
             :on-click (fn []
                         (try
                           (load-scale-to-midi!)
                           (catch :default e
                             (js/alert (tr :lattice-maker.load-midi-error))
                             (js/console.error e)))) :class "ui-button"}
    (tr :lattice-maker.load-midi)]
   [:span {:style {:margin-left 16
                   :margin-right 16}}
    (str (tr :lattice-maker.labels) "  ")
    [:label [:input {:type "radio"
                     :name "text"
                     :checked (= :ratios @text-type)
                     :on-change (fn [_] (set-text-type! :ratios)) :class "ui-check"}] (tr :lattice-maker.ratios)]
    [:label [:input {:type "radio"
                     :name "text"
                     :checked (= :factors @text-type)
                     :on-change (fn [_] (set-text-type! :factors)) :class "ui-check"}] (tr :lattice-maker.factors)]]
   (modal/modal {:open? @scale-modal-open?
                 :close-fn (fn [] (reset! scale-modal-open? false))
                 :children [:div
                            [:div [:label (tr :lattice-maker.period)]]
                            [:input {:type "text"
                                     :value @period-string
                                     :on-change (fn [ev]
                                                  (reset! period-string
                                                          (-> ev .-target .-value))) :class "ui-input w-auto"}]
                            [:div [:label (tr :lattice-maker.scale)]]
                            [:textarea {:rows 30
                                        :value @scale-string
                                        :on-change (fn [ev]
                                                     (reset! scale-string
                                                             (-> ev .-target .-value))) :class "ui-textarea w-auto"}]
                            [:button {:on-click (fn []
                                                  (try
                                                    (update-lattice!)
                                                    (reset! scale-modal-open? false)
                                                    (set-body-scrolling! true)
                                                    (catch :default e
                                                      (js/alert (tr :lattice-maker.generate-error))
                                                      (js/console.error e)))) :class "ui-button"}
                             (tr :lattice-maker.create)]]})
   [:div {:display "flex"}]
   [lattice-view]])
