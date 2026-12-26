(ns wilson-tunings.visualizers.lattice
  (:require
   [erv.utils.core :refer [period-reduce]]
   [erv.utils.exact :as exact]
   [erv.visualizers.lattice.v1.lattice :as lattice]
   [reagent.core :as r]
   [wilson-tunings.lattice :as lattice-config]
   [wilson-tunings.runtime :as runtime]
   [wilson-tunings.i18n :refer [tr]]
   [wilson-tunings.themes :as themes]))

(def lattice-id :editor-lattice)
(def host-id "editor-lattice")
(def visualizer-id ::lattice)

(defonce lattice-state (atom nil))
(defonce lattice-node-index (atom {}))
(defonce lattice-scale-matched? (atom false))
(defonce lattice-error (atom nil))
(defonce lattice-draw-timeout (atom nil))
(defonce highlight-theme (atom :spectrum))

(defn- ratio-key
  [period ratio]
  (exact/->native (period-reduce period ratio)))

(defn- ratio-set
  [period ratios*]
  (set (map #(ratio-key period %) ratios*)))

(defn- active-scale-matches?
  []
  (let [scale-data (runtime/active-scale-data)
        state-atom @lattice-state
        state (when state-atom @state-atom)]
    (when (and state scale-data)
      (let [period (:period state)]
        (and (= (exact/->native period)
                (exact/->native (lattice-config/scale-period scale-data)))
             (lattice-config/ratio-based-scale? scale-data)
             (let [active-ratios
                   (ratio-set period (map :bounded-ratio (:scale scale-data)))
                   drawn-ratios
                   (ratio-set period (map :ratio (:data state)))]
               ;; A source-tuning view draws the supertuning: the active
               ;; subscale's notes are present, with extra source notes virtual.
               (every? drawn-ratios active-ratios)))))))

(defn- rebuild-lattice-node-index!
  []
  (reset! lattice-node-index
          (if-let [state-atom @lattice-state]
            (let [state @state-atom
                  period (:period state)]
              (reduce (fn [index {:keys [ratio]}]
                        (update index
                                (ratio-key period ratio)
                                (fnil conj [])
                                ratio))
                      {}
                      (:data state)))
            {})))

(defn- update-lattice-scale-match!
  []
  (reset! lattice-scale-matched?
          (boolean (active-scale-matches?))))

(defn- lattice-notes-added!
  [notes]
  (when (and @lattice-scale-matched? @lattice-state)
    (let [state-atom @lattice-state
          state @state-atom
          index @lattice-node-index
          period (:period state)]
      (doseq [{:keys [note ratio degree]} notes
              lattice-ratio (get index (ratio-key period ratio))]
        (lattice/add-played-ratio state-atom
                                  {:ratio lattice-ratio
                                   :group-id note
                                   :color (themes/highlight-color
                                           @highlight-theme degree)})))))

(defn- lattice-notes-removed!
  [notes]
  (when (and @lattice-scale-matched? @lattice-state)
    (let [state-atom @lattice-state
          state @state-atom
          index @lattice-node-index
          period (:period state)]
      (doseq [{:keys [note ratio]} notes
              lattice-ratio (get index (ratio-key period ratio))]
        (lattice/remove-played-ratio state-atom
                                     {:ratio lattice-ratio
                                      :group-id note})))))

(defn- lattice-notes-cleared!
  []
  (when-let [state @lattice-state]
    (lattice/remove-all-played-ratios state)))

(defn- refresh-lattice-highlights!
  []
  (update-lattice-scale-match!)
  (when-let [state @lattice-state]
    (lattice/remove-all-played-ratios state)
    (when @lattice-scale-matched?
      (lattice-notes-added! (runtime/active-note-payloads)))))

(def lattice-adapter
  {:id visualizer-id
   :on-scale-change (fn [_]
                      (refresh-lattice-highlights!))
   :on-notes-added lattice-notes-added!
   :on-notes-removed lattice-notes-removed!
   :on-notes-cleared lattice-notes-cleared!})

(defn- draw!
  [scale-data coords custom-edges virtual-node-labels theme]
  (let [stage (atom "draw-lattice")
        colors (themes/visualizer-colors theme)]
    (try
      (reset! lattice-error nil)
      (reset! highlight-theme theme)
      (when-let [state* @lattice-state]
        (lattice/remove-all-played-ratios state*))
      (let [state (lattice/draw-lattice
                   {:id lattice-id
                    :host host-id
                    :scale-data scale-data
                    :coords coords
                    :custom-edges custom-edges
                    :virtual-node-labels virtual-node-labels
                    :width 600
                    :height 600
                    :text-type :ratios
                    :background-color (:background colors)
                    :line-color (:line colors)
                    :frame-rate 24})]
        (reset! lattice-state state)
        (reset! stage "rebuild-lattice-node-index!")
        (rebuild-lattice-node-index!)
        (reset! stage "refresh-lattice-highlights!")
        (refresh-lattice-highlights!)
        state)
      (catch :default error
        (reset! lattice-state nil)
        (reset! lattice-node-index {})
        (reset! lattice-scale-matched? false)
        (reset! lattice-error
                (tr :visualizer.lattice.error
                    {:stage @stage
                     :error (or (some-> error .-message)
                                (str error))}))
        (js/console.error
         (str "Lattice draw failed (" @stage "): "
              (or (some-> error .-message)
                  (str error)))
         error)
        nil))))

(def lattice-view
  (r/create-class
   {:component-did-mount
    (fn [this]
      (let [props (r/props this)]
        (runtime/register-visualizer! lattice-adapter)
        ;; Let the pitch-wheel Quil sketch finish closing before creating the
        ;; lattice sketch. Mounting both in the same tick can corrupt Quil state.
        (reset! lattice-draw-timeout
                (js/setTimeout
                 (fn []
                   (reset! lattice-draw-timeout nil)
                   (draw! (:scale-data props)
                          (:coords props)
                          (:custom-edges props)
                          (:virtual-node-labels props)
                          (:visualizer-theme props)))
                 100))))
    :component-did-update
    (fn [this old-argv _old-state _old-snapshot]
      (let [old-props (first old-argv)
            new-props (r/props this)]
        (when (or (not= (:scale-data old-props) (:scale-data new-props))
                  (not= (:coords old-props) (:coords new-props))
                  (not= (:custom-edges old-props) (:custom-edges new-props))
                  (not= (:virtual-node-labels old-props)
                        (:virtual-node-labels new-props))
                  (not= (:visualizer-theme old-props)
                        (:visualizer-theme new-props)))
          (when-let [timeout-id @lattice-draw-timeout]
            (js/clearTimeout timeout-id)
            (reset! lattice-draw-timeout nil))
          (draw! (:scale-data new-props)
                 (:coords new-props)
                 (:custom-edges new-props)
                 (:virtual-node-labels new-props)
                 (:visualizer-theme new-props)))))
    :component-will-unmount
    (fn []
      (when-let [timeout-id @lattice-draw-timeout]
        (js/clearTimeout timeout-id)
        (reset! lattice-draw-timeout nil))
      (runtime/unregister-visualizer! visualizer-id)
      (when-let [state @lattice-state]
        (lattice/remove-all-played-ratios state))
      (lattice/close-lattice! lattice-id)
      (reset! lattice-state nil)
      (reset! lattice-node-index {})
      (reset! lattice-scale-matched? false)
      (reset! lattice-error nil))
    :reagent-render
    (fn [_]
      [:div {:id host-id}
       (when-let [error @lattice-error]
         [:pre {:data-testid "lattice-error"
                :style {:color "var(--color-danger)"
                        :white-space "pre-wrap"}}
          error])])}))
