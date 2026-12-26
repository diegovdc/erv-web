(ns wilson-tunings.harmonic-experience.lattice
  (:require
   [clojure.string :as str]
   [erv.utils.core :refer [period-reduce]]
   [erv.utils.exact :as exact]
   [erv.visualizers.lattice.v1.lattice :as lattice]
   [reagent.core :as r]
   [wilson-tunings.i18n :refer [tr]]
   [wilson-tunings.lattice :as lattice-config]))

(def lattice-id :harmonic-experience-lattice)
(def host-id "harmonic-experience-lattice")

(def trainer-highlight-color [200 0 120])
(def keyboard-highlight-color [200 200 120])

(defonce lattice-state (atom nil))
(defonce lattice-node-index (atom {}))
(defonce lattice-period (atom 2))
(defonce lattice-error (atom nil))
(defonce active-highlights (atom {}))
(defonce draw-timeout (atom nil))
(defonce resize-timeout (atom nil))
(defonce current-width (atom nil))
(defonce current-height (atom nil))
(defonce resize-handler (atom nil))
(defonce latest-props (atom nil))

(defn- ratio-key
  [period ratio]
  (exact/->native (period-reduce period ratio)))

(defn- close-lattice!
  []
  (when-let [state @lattice-state]
    (lattice/remove-all-played-ratios state))
  (lattice/close-lattice! lattice-id)
  (reset! lattice-state nil)
  (reset! lattice-node-index {})
  (reset! lattice-period 2))

(defn- rebuild-node-index!
  []
  (reset! lattice-node-index
          (if-let [state @lattice-state]
            (let [period @lattice-period]
              (reduce (fn [index {:keys [ratio]}]
                        (update index
                                (ratio-key period ratio)
                                (fnil conj [])
                                ratio))
                      {}
                      (:data @state)))
            {})))

(defn- add-entry-to-state!
  [state group-id {:keys [ratio color]}]
  (let [period @lattice-period
        key (ratio-key period ratio)]
    (doseq [lattice-ratio (get @lattice-node-index key)]
      (lattice/add-played-ratio
       state
       {:ratio lattice-ratio
        :group-id group-id
        :color color
        :stroke-weight 5.5}))))

(defn- remove-entry-from-state!
  [state group-id ratio]
  (let [period @lattice-period
        key (ratio-key period ratio)]
    (doseq [lattice-ratio (get @lattice-node-index key)]
      (lattice/remove-played-ratio
       state
       {:ratio lattice-ratio
        :group-id group-id}))))

(defn- reapply-highlights!
  []
  (when-let [state @lattice-state]
    (doseq [[group-id entry] @active-highlights]
      (add-entry-to-state! state group-id entry))))

(defn add-highlight!
  [group-id ratio color]
  (let [entry {:ratio ratio :color color}]
    (swap! active-highlights assoc group-id entry)
    (when-let [state @lattice-state]
      (add-entry-to-state! state group-id entry))))

(defn remove-highlight!
  [group-id]
  (when-let [entry (get @active-highlights group-id)]
    (swap! active-highlights dissoc group-id)
    (when-let [state @lattice-state]
      (remove-entry-from-state! state group-id (:ratio entry)))))

(defn clear-highlights!
  ([]
   (reset! active-highlights {})
   (when-let [state @lattice-state]
     (lattice/remove-all-played-ratios state)))
  ([prefix]
   (doseq [[group-id entry] @active-highlights]
     (when (str/starts-with? (str group-id) prefix)
       (when-let [state @lattice-state]
         (remove-entry-from-state! state group-id (:ratio entry)))))
   (swap! active-highlights
          (fn [entries]
            (into {}
                  (remove (fn [[group-id _]]
                            (str/starts-with? (str group-id) prefix)))
                  entries)))))

(defn- coords-mode
  [scale-data]
  (let [limit (lattice-config/prime-limit scale-data)]
    (if (and limit (<= limit lattice-config/base-coord-limit))
      :default
      :limitless)))

(defn- draw-now!
  [scale-data width height]
  (reset! lattice-error nil)
  (cond
    (not (seq (:scale scale-data)))
    (do
      (close-lattice!)
      (reset! lattice-error (tr :harmonic-experience.lattice.no-scale)))

    (not (lattice-config/ratio-based-scale? scale-data))
    (do
      (close-lattice!)
      (reset! lattice-error
              (tr :harmonic-experience.lattice.non-rational)))

    :else
    (let [coords-result (try
                          (lattice-config/coords-for-mode
                           scale-data
                           (coords-mode scale-data))
                          (catch :default error
                            {:error (or (some-> error .-message)
                                        (str error))}))]
      (if-let [error (:error coords-result)]
        (do
          (close-lattice!)
          (reset! lattice-error error))
        (try
          (lattice/close-lattice! lattice-id)
          (reset! lattice-state nil)
          (reset! lattice-node-index {})
          (reset! lattice-period (lattice-config/scale-period scale-data))
          (let [state (lattice/draw-lattice
                       {:id lattice-id
                        :host host-id
                        :scale-data scale-data
                        :coords (:coords coords-result)
                        :period @lattice-period
                        :width width
                        :height height
                        :text-type :ratios
                        :background-color [0 0 0]
                        :line-color [255 255 255]
                        :virtual-nodes false
                        :frame-rate 24
                        :on-close (fn []
                                    (reset! lattice-state nil))})]
            (reset! lattice-state state)
            (rebuild-node-index!)
            (reapply-highlights!))
          (catch :default error
            (close-lattice!)
            (reset! lattice-error
                    (tr :visualizer.lattice.error
                        {:stage "draw-lattice"
                         :error (or (some-> error .-message)
                                    (str error))}))))))))

(defn- redraw!
  [scale-data width height]
  (when-let [timeout @draw-timeout]
    (js/clearTimeout timeout)
    (reset! draw-timeout nil))
  (reset! lattice-error nil)
  (close-lattice!)
  (reset! draw-timeout
          (js/setTimeout
           (fn []
             (reset! draw-timeout nil)
             (draw-now! scale-data width height))
           100)))

(defn- node-size
  [fullscreen?]
  (when-let [node (js/document.getElementById host-id)]
    (let [rect (.getBoundingClientRect node)
          width (.-width rect)
          height (.-height rect)]
      (when (and width (pos? width))
        (if fullscreen?
          (when (and height (pos? height))
            {:width (Math/floor width)
             :height (Math/floor height)})
          (let [side (max 220 (Math/floor (min 640 width)))]
            {:width side
             :height side}))))))

(defn- redraw-for-resize!
  []
  (let [props @latest-props
        size (node-size (:fullscreen? props))]
    (when-let [{:keys [width height]} size]
      (when (or (not= width @current-width)
                (not= height @current-height))
        (reset! current-width width)
        (reset! current-height height)
        (redraw! (:scale-data props) width height)))))

(defn- redraw-for-scale!
  []
  (let [props @latest-props
        size (or (node-size (:fullscreen? props))
                 (when (and @current-width @current-height)
                   {:width @current-width
                    :height @current-height}))]
    (when-let [{:keys [width height]} size]
      (reset! current-width width)
      (reset! current-height height)
      (redraw! (:scale-data props) width height))))

(defn lattice-view
  [props]
  (r/create-class
   {:component-did-mount
    (fn [this]
      (reset! current-width nil)
      (reset! current-height nil)
      (reset! lattice-error nil)
      (reset! latest-props (r/props this))
      (let [handler (fn [_]
                      (when-let [timeout @resize-timeout]
                        (js/clearTimeout timeout))
                      (reset! resize-timeout
                              (js/setTimeout
                               #(do
                                  (reset! resize-timeout nil)
                                  (redraw-for-resize!))
                               150)))]
        (reset! resize-handler handler)
        (js/window.addEventListener "resize" handler))
      (when-let [{:keys [width height]} (node-size (:fullscreen? props))]
        (reset! current-width width)
        (reset! current-height height)
        (redraw! (:scale-data props) width height)))

    :component-did-update
    (fn [this old-argv _old-state _old-snapshot]
      (let [old-props (first old-argv)
            new-props (r/props this)]
        (reset! latest-props new-props)
        (when (or (not= (:scale-data old-props) (:scale-data new-props))
                  (not= (:fullscreen? old-props) (:fullscreen? new-props)))
          (redraw-for-scale!))))

    :component-will-unmount
    (fn [_]
      (when-let [timeout @draw-timeout]
        (js/clearTimeout timeout)
        (reset! draw-timeout nil))
      (when-let [timeout @resize-timeout]
        (js/clearTimeout timeout)
        (reset! resize-timeout nil))
      (when-let [handler @resize-handler]
        (js/window.removeEventListener "resize" handler)
        (reset! resize-handler nil))
      (close-lattice!)
      (reset! current-width nil)
      (reset! current-height nil)
      (reset! lattice-error nil)
      (reset! latest-props nil))

    :reagent-render
    (fn [props]
      (let [fullscreen? (:fullscreen? props)]
      [:div {:id host-id
             :data-testid "harmonic-experience-lattice"
             :role "img"
             :aria-label (tr :harmonic-experience.lattice.aria)
             :style (if fullscreen?
                      {:width "100%"
                       :height "100%"
                       :max-width "none"
                       :margin 0
                       :background-color "#000000"
                       :overflow "hidden"}
                      {:width "100%"
                       :max-width "640px"
                       :margin "0 auto"
                       :background-color "#000000"
                       :overflow "hidden"})}
       (when-let [error @lattice-error]
         [:p {:role "alert"
              :data-testid "harmonic-experience-lattice-error"
              :style {:margin 0
                      :padding 12
                      :color "#ffb3b3"}}
          error])]))}))
