(ns wilson-tunings.design-system-visualizers
  "Live visualizer specimens for the design-system pages.

  The samples use white canvases, plum lines, and the seed palette for note and
  cell highlights. They are self-contained: they do not register with the
  editor's runtime visualizer adapters."
  (:require
   [erv.mos.core :as mos]
   [erv.utils.exact :as exact]
   [erv.utils.ratios :refer [ratios->scale]]
   [erv.visualizers.horogram.v1.horogram :as horogram]
   [erv.visualizers.lattice.v1.lattice :as lattice]
   [erv.visualizers.pitch-wheel.v1.pitch-wheel :as pitch-wheel]
   [reagent.core :as r]))

(def ^:private sample-background [255 255 255])
(def ^:private sample-line [30 0 30])

(def seed-rgb
  {:plum [30 0 30]
   :blue [0 140 255]
   :cyan [0 190 190]
   :orange [255 135 60]
   :pink [255 80 150]
   :yellow [255 220 0]})

(defn- ratio
  [value]
  (exact/parse-ratio value))

(def ^:private sample-period (ratio "2"))

(def ^:private sample-scale
  (ratios->scale sample-period
                 (map ratio ["1" "9/8" "5/4" "4/3" "3/2" "5/3" "15/8"])))

(def ^:private sample-scale-data
  {:meta {:period sample-period
          :size (count sample-scale)
          :scl/name "Spectrum sample"}
   :scale sample-scale})

(defn- note-for
  [ratio-string]
  (some (fn [note]
          (when (= ratio-string
                   (exact/exact->string (:bounded-ratio note)))
            note))
        sample-scale))

(def ^:private highlight-notes
  (mapv (fn [[ratio-string group-id color]]
          {:ratio (:bounded-ratio (note-for ratio-string))
           :group-id group-id
           :color color
           :stroke-weight 5})
        [["9/8" ::orange (:orange seed-rgb)]
         ["5/4" ::pink (:pink seed-rgb)]
         ["3/2" ::blue (:blue seed-rgb)]
         ["5/3" ::cyan (:cyan seed-rgb)]]))

(def ^:private horogram-sample-data
  (delay
    (let [scales (->> (mos/gen->scale-data-vec 1.618 2 :max-len 100)
                      (drop 1)
                      (take 8)
                      vec)
          patterns (mapv #(get-in % [:meta :mos/pattern]) scales)]
      {:scales scales
       :base-colors (horogram/ls-patterns->base-colors
                     {:Ls-patterns patterns
                      :L-color (:orange seed-rgb)
                      :s-color (:blue seed-rgb)})})))

(defn- apply-highlights!
  [add-fn state*]
  (doseq [{:keys [ratio group-id color stroke-weight]} highlight-notes]
    (add-fn state* {:ratio ratio
                    :group-id group-id
                    :color color
                    :stroke-weight stroke-weight})))

(def ^:private pitch-wheel-host-id "design-system-pitch-wheel-sample")
(def ^:private lattice-host-id "design-system-lattice-sample")
(def ^:private horogram-host-id "design-system-horogram-sample")

(defn- draw-pitch-wheel!
  []
  (let [state* (pitch-wheel/draw!
                {:id ::pitch-wheel
                 :host pitch-wheel-host-id
                 :scale-data sample-scale-data
                 :background-color sample-background
                 :line-color sample-line
                 :text-type :ratios
                 :label-size 14
                 :frame-rate 24})]
    (apply-highlights! pitch-wheel/add-played-ratio state*)
    state*))

(defn- draw-lattice!
  []
  (let [state* (lattice/draw-lattice
                {:id ::lattice
                 :host lattice-host-id
                 :scale-data sample-scale-data
                 :width 600
                 :height 600
                 :text-type :ratios
                 :background-color sample-background
                 :line-color sample-line
                 :frame-rate 24})]
    (apply-highlights! lattice/add-played-ratio state*)
    state*))

(defn- draw-horogram!
  []
  (let [{:keys [scales base-colors]} @horogram-sample-data
        state* (horogram/draw-horogram
                {:id ::horogram
                 :host horogram-host-id
                 :scale-data scales
                 :title "Spectrum MOS"
                 :width 600
                 :height 600
                 :frame-rate 24
                 :background-color sample-background
                 :line-color sample-line
                 :base-cell-colors base-colors})
        selected-ring (min 4 (dec (count scales)))]
    (horogram/set-ring-border-color state* selected-ring (:yellow seed-rgb))
    (horogram/set-cell-color state* selected-ring 0 (:cyan seed-rgb))
    (horogram/set-cell-color state* selected-ring 1 (:pink seed-rgb))
    state*))

(defn- visualizer-component
  [{:keys [host-id draw! close! mount-delay-ms]}]
  (let [timeout-id (atom nil)]
    (r/create-class
     {:component-did-mount
      (fn [_]
        (reset! timeout-id
                (js/setTimeout
                 (fn []
                   (reset! timeout-id nil)
                   (try
                     (draw!)
                     (catch :default error
                       (js/console.error "Visualizer specimen failed"
                                         host-id error))))
                 mount-delay-ms)))
      :component-will-unmount
      (fn [_]
        (when-let [timeout-id* @timeout-id]
          (js/clearTimeout timeout-id*)
          (reset! timeout-id nil))
        (close!))
      :reagent-render
      (fn [_]
        [:div {:id host-id
               :style {:width 600 :height 600}}])})))

(def pitch-wheel-sample
  (visualizer-component
   {:host-id pitch-wheel-host-id
    :draw! draw-pitch-wheel!
    :close! #(pitch-wheel/close-pitch-wheel! ::pitch-wheel)
    :mount-delay-ms 0}))

(def lattice-sample
  (visualizer-component
   {:host-id lattice-host-id
    :draw! draw-lattice!
    :close! #(lattice/close-lattice! ::lattice)
    :mount-delay-ms 150}))

(def horogram-sample
  (visualizer-component
   {:host-id horogram-host-id
    :draw! draw-horogram!
    :close! #(horogram/close-horogram! ::horogram)
    :mount-delay-ms 300}))
