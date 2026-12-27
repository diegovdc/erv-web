(ns wilson-tunings.themes
  "Shared theme registry for UI and visualizer colors.

  A page load selects a UI theme and a visualizer theme independently. The
  theme maps here are also the documentation source for the theme previews."
  (:require [clojure.string :as str]))

(def theme-order
  [:spectrum :nocturne :terrain])

(def spectrum-color-tokens
  [{:name "Spectrum blue"
    :value "#1e8ce1"
    :swatch "bg-spectrum-blue"
    :usage "Focus, control accents, links, dropdown carets, and badge accents."}
   {:name "Spectrum teal"
    :value "#1ebea0"
    :swatch "bg-spectrum-teal"
    :usage "CTA buttons, table rules, and table-header tint."}
   {:name "Spectrum orange"
    :value "#e1871e"
    :swatch "bg-spectrum-orange"
    :usage "Warnings and text-input carets."}
   {:name "Spectrum deep"
    :value "#003241"
    :swatch "bg-spectrum-deep"
    :usage "Active tabs and text on tints."}
   {:name "Spectrum magenta"
    :value "#ff05c3"
    :swatch "bg-spectrum-magenta"
    :usage "Selection and checkbox accent."}
   {:name "Spectrum rose"
    :value "#ff3782"
    :swatch "bg-spectrum-rose"
    :usage "Danger buttons with white text, danger alerts, and error accents."}])

(def nocturne-color-tokens
  [{:name "Nocturne blue"
    :value "#0074ff"
    :swatch "bg-nocturne-blue"
    :usage "CTA buttons, links, and control/focus accents."}
   {:name "Nocturne cyan"
    :value "#00b0ff"
    :swatch "bg-nocturne-cyan"
    :usage "Table rules and table-header tint."}
   {:name "Nocturne coral"
    :value "#ff7e58"
    :swatch "bg-nocturne-coral"
    :usage "Warnings and text-input carets."}
   {:name "Nocturne navy"
    :value "#040054"
    :swatch "bg-nocturne-navy"
    :usage "Active tabs and text on tints."}
   {:name "Nocturne burgundy"
    :value "#540004"
    :swatch "bg-nocturne-burgundy"
    :usage "Selection and checkbox accent."}
   {:name "Nocturne wine"
    :value "#540028"
    :swatch "bg-nocturne-wine"
    :usage "Danger buttons with white text, danger alerts, and error accents."}])

(def terrain-color-tokens
  [{:name "Terrain blue"
    :value "#005096"
    :swatch "bg-terrain-blue"
    :usage "CTA buttons, active tabs, and text on tints."}
   {:name "Terrain green"
    :value "#00873c"
    :swatch "bg-terrain-green"
    :usage "Focus, control accents, links, dropdown carets, and badge accents."}
   {:name "Terrain leaf"
    :value "#008c00"
    :swatch "bg-terrain-leaf"
    :usage "Table rules and table-header tint."}
   {:name "Terrain orange"
    :value "#ff8700"
    :swatch "bg-terrain-orange"
    :usage "Warnings and text-input carets."}
   {:name "Terrain flame"
    :value "#ff5000"
    :swatch "bg-terrain-flame"
    :usage "Selection and checkbox accent."}
   {:name "Terrain red"
    :value "#ff503c"
    :swatch "bg-terrain-red"
    :usage "Danger buttons with white text, danger alerts, and error accents."}])

(def themes
  {:spectrum {:id :spectrum
              :label "Spectrum"
              :scope "ui-spectrum"
              :route-name :routes/design-system-tailwind-spectrum
              :color-tokens spectrum-color-tokens}
   :nocturne {:id :nocturne
              :label "Nocturne"
              :scope "ui-nocturne"
              :route-name :routes/design-system-tailwind-nocturne
              :color-tokens nocturne-color-tokens}
   :terrain {:id :terrain
             :label "Terrain"
             :scope "ui-terrain"
             :route-name :routes/design-system-tailwind-terrain
             :color-tokens terrain-color-tokens}})

(defn theme
  [theme-id]
  (or (get themes theme-id)
      (get themes :spectrum)))

(defn theme-scope
  [theme-id]
  (:scope (theme theme-id)))

(defn random-theme-id
  []
  (rand-nth theme-order))

(defn random-theme
  []
  (theme (random-theme-id)))

(def palettes
  {:spectrum
   {:blue "#1e8ce1"
    :teal "#1ebea0"
    :orange "#e1871e"
    :deep "#003241"
    :magenta "#ff05c3"
    :rose "#ff3782"}
   :nocturne
   {:blue "#0074ff"
    :cyan "#00b0ff"
    :coral "#ff7e58"
    :navy "#040054"
    :wine "#540028"
    :burgundy "#540004"}
   :terrain
   {:blue "#005096"
    :green "#00873c"
    :leaf "#008c00"
    :orange "#ff8700"
    :flame "#ff5000"
    :red "#ff503c"}})

(def visualizer-roles
  {:spectrum {:line :deep
              :base-small :blue
              :base-large :orange
              :highlight-cool :teal
              :highlight-warm :rose
              :selected-ring :magenta}
   :nocturne {:line :navy
              :base-small :blue
              :base-large :coral
              :highlight-cool :cyan
              :highlight-warm :wine
              :selected-ring :burgundy}
   :terrain {:line :blue
             :base-small :green
             :base-large :orange
             :highlight-cool :leaf
             :highlight-warm :red
             :selected-ring :flame}})

(def highlight-cycle-roles
  ;; Highlight-only roles keep active-note highlights distinct from the
  ;; note colors used by the horogram and other visualizers.
  [:highlight-cool :highlight-warm])

(defn- hex->rgb
  [hex]
  (let [h (str/replace hex "#" "")]
    [(js/parseInt (subs h 0 2) 16)
     (js/parseInt (subs h 2 4) 16)
     (js/parseInt (subs h 4 6) 16)]))

(defn visualizer-colors
  [theme-id]
  (let [theme-id (if (contains? themes theme-id) theme-id :spectrum)
        palette (get palettes theme-id)
        role-keys (get visualizer-roles theme-id)
        colors (into {}
                     (map (fn [[role palette-key]]
                            [role (hex->rgb (get palette palette-key))]))
                     role-keys)]
    (assoc colors
           :background [255 255 255]
           :highlight-cycle
           (mapv #(get colors %) highlight-cycle-roles))))

(defn highlight-color
  [theme-id degree]
  (let [cycle (:highlight-cycle (visualizer-colors theme-id))]
    (nth cycle (mod (int (or degree 0)) (count cycle)))))
