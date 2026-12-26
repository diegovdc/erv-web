(ns wilson-tunings.design-system-tailwind-themes
  "Shared themeable design-system candidates.

  Spectrum, Nocturne, and Terrain all render the same page and components.
  The page wrapper supplies one theme class; that class only changes semantic
  role tokens. Existing tool views remain unchanged."
  (:require
   [wilson-tunings.design-system-visualizers :as design-system-visualizers]
   [wilson-tunings.utils :refer [href]]))

(def section-links
  [["foundations" "Foundations"]
   ["typography" "Type & code"]
   ["buttons" "Buttons & tabs"]
   ["forms" "Forms"]
   ["visualizers" "Visualizers"]
   ["data" "Tables & badges"]
   ["feedback" "Alerts"]
   ["overlays" "Overlays"]
   ["rules" "Normalization rules"]
   ["exceptions" "Exceptions"]])

(def base-color-tokens
  [{:name "ink"
    :value "#333333"
    :swatch "bg-ink"
    :usage "Primary text and headings."}
   {:name "ink-muted"
    :value "#666666"
    :swatch "bg-ink-muted"
    :usage "Secondary and helper text."}
   {:name "ink-inverse"
    :value "#ffffff"
    :swatch "bg-ink-inverse"
    :usage "Text on filled controls."}
   {:name "surface"
    :value "#ffffff"
    :swatch "bg-surface"
    :usage "Panels, controls, and table cells."}
   {:name "surface-muted"
    :value "#eeeeee"
    :swatch "bg-surface-muted"
    :usage "Table headers, neutral fills, and code."}
   {:name "canvas"
    :value "#f2f2f2"
    :swatch "bg-canvas"
    :usage "Page background."}
   {:name "line"
    :value "#999999"
    :swatch "bg-line"
    :usage "Interactive control borders."}
   {:name "line-soft"
    :value "#dddddd"
    :swatch "bg-line-soft"
    :usage "Panel, table, and section dividers."}])

(def spectrum-color-tokens
  [{:name "Spectrum blue"
    :value "#1e8ce1"
    :swatch "bg-spectrum-blue"
    :usage "Focus, control accents, dropdown carets, and badge accents."}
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
    :usage "Active tabs, links, and text on tints."}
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
    :usage "CTA buttons and control/focus accents."}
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
    :usage "Active tabs, links, and text on tints."}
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
    :usage "CTA buttons, active tabs, links, and text on tints."}
   {:name "Terrain green"
    :value "#00873c"
    :swatch "bg-terrain-green"
    :usage "Focus, control accents, dropdown carets, and badge accents."}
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

(def theme-order
  [:spectrum :nocturne :terrain])

(def seed-color-tokens
  [{:name "seed/plum"
    :value "#1e001e"
    :swatch "bg-seed-plum"
    :usage "Visualizer line color; piano-icon case and horogram ink."}
   {:name "seed/blue"
    :value "#008cff"
    :swatch "bg-seed-blue"
    :usage "Piano-icon white key; small-interval seed."}
   {:name "seed/cyan"
    :value "#00bebe"
    :swatch "bg-seed-cyan"
    :usage "Horogram cool highlight after blue; highlighted cells and notes."}
   {:name "seed/orange"
    :value "#ff873c"
    :swatch "bg-seed-orange"
    :usage "Piano-icon black key; large-interval seed."}
   {:name "seed/favorite pink"
    :value "#ff5096"
    :swatch "bg-seed-pink"
    :usage "Favorite heart; warm highlight after orange."}
   {:name "seed/yellow"
    :value "#ffdc00"
    :swatch "bg-seed-yellow"
    :usage "Selected-ring border in the horogram."}])

(def type-tokens
  [{:class "ui-title"
    :label "Page title"
    :size "30px"
    :sample "Scale editor"}
   {:class "ui-heading"
    :label "Section heading"
    :size "20px"
    :sample "Scale details"}
   {:class "ui-subheading"
    :label "Subsection heading"
    :size "16px"
    :sample "Transformation chain"}
   {:class "ui-copy"
    :label "Body copy"
    :size "14px"
    :sample "The current scale is built from the generator and transformation steps."}
   {:class "ui-meta"
    :label "Interface / helper"
    :size "12px"
    :sample "Save this scale to the library."}
   {:class "text-2xs"
    :label "Dense table / micro"
    :size "11px"
    :sample "0: 1/1 · 1: 3/2 · 2: 5/4"}])

(def weight-tokens
  [["font-normal" "Normal · 400"]
   ["font-medium" "Medium · 500"]
   ["font-semibold" "Semibold · 600"]])

(def spacing-steps
  [["0" "0px" "w-0"]
   ["0.5" "2px" "w-0.5"]
   ["1" "4px" "w-1"]
   ["1.5" "6px" "w-1.5"]
   ["2" "8px" "w-2"]
   ["3" "12px" "w-3"]
   ["4" "16px" "w-4"]
   ["5" "20px" "w-5"]
   ["6" "24px" "w-6"]
   ["8" "32px" "w-8"]
   ["10" "40px" "w-10"]
   ["20" "80px" "w-20"]])

(def overview-metrics
  [{:value "6"
    :label "theme UI colors"
    :note "role tokens, not page hexes"}
   {:value "6"
    :label "seed data colors"
    :note "visualizer ink and highlights"}
   {:value "3"
    :label "live visualizers"
    :note "white canvas and plum lines"}
   {:value "37"
    :label "shared selectors"
    :note "one ui-* vocabulary"}])

(def rules-to-use
  ["Use ui-* classes for chrome and shared visual behavior; apply ui-theme plus one theme class."
   "Use theme role tokens for controls, focus, carets, CTAs, table rules, badges, and alerts."
   "Use seed tokens for visualizer lines and data highlights; keep them separate from general UI chrome."
   "Use semantic tokens for color instead of raw hex values."
   "Use the shared size, weight, radius, and shadow scale."])

(def rules-to-retire
  ["Ad-hoc inline :style maps for buttons, inputs, panels, and tables."
   "Per-page modal shells and independent close controls."
   "One-off border colors, radii, shadows, and 10px-spacing values."
   "Mixing browser-default controls with locally styled controls."
   "Using seed/data colors as general UI chrome."])

(def legacy-collapse-rows
  [["Text color"
    "#111, #333, #555, #666, #777"
    "ink, ink-muted, ink-inverse"]
   ["Borders"
    "#999, #bbb, #ccc, #ddd, #d99"
    "line, line-soft, alert variants"]
   ["Surfaces"
    "#fff, #eee, #fafafa, #f7f7f7"
    "surface, surface-muted, canvas"]
   ["Type"
    "11–20px with a 13px outlier"
    "2xs, xs, sm, base, xl, display"]
   ["Shape"
    "2px and 3px radii; several shadows"
    "ui radius, full radius, modal shadow"]])

(def exceptions
  ["Visualizer data colors use the seed palette: white canvases, plum lines, and seed-colored note or cell highlights. They are demonstrated in the Visualizers section and stay separate from theme UI chrome."
   "Sticky table headers/columns, especially in the Beating Analyzer and intervalic table, keep their layout-specific behavior. They should inherit table tokens where that can be done without changing the data interaction."
   "Beating Analyzer's page-level invert filter and canvas/SVG drawing are out of scope for this pass."
   "Tailwind preflight is intentionally not loaded yet. A scoped body rule only affects pages using ui-page; existing views and the old global stylesheet remain untouched until the views are migrated."])

(defn- section
  [id title lead & body]
  (into [:section {:id id :class "space-y-4"}
         [:div {:class "space-y-1"}
          [:h2 {:class "ui-heading"} title]
          [:p {:class "ui-lead"} lead]]]
        body))

(defn- subsection
  [title & body]
  (into [:div {:class "space-y-2"}
         [:h3 {:class "ui-subheading"} title]]
        body))

(defn- bullet-list
  [items]
  [:ul {:class "m-0 list-inside list-disc space-y-1 ps-4"}
   (for [[index item] (map-indexed vector items)]
     ^{:key index} [:li item])])

(defn- specimen
  [title classes & body]
  (into [:div {:class "ui-panel space-y-3"}
         [:div {:class "flex flex-wrap items-baseline justify-between gap-2"}
          [:h3 {:class "ui-subheading"} title]
          [:code {:class "font-mono text-2xs text-ink-muted"} classes]]]
        body))

(defn- metric-card
  [{:keys [value label note]}]
  [:div {:class "ui-panel space-y-1"}
   [:div {:class "text-xl font-semibold text-ink"} value]
   [:div {:class "ui-meta"} label]
   [:div {:class "ui-meta"} note]])

(defn- color-card
  [{:keys [name value swatch usage]}]
  [:div {:class "flex items-center gap-3 rounded-ui border border-line-soft bg-surface p-2"}
   [:span {:class (str "block h-10 w-10 shrink-0 rounded-ui border border-line-soft " swatch)
           :aria-hidden "true"}]
   [:span {:class "min-w-0"}
    [:span {:class "block text-xs font-semibold text-ink"} name]
    [:span {:class "block font-mono text-2xs text-ink-muted"} value]
    [:span {:class "block text-xs text-ink-muted"} usage]]])

(defn- type-row
  [{:keys [class label size sample]}]
  [:div {:class "flex flex-wrap items-baseline justify-between gap-2"}
   [:span {:class class} sample]
   [:span {:class "ui-meta"} (str label " · " size " · " class)]])

(defn- weight-row
  [[class label]]
  [:div {:class "flex flex-wrap items-baseline justify-between gap-2"}
   [:span {:class class} "Sample text"]
   [:span {:class "ui-meta"} (str label " · " class)]])

(defn- spacing-row
  [[token px bar]]
  [:div {:class "flex items-center gap-3"}
   [:code {:class "w-20 font-mono text-2xs text-ink-muted"} (str "space-" token)]
   [:span {:class (str "h-2 rounded-full bg-accent " bar)}]
   [:span {:class "font-mono text-2xs text-ink-muted"} px]])

(defn- data-table
  "Sample rows for the table specimens."
  [table-class]
  [:div {:class "overflow-x-auto"}
   [:table {:class table-class}
    [:thead
     [:tr
      [:th "Degree"]
      [:th "Ratio"]
      [:th "Cents"]
      [:th "Note"]]]
    [:tbody
     (for [[degree ratio cents note]
           [["0" "1/1" "0.00" "unison"]
            ["1" "9/8" "203.91" "major second"]
            ["2" "5/4" "386.31" "major third"]]]
       ^{:key degree}
       [:tr
        [:td degree]
        [:td ratio]
        [:td cents]
        [:td note]])]]])

(defn- color-grid
  [tokens]
  [:div {:class "grid gap-2 sm:grid-cols-2 lg:grid-cols-3"}
   (for [token tokens]
     ^{:key (:name token)} [color-card token])])

(defn- overview
  [theme]
  (section "overview"
           "Overview"
           (str "This is the " (:label theme) " theme variant of the normalized Tailwind candidate. The page and components are shared; only the theme role tokens change. The seed palette drives the visualizer specimens.")
           [:div {:class "grid gap-3 sm:grid-cols-2 lg:grid-cols-4"}
            (for [metric overview-metrics]
              ^{:key (:label metric)} [metric-card metric])]
           [:div {:class "ui-alert"}
            "Switch themes above to compare. Views are not changed in this pass; the neutral normalized page and legacy inventory remain available."]))

(defn- foundations
  [theme]
  (section "foundations"
           "Foundations"
           "A small shared vocabulary replaces the current mix of ad-hoc colors, sizes, spacing, radii, and shadows."
           (subsection "Base neutrals"
                       [:p {:class "ui-copy"}
                        "White and black remain the base theme. These neutral tokens cover text, surfaces, and dividers."]
                       [color-grid base-color-tokens])
           (subsection (str (:label theme) " UI")
                       [:p {:class "ui-copy"}
                        "Six theme colors cover focus, controls, carets, table rules, warnings, selection, and errors. Switching the theme class swaps this token set for the shared components."]
                       [color-grid (:color-tokens theme)])
           (subsection "Seed data"
                       [:p {:class "ui-copy"}
                        "Six seed colors stay with the visualizers: plum ink for lines, blue and orange for interval seeds, cyan and favorite pink for highlighted notes and cells, and yellow for the selected ring."]
                       [color-grid seed-color-tokens])
           (subsection "Type scale"
                       [:p {:class "ui-copy"}
                        "Six sizes replace the 11–20px drift; 13px is retired. Body copy is 14px, controls and helper text are 12px, and 11px is reserved for dense tables or micro labels."]
                       [:div {:class "ui-panel space-y-3"}
                        (for [token type-tokens]
                          ^{:key (:label token)} [type-row token])
                        [:div {:class "border-t border-line-soft pt-3"}
                         (for [token weight-tokens]
                           ^{:key (first token)} [weight-row token])]] )
           (subsection "Spacing"
                       [:p {:class "ui-copy"}
                        "Use this subset of Tailwind's 4px spacing scale. Component internals define their own control padding, but layouts and gaps should round to these steps instead of using one-off values."]
                       [:div {:class "ui-panel space-y-2"}
                        (for [step spacing-steps]
                          ^{:key (first step)} [spacing-row step])])
           (subsection "Shape and depth"
                       [:div {:class "grid gap-3 sm:grid-cols-3"}
                        [:div {:class "ui-panel space-y-2"}
                         [:h3 {:class "ui-subheading"} "2px radius"]
                         [:div {:class "h-12 w-24 rounded-ui border border-line bg-surface"}]
                         [:p {:class "ui-meta"} "Buttons, fields, panels, tables, badges, and modals."]]
                        [:div {:class "ui-panel space-y-2"}
                         [:h3 {:class "ui-subheading"} "Full radius"]
                         [:div {:class "h-12 w-12 rounded-full border border-line bg-surface"}]
                         [:p {:class "ui-meta"} "Dots, counters, and circular indicators only."]]
                        [:div {:class "ui-panel space-y-2"}
                         [:h3 {:class "ui-subheading"} "Modal shadow"]
                         [:div {:class "h-12 w-24 rounded-ui border border-line bg-surface shadow-modal"}]
                         [:p {:class "ui-meta"} "One shadow, for modal surfaces only."]]])))

(defn- typography
  []
  (section "typography"
           "Type & code"
           "The shared text classes establish hierarchy without per-view font sizes or margins."
           [:div {:class "ui-panel space-y-3"}
            [:h2 {:class "ui-heading"} "A section heading"]
            [:h3 {:class "ui-subheading"} "A subsection heading"]
            [:p {:class "ui-copy"}
             "Body copy explains the current scale and the next action. Links use the shared "
             [:a {:class "ui-link" :href (href :routes/home)} "route link"] " treatment."]
            [:p {:class "ui-meta"}
             "Secondary helper text and metadata stay in the muted ink tone."]
            [:p {:class "ui-copy"}
             "Inline " [:code {:class "ui-code"} "code"] " uses the shared mono style. Output blocks use the same neutral fill:"]]
           [:pre {:class "ui-pre"}
            "(scale-data {:scale [1/1 9/8 5/4]})\n;; shared preformatted block"]) )

(defn- buttons
  []
  (section "buttons"
           "Buttons & tabs"
           "CTA buttons use the theme CTA color with white text, default outlines use the control color, danger uses the danger color with white text, and active tabs use the strong color. Hover, focus, and disabled behavior is defined once."
           (specimen "Button hierarchy"
                     "ui-button · ui-button--primary · ui-button--ghost · ui-button--danger"
                     [:div {:class "flex flex-wrap items-center gap-2"}
                      [:button {:type "button" :class "ui-button ui-button--primary"} "Save scale"]
                      [:button {:type "button" :class "ui-button"} "Cancel"]
                      [:button {:type "button" :class "ui-button ui-button--ghost"} "Reset"]
                      [:button {:type "button" :class "ui-button ui-button--danger"} "Delete scale"]])
           (specimen "Sizes, icons, and tabs"
                     "ui-button--sm · ui-icon-button · ui-tab"
                     [:div {:class "space-y-4"}
                      [:div {:class "flex flex-wrap items-center gap-2"}
                       [:button {:type "button" :class "ui-button ui-button--sm"} "Small action"]
                       [:button {:type "button" :class "ui-button ui-button--primary ui-button--sm"} "Small primary"]
                       [:button {:type "button" :class "ui-button ui-button--sm" :disabled true} "Disabled"]
                       [:button {:type "button" :class "ui-icon-button" :aria-label "Add tab"} "+"]
                       [:button {:type "button" :class "ui-icon-button" :aria-label "Close"} "×"]]
                      [:div {:role "tablist" :aria-label "Scale tabs" :class "flex flex-wrap gap-1"}
                       [:button {:type "button" :role "tab" :aria-selected true
                                 :class "ui-tab ui-tab--active"} "1"]
                       [:button {:type "button" :role "tab" :aria-selected false
                                 :class "ui-tab"} "2"]
                       [:button {:type "button" :role "tab" :aria-selected false
                                 :class "ui-tab"} "3"]]])))

(defn- forms
  []
  (section "forms"
           "Forms"
           "Fields share one label, control, help, focus, and disabled treatment. Theme control borders and dropdown carets, warning text-input carets, and selection checkbox accents keep controls readable."
           [:div {:class "ui-panel grid gap-4 md:grid-cols-2"}
            [:label {:class "ui-field"}
             [:span {:class "ui-label"} "Scale name"]
             [:input {:class "ui-input" :type "text" :placeholder "12-tone just"}]]
            [:label {:class "ui-field"}
             [:span {:class "ui-label"} "Period"]
             [:select {:class "ui-select" :default-value "2"}
              [:option {:value "2"} "2/1"]
              [:option {:value "3"} "3/1"]
              [:option {:value "4"} "4/1"]]]
            [:label {:class "ui-field md:col-span-2"}
             [:span {:class "ui-label"} "Description"]
             [:textarea {:class "ui-textarea" :rows 3
                         :placeholder "What makes this scale useful?"}]
             [:span {:class "ui-meta"} "Optional. Shown in saved libraries and share links."]]
            [:label {:class "flex items-center gap-2 text-xs text-ink"}
             [:input {:class "ui-check" :type "checkbox" :default-checked true}]
             "Include supertuning notes"]
            [:label {:class "ui-field"}
             [:span {:class "ui-label"} "Read-only field"]
             [:input {:class "ui-input" :type "text" :default-value "10 steps" :disabled true}]]]))

(defn- visualizer-card
  [id title note body]
  [:div {:id id
         :class "ui-panel ui-panel--flush overflow-hidden"}
   [:div {:class "space-y-1 border-b border-line-soft p-3"}
    [:h3 {:class "ui-subheading"} title]
    [:p {:class "ui-meta"} note]]
   [:div {:class "overflow-x-auto bg-surface"}
    [:div {:class "flex min-w-[600px] justify-center"} body]]])

(defn- visualizers-section
  []
  (section "visualizers"
           "Visualizers"
           "The pitch wheel, lattice, and horogram examples use white canvases and plum seed ink. Their highlighted notes and cells use the seed palette; the page chrome around them uses the active theme palette."
           [:div {:class "grid gap-4 xl:grid-cols-2"}
            [visualizer-card
             "pitch-wheel-sample"
             "Pitch wheel"
             "White canvas · plum lines · highlights: 9/8 orange, 5/4 favorite pink, 3/2 blue, 5/3 cyan."
             [design-system-visualizers/pitch-wheel-sample]]
            [visualizer-card
             "lattice-sample"
             "Lattice"
             "Same 5-limit sample scale with the same seed-palette note highlights."
             [design-system-visualizers/lattice-sample]]]
           [:div {:class "mx-auto w-full max-w-[634px]"}
            [visualizer-card
             "horogram-sample"
             "Horogram"
             "Eight φ-MOS rings: seed blue/orange base cells, cyan/favorite-pink active cells, and a yellow selected-ring border."
             [design-system-visualizers/horogram-sample]]]))

(defn- data-section
  []
  (section "data"
           "Tables & badges"
           "Base and dense tables share the same structure and use the theme table color for rules and header tint. Badges use a subtle control tint; semantic status belongs in alerts."
           (specimen "Base table"
                     "ui-panel--flush · ui-table"
                     [:div {:class "ui-panel--flush"} [data-table "ui-table"]])
           (specimen "Dense table"
                     "ui-panel--flush · ui-table ui-table--compact"
                     [:div {:class "ui-panel--flush"} [data-table "ui-table ui-table--compact"]])
           (specimen "Badges"
                     "ui-badge"
                     [:div {:class "flex flex-wrap items-center gap-2"}
                      [:span {:class "ui-badge"} "13 notes"]
                      [:span {:class "ui-badge"} "rational"]
                      [:span {:class "ui-badge"} "saved"]
                      [:span {:class "ui-badge"} "selected"]])))

(defn- feedback
  []
  (section "feedback"
           "Alerts"
           "Use alerts for semantic feedback. The theme danger and warning roles carry danger and warning; neutral alerts stay neutral."
           [:div {:class "space-y-2"}
            [:div {:class "ui-alert"}
             "A neutral notice uses the default surface treatment."]
            [:div {:class "ui-alert ui-alert--danger"}
             "This scale has no 1/1 (period) note. Normalize the scale before exporting."]
            [:div {:class "ui-alert ui-alert--warning"}
             "Some mapping degrees skip notes outside the supertuning."]]))

(defn- overlays
  []
  (section "overlays"
           "Overlays"
           "One modal surface and header treatment replace the per-view shells. The real backdrop is fixed and full-screen; this preview shows the modal over the overlay color."
           (specimen "Modal"
                     "ui-modal-backdrop · ui-modal · ui-modal-header · ui-modal-title · ui-modal-body"
                     [:div {:class "flex justify-center rounded-ui bg-overlay p-6"}
                      [:div {:class "ui-modal max-w-md"}
                       [:div {:class "ui-modal-header"}
                        [:h3 {:class "ui-modal-title"} "Name this scale"]
                        [:button {:type "button" :class "ui-icon-button"
                                  :aria-label "Close modal"} "×"]]
                       [:div {:class "ui-modal-body space-y-3"}
                        [:p {:class "ui-copy"}
                         "Keep the scale name short. It is used in saved libraries and share links."]
                        [:label {:class "ui-field"}
                         [:span {:class "ui-label"} "Scale name"]
                         [:input {:class "ui-input" :type "text"
                                  :placeholder "12-tone just"}]]
                        [:div {:class "flex justify-end gap-2 pt-2"}
                         [:button {:type "button" :class "ui-button"} "Cancel"]
                         [:button {:type "button" :class "ui-button ui-button--primary"} "Save"]]]]])))

(defn- rules
  []
  (section "rules"
           "Normalization rules"
           "The goal is fewer decisions and shared behavior, not just fewer colors. These rules are the contract for migrating the views."
           [:div {:class "grid gap-4 md:grid-cols-2"}
            [:div {:class "ui-panel space-y-2"}
             [:h3 {:class "ui-subheading"} "Use"]
             [bullet-list rules-to-use]]
            [:div {:class "ui-panel space-y-2"}
             [:h3 {:class "ui-subheading"} "Retire"]
             [bullet-list rules-to-retire]]]
           (subsection "How the legacy drift collapses"
                       [:div {:class "ui-panel--flush"}
                        [:div {:class "overflow-x-auto"}
                         [:table {:class "ui-table ui-table--compact"}
                          [:thead
                           [:tr
                            [:th "Area"]
                            [:th "Legacy drift"]
                            [:th "Normalized"]]]
                          [:tbody
                           (for [[area legacy normalized] legacy-collapse-rows]
                             ^{:key area}
                             [:tr
                              [:td area]
                              [:td legacy]
                              [:td normalized]])]]]])))

(defn- exceptions-section
  []
  (section "exceptions"
           "Exceptions"
           "Some visual language carries domain meaning or browser-level behavior. Those cases are intentionally kept out of the first normalization pass and should get dedicated treatment when their views are migrated."
           [:div {:class "ui-panel space-y-3"}
            (bullet-list exceptions)]
           [:p {:class "ui-copy"}
            "After review, the migration sequence should be: shared controls and panels, then page shells, then data tables, then the visualizer-specific colors and canvas art. The raw inventory stays available for comparison."]))

(defn- theme-switcher
  [current-theme]
  [:nav {:aria-label "Design system themes"
         :class "flex flex-wrap items-center gap-2"}
   [:span {:class "ui-meta"} "Theme"]
   (for [theme-id theme-order
         :let [theme (get themes theme-id)
               active? (= (:id current-theme) theme-id)]]
     ^{:key theme-id}
     [:a {:class (str "ui-tab no-underline text-xs" (when active? " ui-tab--active"))
          :href (href (:route-name theme))
          :aria-current (when active? "page")}
      (:label theme)])])

(defn screen
  [theme]
  [:div {:class (str "ui-page ui-theme " (:scope theme))}
   [:div {:class "mx-auto max-w-7xl space-y-10"}
    [:header {:class "space-y-3"}
     [:div {:class "flex flex-wrap items-center justify-between gap-2"}
      [:span {:class "ui-badge"} (str "Tailwind candidate · " (:label theme))]
      [:div {:class "flex flex-wrap items-center gap-4"}
       [:a {:class "ui-link text-xs" :href (href :routes/home)} "Home"]
       [:a {:class "ui-link text-xs"
            :href (href :routes/design-system-tailwind)}
        "Normalized neutral"]
       [:a {:class "ui-link text-xs"
            :href (href :routes/design-system-palettes)}
        "Color palettes"]
       [:a {:class "ui-link text-xs" :href (href :routes/design-system)}
        "Legacy raw inventory"]]]
     [:h1 {:class "ui-title"} (str (:label theme) " UI system")]
     [:p {:class "ui-lead"}
      (str "A " (:label theme) "-palette variant of the normalized Tailwind vocabulary. The page and components are shared; only the theme role tokens change. Live white-canvas visualizers use the seed palette.")]
     [theme-switcher theme]
     [:nav {:aria-label "Design system sections" :class "flex flex-wrap gap-x-4 gap-y-1"}
      (for [[id label] section-links]
        ^{:key id}
        [:a {:class "ui-link text-xs" :href (str "#" id)} label])]]
    [overview theme]
    [foundations theme]
    [typography]
    [buttons]
    [forms]
    [visualizers-section]
    [data-section]
    [feedback]
    [overlays]
    [rules]
    [exceptions-section]
    [:footer {:class "ui-meta border-t border-line-soft pt-4"}
     (str "Existing views are unchanged. The " (:label theme) " theme is for review alongside the neutral normalized page.")]]])

(defn spectrum-main
  []
  [screen (:spectrum themes)])

(defn nocturne-main
  []
  [screen (:nocturne themes)])

(defn terrain-main
  []
  [screen (:terrain themes)])
