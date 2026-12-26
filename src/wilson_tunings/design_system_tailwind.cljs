(ns wilson-tunings.design-system-tailwind
  "A Tailwind-based normalized design-system candidate.

  This page is a review artifact. Existing tool views keep their legacy inline
  styles until this vocabulary is approved and applied to the views."
  (:require
   [wilson-tunings.utils :refer [href]]))

(def section-links
  [["foundations" "Foundations"]
   ["typography" "Type & code"]
   ["buttons" "Buttons & tabs"]
   ["forms" "Forms"]
   ["data" "Tables & badges"]
   ["feedback" "Alerts"]
   ["overlays" "Overlays"]
   ["rules" "Normalization rules"]
   ["exceptions" "Exceptions"]])

(def color-tokens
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
    :value "#ffffff"
    :swatch "bg-canvas"
    :usage "Page background."}
   {:name "line"
    :value "#999999"
    :swatch "bg-line"
    :usage "Interactive control borders."}
   {:name "line-soft"
    :value "#dddddd"
    :swatch "bg-line-soft"
    :usage "Panel, table, and section dividers."}
   {:name "accent"
    :value "#007700"
    :swatch "bg-accent"
    :usage "Links, success, and focus."}
   {:name "danger"
    :value "#aa0000"
    :swatch "bg-danger"
    :usage "Errors and destructive actions."}
   {:name "danger-soft"
    :value "#fff5f5"
    :swatch "bg-danger-soft"
    :usage "Error surfaces."}
   {:name "warning"
    :value "#b8860b"
    :swatch "bg-warning"
    :usage "Warnings and cautions."}
   {:name "warning-soft"
    :value "#fff8e1"
    :swatch "bg-warning-soft"
    :usage "Warning surfaces."}
   {:name "selection"
    :value "#ffc107"
    :swatch "bg-selection"
    :usage "Selected and highlighted state."}
   {:name "overlay"
    :value "#000000aa"
    :swatch "bg-overlay"
    :usage "Modal backdrop."}])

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
  [{:value "334"
    :label "legacy specimens"
    :note "305 use inline styles"}
   {:value "15"
    :label "semantic colors"
    :note "plus transparent/current"}
   {:value "6"
    :label "type sizes"
    :note "three weights; 13px retired"}
   {:value "37"
    :label "shared selectors"
    :note "base classes and variants"}])

(def rules-to-use
  ["Use ui-* classes for chrome and shared visual behavior."
   "Use Tailwind utilities for layout, alignment, and the spacing scale above."
   "Use semantic tokens for color instead of raw hex values."
   "Use the shared size, weight, radius, and shadow scale."])

(def rules-to-retire
  ["Ad-hoc inline :style maps for buttons, inputs, panels, and tables."
   "Per-page modal shells and independent close controls."
   "One-off border colors, radii, shadows, and 10px-spacing values."
   "Mixing browser-default controls with locally styled controls."])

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
  ["Visualizer/data colors encode scale meaning: MIDI dots, harmonic pair cells, intervalic active/repeated cells, lattice nodes and edges, and favorite hearts. They stay local until a visualizer-specific pass."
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
  []
  [:div {:class "grid gap-2 sm:grid-cols-2 lg:grid-cols-3"}
   (for [token color-tokens]
     ^{:key (:name token)} [color-card token])])

(defn- overview
  []
  (section "overview"
           "Overview"
           "This is a normalized candidate built on Tailwind. It reduces the visual vocabulary before the views are migrated."
           [:div {:class "grid gap-3 sm:grid-cols-2 lg:grid-cols-4"}
            (for [metric overview-metrics]
              ^{:key (:label metric)} [metric-card metric])]
           [:div {:class "ui-alert"}
            "Views are not changed in this pass. The existing design-system page remains available as the raw inventory for comparison."]))

(defn- foundations
  []
  (section "foundations"
           "Foundations"
           "A small shared vocabulary replaces the current mix of ad-hoc colors, sizes, spacing, radii, and shadows."
           (subsection "Colors"
                       [:p {:class "ui-copy"}
                        "Fifteen semantic colors cover chrome, states, and alerts. The raw legacy inventory used 63 inline text-color declarations across many near-duplicate values."]
                       [color-grid])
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
           "One button family covers hierarchy, destructive actions, quiet actions, dense controls, icons, and tabs. Hover, focus, and disabled behavior is defined once."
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
           "Fields share one label, control, help, focus, and disabled treatment. Each control is wrapped in the same field stack."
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

(defn- data-section
  []
  (section "data"
           "Tables & badges"
           "Base and dense tables share the same structure. Badges use one neutral treatment; semantic status belongs in alerts."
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
           "Use alerts for semantic feedback. Neutral alerts carry general notices; danger and warning carry their meaning in the border, fill, and text."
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

(defn screen
  []
  [:div {:class "ui-page"}
   [:div {:class "mx-auto max-w-7xl space-y-10"}
    [:header {:class "space-y-3"}
     [:div {:class "flex flex-wrap items-center justify-between gap-2"}
      [:span {:class "ui-badge"} "Tailwind candidate"]
      [:div {:class "flex flex-wrap items-center gap-4"}
       [:a {:class "ui-link text-xs" :href (href :routes/home)} "Home"]
       [:a {:class "ui-link text-xs"
            :href (href :routes/design-system-tailwind-spectrum)}
        "Spectrum UI"]
       [:a {:class "ui-link text-xs"
            :href (href :routes/design-system-tailwind-nocturne)}
        "Nocturne UI"]
       [:a {:class "ui-link text-xs"
            :href (href :routes/design-system-tailwind-terrain)}
        "Terrain UI"]
       [:a {:class "ui-link text-xs"
            :href (href :routes/design-system-palettes)}
        "Color palettes"]
       [:a {:class "ui-link text-xs" :href (href :routes/design-system)}
        "Legacy raw inventory"]]]
     [:h1 {:class "ui-title"} "Normalized UI system"]
     [:p {:class "ui-lead"}
      "A Tailwind-based vocabulary for making the editor and tool pages visually coherent, DRY, and predictable."]
     [:nav {:aria-label "Design system sections" :class "flex flex-wrap gap-x-4 gap-y-1"}
      (for [[id label] section-links]
        ^{:key id}
        [:a {:class "ui-link text-xs" :href (str "#" id)} label])]]
    [overview]
    [foundations]
    [typography]
    [buttons]
    [forms]
    [data-section]
    [feedback]
    [overlays]
    [rules]
    [exceptions-section]
    [:footer {:class "ui-meta border-t border-line-soft pt-4"}
     "Existing views are unchanged in this pass. Migrate them only after this vocabulary is reviewed and approved."]]])

(defn main
  []
  [screen])
