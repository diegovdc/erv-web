(ns wilson-tunings.design-system
  "A static, Reagent-renderable inventory of the styles used by the app.

  This namespace is deliberately self-contained: it reads no app state, mounts
  no visualizer, and has no effects. Render `screen` (or `main`) with Reagent:

      (reagent.dom/render [wilson-tunings.design-system/screen]
                          (.getElementById js/document \"app\"))

  The generated inventory is a de-duplicated list of every hiccup element with
  an inline `:style` map in `src/wilson_tunings`, plus the class-based styles
  copied from `src/_build_hooks/index.html` and the intervalic table. Styles
  that depend on component state are included in each branch that changes the
  style (for example a selected and an unselected tab button).

  Each rendered specimen has a number and its source reference. The number is
  assigned in render order; the source footer shows the first reference and the
  tooltip lists every distinct reference for that exact style."
  (:require [clojure.string :as str]))

;;; ---------------------------------------------------------------------------
;;; Foundations
;;; ---------------------------------------------------------------------------

(def config-padding 10)
(def config-gap 8)
(def config-radius 2)
(def config-border "#999")
(def config-font-family "\"Montserrat\", sans-serif")
(def config-font-family-mono "monospace")

(def spacing-scale [2 4 6 8 10 12 16 20 32 40 80])
(def font-size-scale [11 12 13 14 16 20])
(def radius-scale [2 3 "50%"])
(def modal-width-scale ["100%" 460 480 520 560 600 640 760 1000])
(def z-index-scale [999 1000 1100 1200 1300 1400])

;; These are the literal colors found while inventorying the views and CSS.
;; They are not enforced by a theme; several are one-off legacy states.
(def color-tokens
  [{:name "link / success" :value "#070" :usage "Home links, loaded/success status."}
   {:name "ink" :value "#111" :usage "Icon-button ink."}
   {:name "ink-strong" :value "#333" :usage "Selected tab text; selected tab border."}
   {:name "ink-muted" :value "#555" :usage "Secondary copy and helper labels."}
   {:name "ink-subtle" :value "#666" :usage "The dominant muted-copy color."}
   {:name "ink-faint" :value "#777" :usage "Loading and faint copy."}
   {:name "white" :value "#fff" :usage "Surfaces and primary buttons."}
   {:name "scrim" :value "#000a" :usage "Modal backdrop."}
   {:name "info" :value "blue" :usage "Tips and clickable text."}
   {:name "success" :value "green" :usage "Data-row formula text."}
   {:name "danger" :value "red" :usage "Errors and selected-size emphasis."}
   {:name "warning" :value "#b8860b" :usage "Warnings and search messages."}
   {:name "favorite" :value "#ff5096" :usage "Heart icon."}
   {:name "selection" :value "#ffc107" :usage "Selected secondary-MOS mode."}
   {:name "row-highlight" :value "#fff7d1" :usage "Meru row loaded in MIDI."}
   {:name "active-cell" :value "#ffe58a" :usage "Active intervalic-table cell."}
   {:name "repeated-outline" :value "#d00" :usage "Repeated interval outline."}
   {:name "table-head" :value "#f2f2f2" :usage "Intervalic-table header."}
   {:name "period-column" :value "#f7f7f7" :usage "Intervalic-table period column."}
   {:name "table-variety" :value "#fafafa" :usage "Variety row and preview canvas."}
   {:name "chip" :value "#eee" :usage "Preset tag and interval cell."}
   {:name "border-soft" :value "#ddd" :usage "Section and table chrome."}
   {:name "border-cell" :value "#ccc" :usage "Intervalic-table cell borders."}
   {:name "border-button" :value "#bbb" :usage "Secondary button borders."}
   {:name "border-upload" :value "#b5b5b5" :usage "File-upload pseudo-button."}
   {:name "border-strong" :value "#999" :usage "Panel and modal-adjacent borders."}
   {:name "warning-border" :value "#d99" :usage "Export warning border."}
   {:name "warning-bg" :value "#fff6f6" :usage "Export warning background."}
   {:name "upload-bg" :value "#f0f0f0" :usage "File-upload pseudo-button background."}
   {:name "play-bg" :value "#696" :usage "CPS start/update button."}
   {:name "stop-bg" :value "#FF6666" :usage "CPS stop button."}
   {:name "synth-on" :value "cyan" :usage "Active harmonic-pair cell."}
   {:name "beat-pair-border" :value "orange" :usage "Harmonic-pair cell border."}
   {:name "midi-dot" :value "lightgreen" :usage "MIDI-enabled dot and selected-size cells."}
   {:name "code-bg" :value "lightgray" :usage "Tidal/Scala output blocks."}
   {:name "loader-accent" :value "#008cff" :usage "Meru spinner accent and piano icon."}
   {:name "midi-ink" :value "#1e001e" :usage "MIDI icon and enabled-dot border."}
   {:name "abbreviation-bg" :value "#43A3" :usage "Meru size abbreviation."}
   {:name "black" :value "black" :usage "Table and MOS interval borders."}
   {:name "grey" :value "grey" :usage "Meru data-view divider."}
   {:name "beige" :value "beige" :usage "Beating-analyzer row hover."}
   {:name "transparent" :value "transparent" :usage "Ghost buttons and inactive cells."}
   {:name "current-color" :value "currentColor" :usage "Inline SVG fill."}])

(def base-css
  "/* Global rules from src/_build_hooks/index.html. */
   * {
     font-family: \"Montserrat\", sans-serif;
     box-sizing: border-box;
   }
   .wt__mos-title { margin-bottom: 10px; }
   .wt__credits { font-size: 11px; margin-bottom: 20px; }
   .wt__mos-form { margin-bottom: 10px; }
   .wt__mos-form-input { display: block; }
   .wt__mos-table-interval { background-color: #eee; }
   .wt__mos-table-generate-secondary-mos-button { margin-left: 2px; }
   .wt__mos-secondary-data h4 { margin-bottom: 0; }
   .wt__mos-secondary-data-mos-description { margin-top: 0; }
   .wt__mos-secondary-data-main { margin-bottom: 20px; }
   .wt__mos-secondary-data-main h3 { margin-bottom: 0; }
   .wt__mos-secondary-data-detail { margin-bottom: 10px; }
   .wt__mos-secondary-data-detail-explanation {
     margin-top: 0;
     margin-bottom: 0;
   }
   .wt__mos-secondary-data-button.selected { background-color: #ffc107; }

   /* Beating Analyzer table. */
   .beating-analyzer__table { position: relative; }
   .beating-analyzer__table,
   .beating-analyzer__table th,
   .beating-analyzer__table td {
     border-collapse: collapse;
     border: 1px solid black;
   }
   .beating-analyzer__table th { min-width: 70px; padding: 0 4px; }
   .beating-analyzer__table thead th {
     position: sticky;
     top: 0;
     background: #fff;
     z-index: 1;
   }
   .beating-analyzer__table thead th:nth-child(1),
   .beating-analyzer__table tbody td:nth-child(1) {
     position: sticky;
     left: 0;
     background: #fff;
     z-index: 11;
     width: 100px;
     min-width: 100px;
   }
   .beating-analyzer__table thead th:nth-child(2),
   .beating-analyzer__table tbody td:nth-child(2) {
     position: sticky;
     left: 99px;
     background: #fff;
     z-index: 11;
     min-width: 150px;
   }
   .beating-analyzer__table thead th:nth-child(1),
   .beating-analyzer__table thead th:nth-child(2) { z-index: 12; }
   .beating-analyzer__table thead th::after,
   .beating-analyzer__table tbody td::after {
     content: '';
     position: absolute;
     bottom: -1px;
     right: 0;
     left: 0;
     height: 1px;
     background: #ddd;
   }
   .beating-analyzer__table thead th:nth-child(1)::before,
   .beating-analyzer__table tbody td:nth-child(1)::before,
   .beating-analyzer__table thead th:nth-child(2)::before,
   .beating-analyzer__table tbody td:nth-child(2)::before {
     content: '';
     position: absolute;
     top: 0;
     right: 0;
     bottom: 0;
     width: 1px;
     background: #ddd;
     z-index: 1;
   }
   .beating-analyzer__table tr:hover,
   .beating-analyzer__table tr:hover td:nth-child(1),
   .beating-analyzer__table tr:hover td:nth-child(2) {
     background-color: beige;
   }

   /* Intervalic table, injected by visualizers/intervalic_table.cljs. */
   .wt-intervalic-table {
     border-collapse: collapse;
     font-family: monospace;
     font-size: 11px;
   }
   .wt-intervalic-table th,
   .wt-intervalic-table td {
     border: 1px solid #ccc;
     padding: 2px 5px;
     text-align: right;
     white-space: nowrap;
   }
   .wt-intervalic-table thead th {
     position: sticky;
     top: 0;
     background: #f2f2f2;
     z-index: 1;
   }
   .wt-intervalic-table .wt-intervalic-mode {
     position: sticky;
     left: 0;
     background: #fff;
     text-align: left;
     z-index: 2;
   }
   .wt-intervalic-table thead .wt-intervalic-mode {
     background: #f2f2f2;
     z-index: 3;
   }
   .wt-intervalic-table .wt-intervalic-variety th,
   .wt-intervalic-table .wt-intervalic-variety td {
     background: #fafafa;
     font-weight: 600;
   }
   .wt-intervalic-table .wt-intervalic-cell.is-active { background: #ffe58a; }
   .wt-intervalic-table .wt-intervalic-cell.is-repeated {
     outline: 2px solid #d00;
     outline-offset: -2px;
   }
   .wt-intervalic-table .wt-intervalic-period { background: #f7f7f7; }

   @keyframes meru-horogram-spin {
     to { transform: rotate(360deg); }
   }

   /* Preview chrome. These classes belong to this inventory, not to the app. */
   .ds-page {
     color: #333;
     background: #f2f2f2;
     min-height: 100vh;
     padding: 24px 24px 64px;
   }
   .ds-header { max-width: 1540px; margin: 0 auto 20px; }
   .ds-title { margin: 0 0 6px; font-size: 30px; line-height: 1.2; }
   .ds-lead { margin: 0 0 8px; max-width: 960px; color: #555; font-size: 14px; }
   .ds-nav { display: flex; flex-wrap: wrap; gap: 6px; margin-top: 12px; }
   .ds-nav a {
     color: #070;
     background: #fff;
     border: 1px solid #ddd;
     padding: 4px 8px;
     font-size: 12px;
     text-decoration: none;
   }
   .ds-nav a:hover { border-color: #999; }
   .ds-meta { margin: 8px 0 0; font-size: 12px; color: #666; }
   .ds-foundations {
     max-width: 1540px;
     margin: 0 auto 28px;
     border-top: 1px solid #bbb;
     padding-top: 14px;
   }
   .ds-foundations h2 { margin: 0 0 4px; font-size: 20px; }
   .ds-foundations h3 { margin: 18px 0 8px; font-size: 14px; }
   .ds-swatches {
     display: grid;
     grid-template-columns: repeat(auto-fill, minmax(240px, 1fr));
     gap: 8px;
   }
   .ds-swatch {
     display: flex;
     align-items: flex-start;
     gap: 8px;
     min-width: 0;
     padding: 6px;
     background: #fff;
     border: 1px solid #ddd;
   }
   .ds-swatch-chip {
     flex: 0 0 28px;
     width: 28px;
     height: 28px;
     border: 1px solid #ccc;
   }
   .ds-swatch-text { min-width: 0; font-size: 11px; line-height: 1.35; }
   .ds-swatch-name { font-weight: 600; color: #333; }
   .ds-swatch-value { margin: 1px 0; color: #070; }
   .ds-swatch-usage { color: #666; }
   .ds-scale-row {
     display: flex;
     align-items: flex-end;
     flex-wrap: wrap;
     gap: 10px;
     padding: 12px;
     background: #fff;
     border: 1px solid #ddd;
   }
   .ds-scale-item {
     display: flex;
     flex-direction: column;
     align-items: flex-start;
     gap: 4px;
     color: #666;
     font-size: 11px;
   }
   .ds-scale-bar { height: 12px; background: #070; }
   .ds-section { max-width: 1540px; margin: 0 auto 30px; }
   .ds-section > h2 {
     margin: 0 0 4px;
     padding-top: 14px;
     border-top: 1px solid #bbb;
     font-size: 20px;
   }
   .ds-section > p {
     margin: 0 0 12px;
     max-width: 1000px;
     color: #555;
     font-size: 13px;
   }
   .ds-grid {
     display: grid;
     grid-template-columns: repeat(auto-fill, minmax(280px, 1fr));
     gap: 12px;
     align-items: start;
   }
   .ds-card {
     min-width: 0;
     background: #fff;
     border: 1px solid #ddd;
   }
   .ds-card.ds-wide { grid-column: 1 / -1; }
   .ds-card-head {
     display: flex;
     align-items: baseline;
     justify-content: space-between;
     gap: 8px;
     padding: 6px 8px 4px;
   }
   .ds-id { color: #555; font-family: monospace; font-size: 11px; white-space: nowrap; }
   .ds-tag { color: #070; font-family: monospace; font-size: 11px; }
   .ds-note { margin: 0; padding: 0 8px 8px; color: #555; font-size: 12px; }
   .ds-stage {
     position: relative;
     transform: translateZ(0);
     overflow: auto;
     min-height: 64px;
     max-height: 340px;
     padding: 12px;
     background: #fafafa;
     border-top: 1px solid #eee;
     border-bottom: 1px solid #eee;
   }
   .ds-source {
     padding: 5px 8px;
     color: #777;
     font-family: monospace;
     font-size: 10px;
     overflow-wrap: anywhere;
   }
   .ds-embed { max-height: 280px; overflow: auto; padding: 8px; }
   .ds-embed--beating { max-height: 240px; }
   .ds-footer {
     max-width: 1540px;
     margin: 0 auto;
     padding-top: 14px;
     border-top: 1px solid #bbb;
     color: #666;
     font-size: 12px;
   }")

(defn- color-swatch
  [{:keys [name value usage]}]
  [:div {:key name :class "ds-swatch" :title (str name ": " value)}
   [:div {:class "ds-swatch-chip" :style {:background-color value}}]
   [:div {:class "ds-swatch-text"}
    [:div {:class "ds-swatch-name"} name]
    [:div {:class "ds-swatch-value"} [:code value]]
    [:div {:class "ds-swatch-usage"} usage]]])

(defn- foundations
  []
  [:section {:class "ds-foundations" :id "section-foundations"}
   [:h2 "Foundations"]
   [:p {:class "ds-lead"}
    "Observed tokens and raw values, not an enforced theme. The inventory
    sections below are a de-duplicated catalogue of the actual render styles."]
   [:p {:class "ds-meta"}
    "Starting constants: " (pr-str {:padding config-padding
                                   :gap config-gap
                                   :radius config-radius
                                   :border config-border
                                   :font config-font-family
                                   :mono config-font-family-mono})]
   [:p {:class "ds-lead"}
    "Runtime parameters such as the modal max-width and z-index, Meru horogram
    size, and computed MOS interval width are resolved to one representative
    value in the specimens. The fixed modal-width and z-index scales are listed
    here so those parameter variants are not lost."]
   [:div {:class "ds-scale-row"}
    [:div {:class "ds-scale-item"}
     [:strong "Modal max-width"]
     [:code (str/join " · " (map #(if (number? %) (str % "px") %) modal-width-scale))]]
    [:div {:class "ds-scale-item"}
     [:strong "Modal z-index"]
     [:code (str/join " · " z-index-scale)]]]
   [:h3 "Color literals"]
   (into [:div {:class "ds-swatches"}]
         (map color-swatch color-tokens))
   [:h3 "Type scale"]
   (into [:div {:class "ds-scale-row"}]
         (for [size font-size-scale]
           [:div {:key size :class "ds-scale-item"}
            [:span {:style {:font-size size :line-height 1.2}} "Aa"]
            [:code (str size "px")]]))
   [:h3 "Spacing scale"]
   (into [:div {:class "ds-scale-row"}]
         (for [n spacing-scale]
           [:div {:key n :class "ds-scale-item"}
            [:div {:class "ds-scale-bar"
                   :style {:width (* n 2)}}]
            [:code (str n "px")]]))
   [:h3 "Radii"]
   (into [:div {:class "ds-scale-row"}]
         (for [radius radius-scale]
           [:div {:key (str radius) :class "ds-scale-item"}
            [:div {:style {:width 40
                           :height 40
                           :background "#070"
                           :border "1px solid #666"
                           :border-radius radius}}]
            [:code (str radius)]]))])

;;; ---------------------------------------------------------------------------
;;; Inventory mechanics
;;; ---------------------------------------------------------------------------

(def section-order
  [:defaults
   :typography
   :inline
   :buttons
   :forms
   :flex
   :surfaces
   :positioned
   :scroll
   :utility
   :tables
   :classes])

(def section-meta
  {:defaults
   {:title "Base HTML"
    :blurb "Unstyled browser defaults as used by the app. Styled variants are listed in the element sections below."}
   :typography
   {:title "Typography"
    :blurb "Headings, paragraphs, helper copy, links, preformatted output, and inline emphasis. Sorted by tag and then by a stable style-property order so similar variants sit together."}
   :inline
   {:title "Inline text, badges & state marks"
    :blurb "Styled spans: muted labels, inline badges, status text, interval glyphs, and the small state marks used by the beating analyzer."}
   :buttons
   {:title "Buttons & button-like controls"
    :blurb "Native buttons, ghost buttons, tab buttons, icon buttons, selected/disabled states, and the two colored CPS transport buttons."}
   :forms
   {:title "Labels & form controls"
    :blurb "Labels, text/number inputs, selects, textareas, and the small helper copy block used by the keyboard-friendly select."}
   :flex
   {:title "Layout: flex rows & stacks"
    :blurb "Flex containers from toolbar rows and form groups to full editor columns. The specimen labels are only placeholders; the source footer identifies the original usage."}
   :surfaces
   {:title "Surfaces, panels & data rows"
    :blurb "Containers with borders, backgrounds or shadows: editor panels, visualizer shells, modal surfaces, warnings, Meru rows, and table wrappers."}
   :positioned
   {:title "Positioned UI & overlays"
    :blurb "Relative, absolute, fixed, and stacked elements: the modal backdrop, settings button, close affordance, loader, canvas hosts, and pitch-wheel inset."}
   :scroll
   {:title "Scrolling regions"
    :blurb "Overflow and max-height containers used for scale previews, exports, interval lists, and menus."}
   :utility
   {:title "Spacing, sizing & utility wrappers"
    :blurb "Small layout and spacing wrappers that do not fall into the flex, surface, positioned, or scroll groups."}
   :tables
   {:title "Table elements (inline styles)"
    :blurb "Inline-styled table, header, body, and cell elements. The class-based tables (Beating Analyzer and Intervalic table) are in the final section."}
   :classes
   {:title "Stylesheet classes"
    :blurb "Styles defined in index.html and the intervalic-table CSS injected by its view. The Beating Analyzer also replaces the whole document with an invert(1) filter; that page-level legacy rule is intentionally not previewed here."}})

(def tag-order
  {:h1 0 :h2 1 :h3 2 :h4 3 :h5 4 :p 5 :small 6 :b 7 :strong 8
   :a 9 :pre 10 :code 11 :br 12 :ul 13
   :span 0
   :button 0
   :label 0 :input 1 :select 2 :textarea 3 :option 4
   :table 0 :th 1 :td 2 :tr 3 :thead 4 :tbody 5
   :div 0 :section 1
   :img 0})

(def style-property-order
  [:display :position :flex :flex-direction :align-items :justify-content
   :gap :flex-wrap :width :min-width :max-width :height :min-height
   :background :background-color :border :border-top :border-right
   :border-bottom :border-left :border-radius :box-shadow :outline
   :padding :padding-top :padding-right :padding-bottom :padding-left
   :margin :margin-top :margin-right :margin-bottom :margin-left
   :color :font-size :font-weight :font-family :line-height
   :text-align :text-wrap :white-space :overflow :overflow-y
   :cursor :opacity])

(defn- style-sort-key
  [style]
  (let [known (set style-property-order)
        remaining (sort (remove known (keys style)))]
    (vec
     (concat
      (map (fn [k] (some-> (get style k) str)) style-property-order)
      (map (fn [k] (str (name k) "=" (get style k))) remaining)))))

(defn- entry-sort-key
  [entry]
  (if (contains? entry :order)
    [(:order entry)]
    [(get tag-order (:tag entry) 99)
     (style-sort-key (:style entry))
     (or (first (:sources entry)) "")]))

(defn- assigned-sections
  [entries]
  (loop [remaining section-order
         next-id 1
         result []]
    (if-let [section (first remaining)]
      (let [[next-id section-entries]
            (reduce (fn [[id section-entries] entry]
                      [(inc id) (conj section-entries (assoc entry :id id))])
                    [next-id []]
                    (->> entries
                         (filter #(= section (:section %)))
                         (sort-by entry-sort-key)))]
        (recur (rest remaining)
               next-id
               (if (seq section-entries)
                 (conj result (merge {:id section}
                                     (get section-meta section)
                                     {:entries section-entries}))
                 result)))
      result)))

;;; ---------------------------------------------------------------------------
;;; Sample construction
;;; ---------------------------------------------------------------------------

(defn- empty-specimen?
  [tag style]
  (and style
       (not= tag :button)
       (or (:animation style)
           (= "50%" (:border-radius style))
           (and (number? (:width style))
                (number? (:height style))
                (<= (:width style) 64)
                (<= (:height style) 64))
           (and (= :div tag)
                (= #{:height} (set (keys style)))))))

(defn- default-attrs
  [tag]
  (case tag
    :a {:href "#"}
    :button {:type "button"}
    :input {:type "text" :placeholder "Sample"}
    :textarea {:rows 3}
    :img {:alt ""}
    nil))

(defn- div-sample-children
  [style]
  (let [flex? (= "flex" (:display style))]
    (cond
      (empty-specimen? :div style)
      []

      flex?
      (for [label ["Item A" "Item B" "Item C"]]
        [:span {:key label} label])

      :else
      ["Container"])))

(defn- label-sample-children
  [style]
  (if (and (= "flex" (:display style))
           (= "column" (:flex-direction style)))
    [[:span "Label"]
     [:input {:type "text" :placeholder "Value"}]]
    ["Label"]))

(defn- button-sample-content
  [style]
  (cond
    (:line-height style) "★"
    (= 28 (:min-width style)) "1"
    :else "Button"))

(defn- sample-children
  [tag style]
  (case tag
    (:h1 :h2 :h3 :h4 :h5) ["Heading"]
    :p ["Sample paragraph text."]
    :small ["Helper text"]
    :b ["Bold"]
    :strong ["Strong"]
    :code ["sample-code"]
    :pre ["(sample output)"]
    :a ["Sample link"]
    :span (if (empty-specimen? :span style) [] ["Sample text"])
    :label (label-sample-children style)
    :button [(button-sample-content style)]
    :div (div-sample-children style)
    :section [[:h3 "Section heading"] [:p "Section body text."]]
    :li ["Item"]
    :ul [["Item one"] ["Item two"]]
    :option ["Option"]
    ["Sample"]))

(defn- table-sample
  [tag attrs]
  (case tag
    :table
    [:table attrs
     [:thead [:tr [:th "Degree"] [:th "Cents"] [:th "Ratio"]]]
     [:tbody
      [:tr [:td "0"] [:td "0.0"] [:td "1/1"]]
      [:tr [:td "1"] [:td "700.0"] [:td "3/2"]]]]
    :th
    [:table [:thead [:tr [:th attrs "A"] [:th "B"]]]]
    :td
    [:table [:tbody [:tr [:td attrs "A"] [:td "B"]]]]
    :tr
    [:table [:tbody [tag attrs [:td "A"] [:td "B"]]]]
    [:table attrs [:tbody [:tr [:td "A"] [:td "B"]]]]))

(defn- element-sample
  [{:keys [tag style]}]
  (let [attrs (cond-> (default-attrs tag)
                style (assoc :style style))]
    (cond
      (= tag :input) [tag attrs]

      (= tag :textarea) [tag attrs "Sample text"]

      (= tag :select)
      [tag attrs
       [:option {:value "a"} "Option A"]
       [:option {:value "b"} "Option B"]]

      (contains? #{:table :th :td :tr} tag)
      (table-sample tag attrs)

      :else
      (let [children (sample-children tag style)]
        (if (= tag :ul)
          [tag attrs
           (for [child children]
             ^{:key child} [:li (first child)])]
          (into [tag attrs] children))))))

(defn- render-sample
  [{:keys [view] :as entry}]
  (if view
    view
    (element-sample entry)))

(defn- entry-sources
  [entry]
  (or (:sources entry)
      (when (:source entry) [(:source entry)])
      []))

(defn- specimen
  [entry]
  (let [style (:style entry)
        sources (distinct (entry-sources entry))
        all-sources (str/join "\n" sources)]
    [:article {:class (str "ds-card" (when (:wide? entry) " ds-wide"))}
     [:div {:class "ds-card-head"}
      [:span {:class "ds-id"} (str "#" (:id entry))]
      [:span {:class "ds-tag"
              :title (if style (pr-str style) "no inline style")}
       (str ":" (name (:tag entry)))]]
     (when-let [note (:note entry)]
       [:p {:class "ds-note"} note])
     [:div {:class "ds-stage"}
      (render-sample entry)]
     (when (seq sources)
       [:div {:class "ds-source" :title all-sources}
        (first sources)
        (when (> (count sources) 1)
          (str "  ·  +" (dec (count sources)) " other refs"))])]))

(defn- inventory-section
  [{:keys [id title blurb entries]}]
  [:section {:class "ds-section" :id (str "section-" (name id))}
   [:h2 title]
   [:p blurb]
   [:div {:class "ds-grid"}
    (for [entry entries]
      ^{:key (:id entry)} [specimen entry])]])

;;; ---------------------------------------------------------------------------
;;; Hand-written base HTML and stylesheet samples
;;; ---------------------------------------------------------------------------

(def default-entries
  [{:section :defaults :order 0 :tag :h1 :wide? true
    :sources ["Browser default / every tool page"]
    :note "Page title. The base CSS sets the font; no other global heading reset exists."
    :view [:h1 "Tools for exploring Erv Wilson's scale concepts"]}
   {:section :defaults :order 1 :tag :h2 :wide? true
    :sources ["Browser default / dialogs, generators, Meru"]
    :note "Browser-default h2 margin. Most dialogs explicitly remove the top margin with an inline style."
    :view [:h2 "Section heading"]}
   {:section :defaults :order 2 :tag :h3
    :sources ["Browser default / panels, charts, sections"]
    :view [:h3 "Subsection heading"]}
   {:section :defaults :order 3 :tag :h4
    :sources ["Browser default / Meru, synth presets"]
    :view [:h4 "Small section heading"]}
   {:section :defaults :order 4 :tag :h5
    :sources ["Browser default / Meru saved seeds"]
    :view [:h5 "Tiny section heading"]}
   {:section :defaults :order 5 :tag :p :wide? true
    :sources ["Browser default / every tool page"]
    :view [:p "Body copy with the browser-default paragraph margins."]}
   {:section :defaults :order 6 :tag :small
    :sources ["Browser default / inline help"]
    :view [:small "Helper copy"]}
   {:section :defaults :order 7 :tag :b
    :sources ["Browser default / inline emphasis"]
    :view [:b "Bold emphasis"]}
   {:section :defaults :order 8 :tag :strong
    :sources ["Browser default / inline emphasis"]
    :view [:strong "Strong emphasis"]}
   {:section :defaults :order 9 :tag :code
    :sources ["Browser default / mode and pattern snippets"]
    :view [:code "mode 10: [2, 2, 1, 2, 2, 1]"]}
   {:section :defaults :order 10 :tag :pre :wide? true
    :sources ["Browser default / Tidal and Scala output"]
    :view [:pre "(sample output)\n[0, 350, 700]"]}
   {:section :defaults :order 11 :tag :a
    :sources ["Browser default / inline links"]
    :view [:a {:href "#"} "Inline link"]}
   {:section :defaults :order 12 :tag :br
    :sources ["Browser default / ratio lines"]
    :view [:p "First line" [:br] "Second line"]}
   {:section :defaults :order 12.5 :tag :sup
    :sources ["Browser default / beating-factor exponents"]
    :view [:p "2" [:sup "3"]]}
   {:section :defaults :order 13 :tag :ul
    :sources ["Browser default / MIDI input list"]
    :view [:ul [:li "Input one"] [:li "Input two"]]}
   {:section :defaults :order 14 :tag :button
    :sources ["Browser default / actions throughout the app"]
    :view [:button {:type "button"} "Button"]}
   {:section :defaults :order 15 :tag :label
    :sources ["Browser default / form labels"]
    :view [:label "Label"]}
   {:section :defaults :order 16 :tag :input
    :sources ["Browser default / form fields"]
    :view [:input {:type "text" :placeholder "Sample"}]}
   {:section :defaults :order 16.1 :tag :input
    :sources ["Browser default / filters and source-tuning toggles"]
    :view [:label [:input {:type "checkbox" :default-checked true}] " Checkbox"]}
   {:section :defaults :order 16.2 :tag :input
    :sources ["Browser default / CPS, Meru and lattice choices"]
    :view [:label [:input {:type "radio" :name "ds-default-radio" :default-checked true}]
           " Radio"
           [:input {:type "radio" :name "ds-default-radio"}] " other"]}
   {:section :defaults :order 16.3 :tag :input
    :sources ["Browser default / MIDI velocity and synth parameters"]
    :view [:div
           [:input {:type "range" :min 0 :max 1 :step 0.01 :list "ds-range-ticks"}]
           [:datalist {:id "ds-range-ticks"}
            (for [value [0 0.25 0.5 0.75 1]]
              ^{:key value} [:option {:value value}])]]}
   {:section :defaults :order 16.4 :tag :input
    :sources ["Browser default / synth preset import"]
    :view [:input {:type "file" :accept ".edn"}]}
   {:section :defaults :order 16.5 :tag :input
    :sources ["Browser default / numeric form fields"]
    :view [:input {:type "number" :default-value 12}]}
   {:section :defaults :order 17 :tag :select
    :sources ["Browser default / form fields"]
    :view [:select [:option "Option A"] [:option "Option B"]]}
   {:section :defaults :order 18 :tag :textarea
    :sources ["Browser default / scale and note text areas"]
    :view [:textarea {:rows 3} "Sample text"]}
   {:section :defaults :order 19 :tag :table :wide? true
    :sources ["scale_preview.cljs / scale-table" "cps/common.cljs / scale-table"]
    :note "The base scale table uses the HTML border attribute rather than an inline style."
    :view [:table {:border 1}
           [:thead [:tr [:th "Degree"] [:th "Cents"] [:th "Ratio"]]]
           [:tbody
            [:tr [:td "0"] [:td "0.0"] [:td "1/1"]]
            [:tr [:td "1"] [:td "700.0"] [:td "3/2"]]]]}])

(def class-entries
  [{:section :classes :order 0 :tag :div :wide? true
    :sources ["_build_hooks/index.html / wt__mos-* rules" "mos.cljs / main, render-submos-data"]
    :note "Composite MOS-calculator markup using the class rules from index.html. This is the only class-based surface in index.html."
    :view
    [:div
     [:h1 {:class "wt__mos-title"} "Moments of symmetry calculator"]
     [:div {:class "wt__credits"} "Developed by: Diego Villaseñor"]
     [:div {:class "wt__mos-form"}
      [:label [:span "Period"] [:input {:class "wt__mos-form-input" :placeholder "12"}]]
      [:label [:span "Generator"] [:input {:class "wt__mos-form-input" :placeholder "4"}]]
      [:button {:class "wt__mos-form-button"} "Calculate"]]
     [:table
      [:tbody
       [:tr
        [:td {:class "wt__mos-table-interval"} "2 2 1 2 2 1"]
        [:td
         [:button {:class "wt__mos-table-generate-secondary-mos-button"} "Generate Secondary MOS"]
         [:button {:class "wt__mos-table-generate-secondary-mos-button"} "Marwa Permutations"]]]]]
     [:div {:class "wt__mos-secondary-data"}
      [:h4 "Viewing data for: 6) 10"]
      [:small {:class "wt__mos-secondary-data-mos-description"} "Row: 6, MOS: 2, 2, 1, 2, 2, 1"]
      [:div
       [:button {:class "wt__mos-secondary-data-button selected"} "Show modes"]
       [:button {:class "wt__mos-secondary-data-button"} "Show unique secondary MOS"]]
      [:div {:class "wt__mos-secondary-data-main"}
       [:h3 "Secondary MOS"]
       [:div {:class "wt__mos-secondary-data-detail"}
        [:div [:b "6) 1/2"]]
        [:small {:class "wt__mos-secondary-data-detail-explanation"} "Generator: 1, "]
        [:small {:class "wt__mos-secondary-data-detail-explanation"} "MOS: [2, 2, 1, 2, 2, 1]"]
        [:div {:class "wt__mos-secondary-data-main-data"}
         [:code "mode 0: [2, 2, 1, 2, 2, 1]"]]]]]]}
   {:section :classes :order 1 :tag :table :wide? true
    :sources ["_build_hooks/index.html / beating-analyzer__table" "beating_analyzer/core.cljs / table2"]
    :note "Sticky-header beating table. The preview is vertically constrained so the sticky header and hover can be inspected."
    :view
    [:div {:class "ds-embed ds-embed--beating"}
     [:table {:class "beating-analyzer__table"}
      [:thead
       [:tr [:th "Period"] [:th "Degrees"] [:th "1.50hz"] [:th "2.00hz"] [:th "2.50hz"]]]
      [:tbody
       (for [[period degrees a b c] [["2" "0,1" "2,3" "4,5" "6,7"]
                                     ["2" "0,2" "2,3" "4,5" "6,7"]
                                     ["3" "0,1" "2,3" "4,5" "6,7"]
                                     ["3" "0,2" "2,3" "4,5" "6,7"]
                                     ["4" "0,1" "2,3" "4,5" "6,7"]]]
         ^{:key (str period "-" degrees)}
         [:tr
          [:td period]
          [:td degrees]
          [:td a]
          [:td b]
          [:td c]])]]]}
   {:section :classes :order 2 :tag :table :wide? true
    :sources ["visualizers/intervalic_table.cljs / table-css, table-view"]
    :note "The intervalic table with its injected CSS. The preview includes an active cell, a repeated-interval outline, the Variety footer, and the period column."
    :view
    [:div {:class "ds-embed"}
     [:table {:class "wt-intervalic-table"
              :aria-label "Intervalic table sample"}
      [:thead
       [:tr
        [:th {:class "wt-intervalic-mode"} "Mode"]
        [:th "0"] [:th "1"] [:th "2"]
        [:th "(3)"]]]
      [:tbody
       [:tr
        [:th {:class "wt-intervalic-mode" :scope "row"} "0"]
        [:td {:class "wt-intervalic-cell is-active"} "0.0"]
        [:td {:class "wt-intervalic-cell"} "700.0"]
        [:td {:class "wt-intervalic-cell"} "1200.0"]
        [:td {:class "wt-intervalic-period"} "1200.0"]]
       [:tr
        [:th {:class "wt-intervalic-mode" :scope "row"} "1"]
        [:td {:class "wt-intervalic-cell"} "500.0"]
        [:td {:class "wt-intervalic-cell is-repeated"} "700.0"]
        [:td {:class "wt-intervalic-cell"} "1200.0"]
        [:td {:class "wt-intervalic-period"} "1200.0"]]
       [:tr
        [:th {:class "wt-intervalic-mode" :scope "row"} "2"]
        [:td {:class "wt-intervalic-cell"} "0.0"]
        [:td {:class "wt-intervalic-cell"} "500.0"]
        [:td {:class "wt-intervalic-cell is-repeated"} "1200.0"]
        [:td {:class "wt-intervalic-period"} "1200.0"]]]
      [:tfoot
       [:tr {:class "wt-intervalic-variety"}
        [:th {:class "wt-intervalic-mode"} "Variety"]
        [:td "1"] [:td "2"] [:td "2"] [:td "1"]]]]]}])

;;; ---------------------------------------------------------------------------
;;; Generated inline-style inventory
;;; ---------------------------------------------------------------------------

(def generated-inventory
  [
   {:section :typography
    :tag :h2
    :style {:margin-top 0}
    :sources ["editor/core.cljs" "editor/generators.cljs / edo-generator-content" "editor/generators.cljs / custom-ratios-generator-content" "editor/generators.cljs / tritriadic-generator-content" "editor/generators.cljs / cross-set-generator-content" "editor/generators.cljs / diamond-generator-content" "editor/generators.cljs / ratio-mos-generator-content" "editor/generators.cljs / cps-generator-content" "meru_picker.cljs" "player.cljs / settings-modal" "scale_archive.cljs"]}
   {:section :typography
    :tag :h3
    :style {:margin-bottom 4}
    :sources ["scale_archive.cljs"]}
   {:section :typography
    :tag :h3
    :style {:margin-top 0}
    :sources ["meru_catalog/core.cljs / share-formula-button"]}
   {:section :typography
    :tag :h3
    :style {:margin 0}
    :sources ["meru_catalog/core.cljs / horogram-formula-title"]}
   {:section :typography
    :tag :h3
    :style {:font-size 14, :margin "0 0 4px"}
    :sources ["editor/core.cljs"]}
   {:section :typography
    :tag :h3
    :style {:margin "0 0 6px"}
    :sources ["editor/core.cljs"]}
   {:section :typography
    :tag :h3
    :style {:margin "0 0 8px"}
    :sources ["meru_catalog/core.cljs / favorites-download"]}
   {:section :typography
    :tag :h3
    :style {:align-items "center", :display "flex", :justify-content "center"}
    :sources ["beating_analyzer/core.cljs / beating-synth-controls-modal"]}
   {:section :typography
    :tag :h4
    :style {:font-size 14, :margin "0 0 4px"}
    :sources ["meru_catalog/core.cljs / formula-synth-links" "meru_catalog/core.cljs / recurrent-series-controls" "synth.cljs / preset-browser"]}
   {:section :typography
    :tag :h4
    :style {:color "green", :font-size 14, :margin "0 0 4px"}
    :sources ["synth.cljs / preset-browser"]}
   {:section :typography
    :tag :h4
    :style {:margin "0 0 6px"}
    :sources ["meru_catalog/core.cljs / formula-comments"]}
   {:section :typography
    :tag :h5
    :style {:font-size 12, :margin "0 0 4px"}
    :sources ["meru_catalog/core.cljs / recurrent-series-controls"]}
   {:section :typography
    :tag :p
    :style {:color "#070", :font-size 12}
    :sources ["synth.cljs / preset-transfer-controls"]}
   {:section :typography
    :tag :p
    :style {:color "#555", :font-size 13}
    :sources ["editor/core.cljs"]}
   {:section :typography
    :tag :p
    :style {:color "#666"}
    :sources ["editor/core.cljs"]}
   {:section :typography
    :tag :p
    :style {:color "#666", :font-size 12}
    :sources ["editor/core.cljs" "editor/generators.cljs / edo-generator-content" "editor/generators.cljs" "editor/generators.cljs / ratio-mos-generator-content" "editor/generators.cljs / cps-generator-content" "synth.cljs / preset-transfer-controls" "synth.cljs / preset-management"]}
   {:section :typography
    :tag :p
    :style {:color "#666", :font-size 13}
    :sources ["synth.cljs / preset-browser"]}
   {:section :typography
    :tag :p
    :style {:color "red"}
    :sources ["editor/core.cljs" "editor/generators.cljs / edo-generator-content" "editor/generators.cljs / custom-ratios-generator-content" "editor/generators.cljs / tritriadic-generator-content" "editor/generators.cljs / cross-set-generator-content" "editor/generators.cljs / diamond-generator-content" "editor/generators.cljs / ratio-mos-generator-content" "editor/generators.cljs / cps-generator-content" "player.cljs / settings-panel" "scale_archive.cljs"]}
   {:section :typography
    :tag :p
    :style {:color "red", :font-size 12}
    :sources ["editor/core.cljs" "editor/visualizer_panel.cljs / visualizer-panel" "synth.cljs / preset-transfer-controls"]}
   {:section :typography
    :tag :p
    :style {:color "#666", :margin-top 12}
    :sources ["meru_catalog/core.cljs / horogram-loader"]}
   {:section :typography
    :tag :p
    :style {:color "#666", :font-size 12, :margin 0}
    :sources ["editor/core.cljs"]}
   {:section :typography
    :tag :p
    :style {:color "#666", :font-size 12, :margin "0 0 12px"}
    :sources ["meru_catalog/core.cljs / share-formula-button"]}
   {:section :typography
    :tag :p
    :style {:color "#666", :font-size 11, :margin "0 0 6px"}
    :sources ["scale_archive.cljs"]}
   {:section :typography
    :tag :p
    :style {:color "#666", :font-size 12, :margin "0 0 6px"}
    :sources ["meru_catalog/core.cljs / formula-synth-links" "meru_catalog/core.cljs / recurrent-series-controls"]}
   {:section :typography
    :tag :p
    :style {:margin "0 0 8px"}
    :sources ["editor/core.cljs"]}
   {:section :typography
    :tag :p
    :style {:color "#666", :font-size 12, :margin "0 0 8px"}
    :sources ["editor/core.cljs" "editor/generators.cljs" "editor/generators.cljs / custom-ratios-generator-content" "editor/generators.cljs / tritriadic-generator-content" "editor/generators.cljs / diamond-generator-content" "meru_catalog/core.cljs / filters" "scale_archive.cljs"]}
   {:section :typography
    :tag :p
    :style {:color "#666", :font-size 13, :margin "0 0 8px"}
    :sources ["meru_catalog/core.cljs / favorites-download" "meru_catalog/core.cljs / horogram-detail" "meru_picker.cljs"]}
   {:section :typography
    :tag :p
    :style {:color "#b8860b", :font-size 13, :margin "0 0 8px"}
    :sources ["meru_catalog/core.cljs / main-loaded"]}
   {:section :typography
    :tag :p
    :style {:color "#b8860b", :font-size 13, :font-weight "bold", :margin "0 0 8px"}
    :sources ["meru_catalog/core.cljs / selected-ring-duplicate-warning"]}
   {:section :typography
    :tag :p
    :style {:color "#555", :font-size 12, :margin "12px 0 4px"}
    :sources ["editor/core.cljs"]}
   {:section :typography
    :tag :p
    :style {:margin "4px 0"}
    :sources ["editor/core.cljs"]}
   {:section :typography
    :tag :p
    :style {:font-size 13, :margin "4px 0"}
    :sources ["meru_picker.cljs"]}
   {:section :typography
    :tag :p
    :style {:color "#555", :font-size 12, :margin "4px 0 0"}
    :sources ["editor/core.cljs" "quick_select.cljs / quick-select"]}
   {:section :typography
    :tag :p
    :style {:color "#666", :font-size 11, :margin "4px 0 0"}
    :sources ["meru_catalog/core.cljs / recurrent-series-controls"]}
   {:section :typography
    :tag :p
    :style {:color "#666", :font-size 12, :margin "4px 0 0"}
    :sources ["editor/core.cljs"]}
   {:section :typography
    :tag :p
    :style {:color "red", :font-size 11, :margin "4px 0 0"}
    :sources ["scale_archive.cljs"]}
   {:section :typography
    :tag :p
    :style {:color "#555", :font-size 12, :margin "4px 0 8px"}
    :sources ["scale_archive.cljs"]}
   {:section :typography
    :tag :p
    :style {:color "red", :font-size 12, :margin "6px 0 0"}
    :sources ["meru_catalog/core.cljs / recurrent-series-controls"]}
   {:section :typography
    :tag :p
    :style {:color "#666", :font-size 12, :margin "8px 0"}
    :sources ["editor/generators.cljs / cross-set-generator-content" "meru_picker.cljs"]}
   {:section :typography
    :tag :p
    :style {:color "#666", :font-size 13, :margin "8px 0"}
    :sources ["meru_picker.cljs"]}
   {:section :typography
    :tag :p
    :style {:color "#555", :font-size 12, :margin "8px 0 0"}
    :sources ["editor/core.cljs"]}
   {:section :typography
    :tag :p
    :style {:color "#666", :font-size 12, :margin "8px 0 0"}
    :sources ["meru_catalog/core.cljs / favorites-download"]}
   {:section :typography
    :tag :p
    :style {:margin-bottom 16, :max-width 400}
    :sources ["cps/common.cljs / scale-table"]}
   {:section :typography
    :tag :p
    :style {:color "red", :max-width 420}
    :sources ["editor/visualizer_panel.cljs / visualizer-panel"]}
   {:section :typography
    :tag :small
    :style {:color "red"}
    :sources ["mos.cljs / render-submos-data"]}
   {:section :typography
    :tag :small
    :style {:margin-left 8}
    :sources ["voice_leading/core.cljs / form"]}
   {:section :typography
    :tag :small
    :style {:display "inline-block", :width 40}
    :sources ["beating_analyzer/core.cljs / lfo-freq-select"]}
   {:section :typography
    :tag :small
    :style {:display "inline-block", :width 80}
    :sources ["beating_analyzer/core.cljs / beating-synth-controls-modal"]}
   {:section :typography
    :tag :b
    :style {:color "blue"}
    :sources ["beating_analyzer/core.cljs / beat-freqs-filter" "beating_analyzer/core.cljs / synth-controls"]}
   {:section :typography
    :tag :a
    :style {:color "#070", :display "block", :font-size 20, :margin-bottom 16}
    :sources ["home.cljs / screen"]}
   {:section :typography
    :tag :pre
    :style {:color "red", :white-space "pre-wrap"}
    :sources ["visualizers/lattice.cljs / lattice-view"]}
   {:section :typography
    :tag :pre
    :style {:background-color "lightgray"}
    :sources ["cps/core.cljs / show-scale-data"]}
   {:section :inline
    :tag :span
    :style {:text-wrap "nowrap"}
    :sources ["meru_catalog/core.cljs / data-view"]}
   {:section :inline
    :tag :span
    :style {:font-size 12}
    :sources ["editor/core.cljs"]}
   {:section :inline
    :tag :span
    :style {:font-size 14}
    :sources ["meru_catalog/core.cljs / horogram-generator-summary"]}
   {:section :inline
    :tag :span
    :style {:color "#070"}
    :sources ["meru_catalog/core.cljs / loaded-scale-status"]}
   {:section :inline
    :tag :span
    :style {:color "#555", :font-size 12}
    :sources ["editor/visualizer_panel.cljs / visualizer-panel"]}
   {:section :inline
    :tag :span
    :style {:color "#666"}
    :sources ["editor/core.cljs" "meru_catalog/core.cljs / loaded-scale-status"]}
   {:section :inline
    :tag :span
    :style {:color "#666", :font-size 11}
    :sources ["meru_catalog/core.cljs / recurrent-series-controls"]}
   {:section :inline
    :tag :span
    :style {:color "#666", :font-size 12}
    :sources ["editor/visualizer_panel.cljs / visualizer-panel" "meru_catalog/core.cljs / filters" "meru_picker.cljs"]}
   {:section :inline
    :tag :span
    :style {:color "#666", :font-family "monospace", :font-size 12}
    :sources ["meru_catalog/core.cljs / filters"]}
   {:section :inline
    :tag :span
    :style {:color "#777"}
    :sources ["scale_archive.cljs"]}
   {:section :inline
    :tag :span
    :style {:color "blue", :cursor "pointer"}
    :sources ["meru_catalog/core.cljs / data-view"]}
   {:section :inline
    :tag :span
    :style {:color "red"}
    :sources ["scale_archive.cljs"]}
   {:section :inline
    :tag :span
    :style {:margin-left 8}
    :sources ["player.cljs / velocity-range-control" "synth.cljs / param-input"]}
   {:section :inline
    :tag :span
    :style {:color "#666", :margin-left 8}
    :sources ["editor/core.cljs"]}
   {:section :inline
    :tag :span
    :style {:color "#666", :font-size 12, :margin-left 8}
    :sources ["meru_catalog/core.cljs / scl-download-control"]}
   {:section :inline
    :tag :span
    :style {:margin-left 16, :margin-right 16}
    :sources ["lattice_maker/core.cljs / main"]}
   {:section :inline
    :tag :span
    :style {:margin-right 8}
    :sources ["editor/core.cljs"]}
   {:section :inline
    :tag :span
    :style {:color "#666", :font-size 12, :padding-bottom 4}
    :sources ["editor/core.cljs"]}
   {:section :inline
    :tag :span
    :style {:border-left "1px solid black", :padding-left 3}
    :sources ["mos.cljs / render-mos-table" "mos2.cljs / render-mos-table"]}
   {:section :inline
    :tag :span
    :style {:background-color "#43A3"}
    :sources ["meru_catalog/core.cljs / data-view"]}
   {:section :inline
    :tag :span
    :style {:background-color "cyan", :border "1px solid orange", :cursor "pointer"}
    :sources ["beating_analyzer/core.cljs / make-beat-cell" "beating_analyzer/core.cljs / maybe-make-row" "beating_analyzer/core.cljs / make-cell" "beating_analyzer/core.cljs / make-rows"]}
   {:section :inline
    :tag :span
    :style {:background-color "transparent", :border "1px solid orange", :cursor "pointer"}
    :sources ["beating_analyzer/core.cljs / make-beat-cell" "beating_analyzer/core.cljs / maybe-make-row" "beating_analyzer/core.cljs / make-cell" "beating_analyzer/core.cljs / make-rows"]}
   {:section :inline
    :tag :span
    :style {:background "#eee", :border-radius 3, :font-size 11, :padding "1px 4px"}
    :sources ["synth.cljs / preset-row"]}
   {:section :inline
    :tag :span
    :style {:display "inline-block", :text-align "center", :width 20}
    :sources ["mos.cljs / render-mos-table" "mos2.cljs / render-mos-table"]}
   {:section :inline
    :tag :span
    :style {:border-bottom "1px solid black", :display "inline-block", :width 80}
    :sources ["mos.cljs / render-mos-table" "mos2.cljs / render-mos-table"]}
   {:section :inline
    :tag :span
    :style {:align-items "center", :display "inline-flex"}
    :sources ["meru_catalog/core.cljs / share-formula-button" "meru_catalog/core.cljs / formula-favorite-heart"]}
   {:section :inline
    :tag :span
    :style {:display "inline-flex", :flex-direction "column"}
    :sources ["meru_catalog/core.cljs / filters"]}
   {:section :inline
    :tag :span
    :style {:flex-shrink 0}
    :sources ["meru_catalog/core.cljs / data-view"]}
   {:section :inline
    :tag :span
    :style {:flex 1, :font-size 12, :line-height 1.3, :min-width 0, :word-break "break-word"}
    :sources ["meru_catalog/core.cljs / recurrent-series-controls"]}
   {:section :inline
    :tag :span
    :style {:background-color "lightgreen", :color "red", :flex-shrink 0, :text-decoration "underline"}
    :sources ["meru_catalog/core.cljs / data-view"]}
   {:section :inline
    :tag :span
    :style {:background-color "red", :display "block", :height 8, :position "absolute", :right 0, :top 0, :width 8}
    :sources ["beating_analyzer/core.cljs / playing-synth-notifier"]}
   {:section :inline
    :tag :span
    :style {:background-color "lightgreen", :border "1px solid #1e001e", :border-radius "50%", :box-sizing "border-box", :height 11, :pointer-events "none", :position "absolute", :right 3, :top 3, :width 11}
    :sources ["player.cljs / settings-button"]}
   {:section :buttons
    :tag :button
    :style {:font-size 12}
    :sources ["meru_catalog/core.cljs / share-formula-button"]}
   {:section :buttons
    :tag :button
    :style {:margin-left 8}
    :sources ["lattice_maker/core.cljs / main"]}
   {:section :buttons
    :tag :button
    :style {:margin-right 4}
    :sources ["meru_catalog/core.cljs / formula-synth-links"]}
   {:section :buttons
    :tag :button
    :style {:margin-top 5}
    :sources ["mos.cljs / main" "mos2.cljs / main"]}
   {:section :buttons
    :tag :button
    :style {:cursor "default", :opacity 0.5, :padding "4px 6px"}
    :sources ["editor/core.cljs"]}
   {:section :buttons
    :tag :button
    :style {:cursor "pointer", :opacity 1, :padding "4px 6px"}
    :sources ["editor/core.cljs"]}
   {:section :buttons
    :tag :button
    :style {:cursor "default", :opacity 0.5, :padding "4px 8px"}
    :sources ["editor/core.cljs"]}
   {:section :buttons
    :tag :button
    :style {:cursor "pointer", :padding "4px 8px"}
    :sources ["editor/core.cljs"]}
   {:section :buttons
    :tag :button
    :style {:cursor "pointer", :opacity 1, :padding "4px 8px"}
    :sources ["editor/core.cljs"]}
   {:section :buttons
    :tag :button
    :style {:background-color "#696", :color "white"}
    :sources ["cps/core.cljs / demo"]}
   {:section :buttons
    :tag :button
    :style {:background-color "#FF6666", :color "white"}
    :sources ["cps/core.cljs / demo"]}
   {:section :buttons
    :tag :button
    :style {:background-color "#ffc107"}
    :sources ["mos.cljs / render-submos-data"]}
   {:section :buttons
    :tag :button
    :style {:background "#fff", :border "1px solid #bbb", :cursor "pointer", :font-family "inherit", :padding "8px 10px", :text-align "left"}
    :sources ["editor/core.cljs"]}
   {:section :buttons
    :tag :button
    :style {:background "none", :border "none", :color "#111", :cursor "pointer", :padding 4}
    :sources ["editor/core.cljs"]}
   {:section :buttons
    :tag :button
    :style {:background "#333", :border "1px solid #999", :color "#fff", :cursor "pointer", :min-width 28, :padding "4px 8px"}
    :sources ["editor/core.cljs"]}
   {:section :buttons
    :tag :button
    :style {:background "#fff", :border "1px solid #999", :color "#333", :cursor "pointer", :min-width 28, :padding "4px 8px"}
    :sources ["editor/core.cljs"]}
   {:section :buttons
    :tag :button
    :style {:background "#fff", :border "1px solid #999", :cursor "default", :margin-top 8, :opacity 0.5, :padding "6px 8px", :text-align "left", :width "100%"}
    :sources ["editor/core.cljs"]}
   {:section :buttons
    :tag :button
    :style {:background "#fff", :border "1px solid #999", :cursor "pointer", :margin-top 8, :opacity 1, :padding "6px 8px", :text-align "left", :width "100%"}
    :sources ["editor/core.cljs"]}
   {:section :buttons
    :tag :button
    :style {:background "none", :border "1px dashed #999", :cursor "default", :margin-top 8, :opacity 0.5, :padding "6px 8px", :text-align "left", :width "100%"}
    :sources ["editor/core.cljs"]}
   {:section :buttons
    :tag :button
    :style {:background "none", :border "1px dashed #999", :cursor "pointer", :margin-top 8, :opacity 1, :padding "6px 8px", :text-align "left", :width "100%"}
    :sources ["editor/core.cljs"]}
   {:section :buttons
    :tag :button
    :style {:align-items "center", :background "none", :border "none", :cursor "pointer", :display "flex", :font-family "inherit", :font-size "inherit", :font-weight 600, :justify-content "space-between", :padding 0, :text-align "left", :width "100%"}
    :sources ["editor/core.cljs"]}
   {:section :buttons
    :tag :button
    :style {:align-items "flex-start", :background "none", :border "none", :cursor "pointer", :display "flex", :flex "1", :font-family "inherit", :font-size "inherit", :justify-content "space-between", :min-width 0, :padding 0, :text-align "left"}
    :sources ["editor/core.cljs"]}
   {:section :buttons
    :tag :button
    :style {:align-items "center", :background "none", :border "none", :cursor "pointer", :display "inline-flex", :padding 0}
    :sources ["meru_catalog/core.cljs / data-view"]}
   {:section :buttons
    :tag :button
    :style {:align-items "center", :background "none", :border "none", :cursor "default", :display "inline-flex", :line-height 0, :opacity 0.35, :padding 0}
    :sources ["meru_catalog/core.cljs / recurrent-series-controls"]}
   {:section :buttons
    :tag :button
    :style {:align-items "center", :background "none", :border "none", :cursor "pointer", :display "inline-flex", :line-height 0, :padding 0}
    :sources ["meru_catalog/core.cljs / favorite-toggle-button"]}
   {:section :buttons
    :tag :button
    :style {:align-items "center", :background "none", :border "none", :cursor "pointer", :display "inline-flex", :line-height 0, :opacity 1, :padding 0}
    :sources ["meru_catalog/core.cljs / recurrent-series-controls"]}
   {:section :buttons
    :tag :button
    :style {:background "#fff", :border "1px solid #bbb", :cursor "pointer", :flex-shrink 0, :font-size 11, :padding "2px 6px"}
    :sources ["editor/core.cljs"]}
   {:section :buttons
    :tag :button
    :style {:background "transparent", :border "none", :cursor "pointer", :line-height 0, :padding 0, :position "fixed", :right 8, :top 8, :z-index 1000}
    :sources ["player.cljs / settings-button"]}
   {:section :forms
    :tag :label
    :style {:text-wrap "nowrap"}
    :sources ["meru_catalog/core.cljs / filters"]}
   {:section :forms
    :tag :label
    :style {:font-size 12}
    :sources ["meru_catalog/core.cljs / recurrent-series-controls"]}
   {:section :forms
    :tag :label
    :style {:font-size 13}
    :sources ["meru_catalog/core.cljs / favorites-download"]}
   {:section :forms
    :tag :label
    :style {:margin-left 10, :margin-right 20}
    :sources ["cps/core.cljs / demo"]}
   {:section :forms
    :tag :label
    :style {:text-wrap "nowrap", :width 100}
    :sources ["meru_catalog/core.cljs / filters"]}
   {:section :forms
    :tag :label
    :style {:display "block"}
    :sources ["editor/core.cljs"]}
   {:section :forms
    :tag :label
    :style {:display "block", :font-size 12}
    :sources ["editor/visualizer_panel.cljs / visualizer-panel"]}
   {:section :forms
    :tag :label
    :style {:display "block", :margin-bottom 6}
    :sources ["synth.cljs / param-input" "synth.cljs / preset-details-form"]}
   {:section :forms
    :tag :label
    :style {:display "block", :font-size 13, :margin-bottom 8}
    :sources ["player.cljs / velocity-range-control"]}
   {:section :forms
    :tag :label
    :style {:display "block", :margin-top 8}
    :sources ["editor/core.cljs"]}
   {:section :forms
    :tag :label
    :style {:align-items "center", :display "flex", :font-size 12, :gap 4}
    :sources ["editor/visualizer_panel.cljs / visualizer-panel"]}
   {:section :forms
    :tag :label
    :style {:align-items "center", :display "flex", :font-size 12, :gap 4, :margin-top 8}
    :sources ["editor/visualizer_panel.cljs / visualizer-panel"]}
   {:section :forms
    :tag :label
    :style {:align-items "center", :display "flex", :gap 8, :margin-bottom 8}
    :sources ["meru_catalog/core.cljs / share-formula-button"]}
   {:section :forms
    :tag :label
    :style {:align-items "center", :display "flex", :font-size 13, :gap 8, :margin "8px 0"}
    :sources ["meru_picker.cljs"]}
   {:section :forms
    :tag :label
    :style {:display "flex", :flex-direction "column", :font-size 12, :gap 2}
    :sources ["editor/core.cljs" "scale_archive.cljs"]}
   {:section :forms
    :tag :label
    :style {:display "flex", :flex-direction "column", :font-size 12, :gap 2, :margin-top 8}
    :sources ["scale_archive.cljs"]}
   {:section :forms
    :tag :label
    :style {:display "flex", :flex-direction "column", :font-size 12, :gap 2, :width "100%"}
    :sources ["quick_select.cljs / quick-select"]}
   {:section :forms
    :tag :label
    :style {:display "flex", :flex-direction "column", :gap 4}
    :sources ["editor/core.cljs"]}
   {:section :forms
    :tag :label
    :style {:display "flex", :flex-direction "column", :gap 4, :margin-top 8}
    :sources ["editor/core.cljs"]}
   {:section :forms
    :tag :label
    :style {:align-items "center", :display "flex", :flex-direction "column"}
    :sources ["beating_analyzer/core.cljs / synth-controls"]}
   {:section :forms
    :tag :label
    :style {:display "flex", :flex "1", :flex-direction "column", :gap 2, :min-width 0}
    :sources ["editor/core.cljs"]}
   {:section :forms
    :tag :label
    :style {:display "flex", :flex "1 1 100px", :flex-direction "column", :font-size 12, :gap 2}
    :sources ["scale_archive.cljs"]}
   {:section :forms
    :tag :label
    :style {:display "flex", :flex "1 1 180px", :flex-direction "column", :font-size 12, :gap 2}
    :sources ["editor/core.cljs" "scale_archive.cljs"]}
   {:section :forms
    :tag :label
    :style {:display "flex", :flex "1 1 80px", :flex-direction "column", :font-size 12, :gap 2}
    :sources ["scale_archive.cljs"]}
   {:section :forms
    :tag :label
    :style {:background "#f0f0f0", :border "1px solid #b5b5b5", :border-radius 2, :cursor "pointer", :display "inline-block", :font-size 13, :padding "2px 6px"}
    :sources ["synth.cljs / preset-transfer-controls"]}
   {:section :forms
    :tag :label
    :style {:align-items "center", :display "inline-flex", :font-size 12, :gap 4}
    :sources ["synth.cljs / preset-tag-input"]}
   {:section :forms
    :tag :label
    :style {:align-items "center", :display "inline-flex", :font-size 13, :gap 4}
    :sources ["meru_catalog/core.cljs / recurrent-series-controls"]}
   {:section :forms
    :tag :label
    :style {:flex-shrink 0, :width 200}
    :sources ["beating_analyzer/core.cljs / beat-freqs-filter"]}
   {:section :forms
    :tag :label
    :style {:flex-shrink 0, :width 40}
    :sources ["beating_analyzer/core.cljs / degrees-filter" "beating_analyzer/core.cljs / periods-filter"]}
   {:section :forms
    :tag :input
    :style {:width 100}
    :sources ["meru_catalog/core.cljs / filters"]}
   {:section :forms
    :tag :input
    :style {:font-family "monospace", :width 100}
    :sources ["meru_catalog/core.cljs / filters"]}
   {:section :forms
    :tag :input
    :style {:width 260}
    :sources ["beating_analyzer/core.cljs / beating-synth-controls-modal"]}
   {:section :forms
    :tag :input
    :style {:width 52}
    :sources ["meru_catalog/core.cljs / filters"]}
   {:section :forms
    :tag :input
    :style {:width 80}
    :sources ["editor/core.cljs" "meru_catalog/core.cljs / recurrent-series-controls"]}
   {:section :forms
    :tag :input
    :style {:width 90}
    :sources ["scale_archive.cljs"]}
   {:section :forms
    :tag :input
    :style {:flex 1, :min-width 0}
    :sources ["meru_catalog/core.cljs / recurrent-series-controls"]}
   {:section :forms
    :tag :input
    :style {:display "block"}
    :sources ["cps_inputs.cljs / inputs"]}
   {:section :forms
    :tag :input
    :style {:display "block", :width "100%"}
    :sources ["editor/core.cljs"]}
   {:section :forms
    :tag :input
    :style {:display "block", :width 110}
    :sources ["editor/generators.cljs / edo-generator-content"]}
   {:section :forms
    :tag :input
    :style {:display "block", :width 120}
    :sources ["editor/generators.cljs / ratio-mos-generator-content"]}
   {:section :forms
    :tag :input
    :style {:display "block", :width 260}
    :sources ["editor/generators.cljs / custom-ratios-generator-content" "editor/generators.cljs / tritriadic-generator-content" "editor/generators.cljs / cross-set-generator-content" "editor/generators.cljs / diamond-generator-content"]}
   {:section :forms
    :tag :input
    :style {:display "block", :width 80}
    :sources ["editor/generators.cljs / custom-ratios-generator-content" "editor/generators.cljs / tritriadic-generator-content" "editor/generators.cljs / cross-set-generator-content" "editor/generators.cljs / diamond-generator-content" "editor/generators.cljs / ratio-mos-generator-content"]}
   {:section :forms
    :tag :input
    :style {:display "block", :width 90}
    :sources ["editor/generators.cljs / edo-generator-content"]}
   {:section :forms
    :tag :input
    :style {:display "none"}
    :sources ["synth.cljs / preset-transfer-controls"]}
   {:section :forms
    :tag :input
    :style {:box-sizing "border-box", :width "100%"}
    :sources ["editor/core.cljs" "scale_archive.cljs" "synth.cljs / preset-details-form"]}
   {:section :forms
    :tag :input
    :style {:box-sizing "border-box", :margin-top 4, :width "100%"}
    :sources ["editor/core.cljs"]}
   {:section :forms
    :tag :input
    :style {:box-sizing "border-box", :padding "4px 6px", :width "100%"}
    :sources ["editor/core.cljs"]}
   {:section :forms
    :tag :input
    :style {:direction "rtl", :writing-mode "vertical-lr"}
    :sources ["beating_analyzer/core.cljs / synth-controls"]}
   {:section :forms
    :tag :select
    :style {:width "100%"}
    :sources ["quick_select.cljs / quick-select" "scale_archive.cljs"]}
   {:section :forms
    :tag :select
    :style {:display "block"}
    :sources ["editor/visualizer_panel.cljs / visualizer-panel"]}
   {:section :forms
    :tag :select
    :style {:display "block", :width "100%"}
    :sources ["editor/core.cljs" "editor/generators.cljs / ratio-mos-generator-content"]}
   {:section :forms
    :tag :textarea
    :style {:width 200}
    :sources ["constant_structure_analyzer/core.cljs / main"]}
   {:section :forms
    :tag :textarea
    :style {:width 400}
    :sources ["constant_structure_analyzer/core.cljs / main"]}
   {:section :forms
    :tag :textarea
    :style {:box-sizing "border-box", :font-family "inherit", :font-size 13, :width "100%"}
    :sources ["meru_catalog/core.cljs / formula-comments"]}
   {:section :forms
    :tag :textarea
    :style {:box-sizing "border-box", :display "block", :font-family "inherit", :width "100%"}
    :sources ["editor/core.cljs"]}
   {:section :flex
    :tag :div
    :style {:display "flex"}
    :sources ["beating_analyzer/core.cljs / synth-controls" "cps_colors.cljs / combinations"]}
   {:section :flex
    :tag :div
    :style {:display "flex", :flex-wrap "wrap"}
    :sources ["cps_colors.cljs / main"]}
   {:section :flex
    :tag :div
    :style {:display "flex", :gap 12, :margin-bottom 8}
    :sources ["meru_catalog/core.cljs / filters"]}
   {:section :flex
    :tag :div
    :style {:border-top "1px solid grey", :display "flex", :gap 16}
    :sources ["meru_catalog/core.cljs / data-view"]}
   {:section :flex
    :tag :div
    :style {:display "flex", :gap 20}
    :sources ["constant_structure_analyzer/core.cljs / main" "cps/core.cljs / show-scale-data"]}
   {:section :flex
    :tag :div
    :style {:display "flex", :flex-wrap "wrap", :gap 4}
    :sources ["editor/core.cljs"]}
   {:section :flex
    :tag :div
    :style {:display "flex", :flex-wrap "wrap", :gap 4, :margin-top 2}
    :sources ["synth.cljs / preset-row"]}
   {:section :flex
    :tag :div
    :style {:display "flex", :flex-wrap "wrap", :gap 6, :margin "4px 0 8px"}
    :sources ["synth.cljs / preset-tag-input"]}
   {:section :flex
    :tag :div
    :style {:display "flex", :gap 8}
    :sources ["editor/core.cljs" "synth.cljs / preset-details-form"]}
   {:section :flex
    :tag :div
    :style {:display "flex", :flex-wrap "wrap", :gap 8}
    :sources ["beating_analyzer/core.cljs / beat-freqs-filter" "beating_analyzer/core.cljs / degrees-filter" "beating_analyzer/core.cljs / periods-filter" "editor/core.cljs" "scale_archive.cljs"]}
   {:section :flex
    :tag :div
    :style {:display "flex", :justify-content "center", :margin "8px 0"}
    :sources ["meru_picker.cljs"]}
   {:section :flex
    :tag :div
    :style {:display "flex", :gap 16, :justify-content "center"}
    :sources ["cps/analysis.cljs / cps-table"]}
   {:section :flex
    :tag :div
    :style {:display "flex", :gap 32, :justify-content "center"}
    :sources ["beating_analyzer/core.cljs / beating-synth-controls-modal"]}
   {:section :flex
    :tag :div
    :style {:display "flex", :gap 8, :justify-content "flex-end"}
    :sources ["editor/core.cljs" "meru_catalog/core.cljs / share-formula-button"]}
   {:section :flex
    :tag :div
    :style {:display "flex", :gap 8, :justify-content "flex-end", :margin-top 12}
    :sources ["editor/core.cljs"]}
   {:section :flex
    :tag :div
    :style {:display "flex", :gap 16, :justify-content "space-between", :margin-bottom 32}
    :sources ["beating_analyzer/core.cljs / beating-synth-controls-modal"]}
   {:section :flex
    :tag :div
    :style {:align-items "center", :border-top "1px solid #eee", :display "flex", :flex-wrap "wrap", :gap 12, :margin-top 10, :padding-top 8}
    :sources ["meru_catalog/core.cljs / recurrent-series-controls"]}
   {:section :flex
    :tag :div
    :style {:align-items "center", :display "flex", :gap 6}
    :sources ["meru_catalog/core.cljs / recurrent-series-controls"]}
   {:section :flex
    :tag :div
    :style {:align-items "center", :color "green", :display "flex", :gap 6}
    :sources ["meru_catalog/core.cljs / data-view"]}
   {:section :flex
    :tag :div
    :style {:align-items "center", :display "flex", :gap 6, :margin-bottom 4}
    :sources ["meru_catalog/core.cljs / recurrent-series-controls"]}
   {:section :flex
    :tag :div
    :style {:align-items "center", :display "flex", :gap 6, :margin-bottom 6}
    :sources ["meru_catalog/core.cljs / recurrent-series-controls"]}
   {:section :flex
    :tag :div
    :style {:align-items "center", :display "flex", :flex-wrap "wrap", :gap 6, :margin-bottom 8, :opacity 0.55}
    :sources ["meru_catalog/core.cljs / filters"]}
   {:section :flex
    :tag :div
    :style {:align-items "center", :display "flex", :flex-wrap "wrap", :gap 6, :margin-bottom 8, :opacity 1}
    :sources ["meru_catalog/core.cljs / filters"]}
   {:section :flex
    :tag :div
    :style {:align-items "center", :display "flex", :gap 8}
    :sources ["meru_catalog/core.cljs / favorites-download" "meru_catalog/core.cljs / horogram-formula-title"]}
   {:section :flex
    :tag :div
    :style {:align-items "center", :display "flex", :gap 8, :margin-top 8}
    :sources ["editor/core.cljs"]}
   {:section :flex
    :tag :div
    :style {:align-items "center", :display "flex", :flex-wrap "wrap", :gap 8}
    :sources ["synth.cljs / preset-transfer-controls"]}
   {:section :flex
    :tag :div
    :style {:align-items "center", :display "flex", :flex-wrap "wrap", :gap 8, :margin-bottom 8}
    :sources ["editor/core.cljs"]}
   {:section :flex
    :tag :div
    :style {:align-items "center", :display "flex", :flex-wrap "wrap", :gap 8, :margin "8px 0"}
    :sources ["editor/core.cljs" "editor/generators.cljs" "meru_picker.cljs"]}
   {:section :flex
    :tag :div
    :style {:align-items "center", :display "flex", :flex-wrap "wrap", :font-size 12, :gap 8, :margin "8px 0"}
    :sources ["scale_archive.cljs"]}
   {:section :flex
    :tag :div
    :style {:align-items "center", :display "flex", :gap 16, :justify-content "space-between", :margin-bottom 8, :padding-right 24}
    :sources ["meru_catalog/core.cljs / horogram-detail"]}
   {:section :flex
    :tag :div
    :style {:align-items "center", :border-top "1px solid #eee", :display "flex", :gap 8, :justify-content "space-between", :padding "6px 0"}
    :sources ["synth.cljs / preset-row"]}
   {:section :flex
    :tag :div
    :style {:align-items "flex-end", :display "flex", :flex-wrap "wrap", :gap 12}
    :sources ["editor/visualizer_panel.cljs / visualizer-panel"]}
   {:section :flex
    :tag :div
    :style {:align-items "flex-end", :display "flex", :flex-wrap "wrap", :gap 12, :margin-bottom 8}
    :sources ["editor/core.cljs"]}
   {:section :flex
    :tag :div
    :style {:align-items "flex-end", :display "flex", :gap 8, :margin "0 0 6px"}
    :sources ["editor/generators.cljs / cross-set-generator-content"]}
   {:section :flex
    :tag :div
    :style {:align-items "flex-end", :display "flex", :flex-wrap "wrap", :gap 8, :margin-bottom 6}
    :sources ["scale_archive.cljs"]}
   {:section :flex
    :tag :div
    :style {:align-items "flex-end", :display "flex", :flex-wrap "wrap", :gap 8, :margin-bottom 8}
    :sources ["editor/core.cljs"]}
   {:section :flex
    :tag :div
    :style {:align-items "flex-end", :display "flex", :flex-wrap "wrap", :gap 8, :margin "0 0 8px"}
    :sources ["editor/generators.cljs / edo-generator-content" "editor/generators.cljs / custom-ratios-generator-content" "editor/generators.cljs / tritriadic-generator-content" "editor/generators.cljs / diamond-generator-content" "editor/generators.cljs / ratio-mos-generator-content"]}
   {:section :flex
    :tag :div
    :style {:align-items "flex-end", :display "flex", :flex-wrap "wrap", :gap 8, :margin "8px 0 12px"}
    :sources ["scale_archive.cljs"]}
   {:section :flex
    :tag :div
    :style {:align-items "flex-start", :display "flex", :flex-wrap "wrap", :gap 6, :opacity 0.55}
    :sources ["meru_catalog/core.cljs / filters"]}
   {:section :flex
    :tag :div
    :style {:align-items "flex-start", :display "flex", :flex-wrap "wrap", :gap 6, :opacity 1}
    :sources ["meru_catalog/core.cljs / filters"]}
   {:section :flex
    :tag :div
    :style {:align-items "flex-start", :display "flex", :gap 8}
    :sources ["editor/core.cljs"]}
   {:section :flex
    :tag :div
    :style {:align-items "flex-start", :display "flex", :flex-wrap "wrap", :gap 8, :justify-content "space-between"}
    :sources ["scale_archive.cljs"]}
   {:section :flex
    :tag :div
    :style {:display "flex", :flex-direction "column"}
    :sources ["beating_analyzer/core.cljs / beating-synth-controls-modal"]}
   {:section :flex
    :tag :div
    :style {:display "flex", :flex-direction "column", :font-size 12, :gap 2}
    :sources ["editor/core.cljs"]}
   {:section :flex
    :tag :div
    :style {:display "flex", :flex-direction "column", :gap 2, :width "100%"}
    :sources ["quick_select.cljs / quick-select"]}
   {:section :flex
    :tag :div
    :style {:display "flex", :flex-direction "column", :gap 6}
    :sources ["editor/core.cljs"]}
   {:section :flex
    :tag :div
    :style {:align-items "center", :display "flex", :flex "0 0 auto", :flex-wrap "wrap", :gap 4}
    :sources ["editor/core.cljs"]}
   {:section :flex
    :tag :div
    :style {:align-items "center", :display "flex", :flex "1", :justify-content "center", :overflow "auto"}
    :sources ["editor/visualizer_panel.cljs / visualizer-panel"]}
   {:section :flex
    :tag :div
    :style {:align-items "flex-end", :display "flex", :flex "1 1 260px", :gap 4}
    :sources ["editor/core.cljs"]}
   {:section :flex
    :tag :div
    :style {:display "flex", :flex-shrink 0, :gap 4}
    :sources ["synth.cljs / preset-row"]}
   {:section :flex
    :tag :div
    :style {:align-items "center", :display "flex", :flex-shrink 0, :gap 8}
    :sources ["meru_catalog/core.cljs / data-view"]}
   {:section :flex
    :tag :div
    :style {:align-items "flex-start", :box-sizing "border-box", :display "flex", :gap 16, :min-height "100vh", :padding "8px 16px 16px"}
    :sources ["editor/core.cljs"]}
   {:section :flex
    :tag :div
    :style {:align-self "stretch", :display "flex", :flex-direction "column", :width "100%"}
    :sources ["visualizers/intervalic_table.cljs"]}
   {:section :flex
    :tag :div
    :style {:display "flex", :flex-direction "column", :flex-shrink 0, :min-height 600, :width 280}
    :sources ["editor/core.cljs"]}
   {:section :surfaces
    :tag :div
    :style {:background-color "#fff7d1"}
    :sources ["meru_catalog/core.cljs / data-view"]}
   {:section :surfaces
    :tag :div
    :style {:background "#fff6f6", :border "1px solid #d99", :margin-top 12, :padding 8}
    :sources ["editor/core.cljs"]}
   {:section :surfaces
    :tag :div
    :style {:background-color "#ff5096", :height 50, :width 50}
    :sources ["cps_colors.cljs / square"]}
   {:section :surfaces
    :tag :div
    :style {:border "1px solid #999", :box-sizing "border-box", :padding 8}
    :sources ["editor/core.cljs"]}
   {:section :surfaces
    :tag :div
    :style {:border "1px solid #999", :box-sizing "border-box", :margin-top 8, :padding 8}
    :sources ["editor/core.cljs"]}
   {:section :surfaces
    :tag :div
    :style {:border "1px solid #ddd", :max-height 560, :overflow "auto"}
    :sources ["visualizers/intervalic_table.cljs"]}
   {:section :surfaces
    :tag :div
    :style {:border "1px solid #ddd", :max-height 120, :overflow "auto", :padding 4}
    :sources ["editor/visualizer_panel.cljs / visualizer-panel"]}
   {:section :surfaces
    :tag :div
    :style {:background "#fafafa", :border "1px solid #ddd", :font-size 12, :margin-top 8, :max-height 120, :overflow "auto", :padding 6}
    :sources ["editor/core.cljs"]}
   {:section :surfaces
    :tag :div
    :style {:border "1px solid #999", :box-sizing "border-box", :display "flex", :flex "1", :flex-direction "column", :min-height 600, :min-width 610}
    :sources ["editor/visualizer_panel.cljs / visualizer-panel"]}
   {:section :surfaces
    :tag :div
    :style {:border "1px solid #999", :box-sizing "border-box", :flex-shrink 0, :min-height 600, :padding 8, :width 190}
    :sources ["editor/core.cljs"]}
   {:section :surfaces
    :tag :div
    :style {:animation "meru-horogram-spin 1s linear infinite", :border "4px solid #ddd", :border-radius "50%", :border-top-color "#008cff", :height 32, :width 32}
    :sources ["meru_catalog/core.cljs / horogram-loader"]}
   {:section :positioned
    :tag :div
    :style {:height 320, :position "relative", :width 320}
    :sources ["meru_catalog/core.cljs / horogram-area"]}
   {:section :positioned
    :tag :div
    :style {:align-items "center", :display "flex", :justify-content "center", :min-height 600, :position "relative", :width "100%"}
    :sources ["editor/visualizer_panel.cljs / visualizer-panel"]}
   {:section :positioned
    :tag :div
    :style {:background-color "white", :margin "0 auto", :max-height "100%", :max-width "640px", :overflow-y "auto", :padding 16, :position "relative", :width "100%"}
    :sources ["modal.cljs"]}
   {:section :positioned
    :tag :div
    :style {:height 320, :position "relative", :width 320, :z-index 1}
    :sources ["meru_catalog/core.cljs / horogram-canvas"]}
   {:section :positioned
    :tag :div
    :style {:cursor "pointer", :font-size 16, :position "absolute", :right 8, :top 4}
    :sources ["modal.cljs"]}
   {:section :positioned
    :tag :div
    :style {:background "#fff", :border "1px solid #999", :box-shadow "0 1px 4px rgba(0,0,0,0.2)", :left 8, :padding 4, :position "absolute", :top 8, :z-index 2}
    :sources ["editor/visualizer_panel.cljs / visualizer-panel"]}
   {:section :positioned
    :tag :div
    :style {:background-color "#000a", :height "100vh", :left 0, :padding 16, :position "fixed", :top 0, :width "100vw", :z-index 1200}
    :sources ["modal.cljs"]}
   {:section :positioned
    :tag :div
    :style {:align-items "center", :display "flex", :flex-direction "column", :height "100%", :justify-content "center", :left 0, :pointer-events "none", :position "absolute", :top 0, :width "100%", :z-index 0}
    :sources ["meru_catalog/core.cljs / horogram-loader"]}
   {:section :scroll
    :tag :div
    :style {:height 240, :overflow "hidden", :width 240}
    :sources ["visualizers/pitch_wheel.cljs / pitch-wheel-view"]}
   {:section :scroll
    :tag :div
    :style {:max-height 480, :overflow "auto"}
    :sources ["editor/generators.cljs / edo-generator-content" "editor/generators.cljs" "editor/generators.cljs / ratio-mos-generator-content" "editor/generators.cljs / cps-generator-content"]}
   {:section :scroll
    :tag :div
    :style {:font-family "monospace", :font-size 12, :line-height 1.5, :max-height 560, :overflow "auto"}
    :sources ["editor/core.cljs"]}
   {:section :scroll
    :tag :div
    :style {:margin-bottom 8, :max-height 460, :overflow "auto"}
    :sources ["scale_archive.cljs"]}
   {:section :scroll
    :tag :div
    :style {:font-family "monospace", :font-size 11, :line-height 1.4, :max-height 150, :overflow "auto", :word-break "break-word"}
    :sources ["scale_archive.cljs"]}
   {:section :utility
    :tag :div
    :style {:font-weight 600}
    :sources ["editor/core.cljs" "synth.cljs / preset-row"]}
   {:section :utility
    :tag :div
    :style {:font-size 12}
    :sources ["synth.cljs / preset-details-form"]}
   {:section :utility
    :tag :div
    :style {:color "#555", :font-size 12}
    :sources ["scale_archive.cljs"]}
   {:section :utility
    :tag :div
    :style {:color "#666", :text-align "center"}
    :sources ["editor/visualizer_panel.cljs / visualizer-panel"]}
   {:section :utility
    :tag :div
    :style {:color "#666", :font-size 11}
    :sources ["player.cljs / velocity-range-control"]}
   {:section :utility
    :tag :div
    :style {:margin-left 10}
    :sources ["cps_colors.cljs / combinations"]}
   {:section :utility
    :tag :div
    :style {:margin-bottom 10}
    :sources ["synth.cljs / preset-details-form"]}
   {:section :utility
    :tag :div
    :style {:margin-bottom 16}
    :sources ["beating_analyzer/core.cljs / main" "voice_leading/core.cljs / form"]}
   {:section :utility
    :tag :div
    :style {:font-size 11, :font-weight 600, :margin-bottom 2}
    :sources ["editor/visualizer_panel.cljs / visualizer-panel"]}
   {:section :utility
    :tag :div
    :style {:margin-bottom 20}
    :sources ["cps/analysis.cljs" "synth.cljs / parameter-section" "voice_leading/core.cljs / main"]}
   {:section :utility
    :tag :div
    :style {:font-weight 600, :margin-bottom 4}
    :sources ["editor/core.cljs"]}
   {:section :utility
    :tag :div
    :style {:font-size 12, :font-weight 600, :margin-bottom 4}
    :sources ["editor/visualizer_panel.cljs / visualizer-panel"]}
   {:section :utility
    :tag :div
    :style {:margin-bottom 40}
    :sources ["voice_leading/core.cljs / main"]}
   {:section :utility
    :tag :div
    :style {:font-weight 600, :margin-bottom 8}
    :sources ["editor/core.cljs"]}
   {:section :utility
    :tag :div
    :style {:color "#555", :font-size 12, :margin-bottom 8}
    :sources ["scale_archive.cljs"]}
   {:section :utility
    :tag :div
    :style {:color "#666", :font-size 11, :margin-bottom 8}
    :sources ["synth.cljs / preset-details-form"]}
   {:section :utility
    :tag :div
    :style {:color "#666", :font-size 12, :margin-bottom 8}
    :sources ["visualizers/intervalic_table.cljs"]}
   {:section :utility
    :tag :div
    :style {:margin-top 12}
    :sources ["editor/core.cljs"]}
   {:section :utility
    :tag :div
    :style {:margin-top 16}
    :sources ["editor/core.cljs"]}
   {:section :utility
    :tag :div
    :style {:color "#666", :font-size 11, :margin-top 2}
    :sources ["scale_archive.cljs"]}
   {:section :utility
    :tag :div
    :style {:color "#666", :font-size 12, :margin-top 2}
    :sources ["editor/core.cljs"]}
   {:section :utility
    :tag :div
    :style {:margin-top 20}
    :sources ["player.cljs / settings-panel"]}
   {:section :utility
    :tag :div
    :style {:color "#555", :font-size 12, :margin-top 4}
    :sources ["editor/core.cljs"]}
   {:section :utility
    :tag :div
    :style {:margin-top 40}
    :sources ["home.cljs / screen"]}
   {:section :utility
    :tag :div
    :style {:margin-top 6}
    :sources ["meru_catalog/core.cljs / recurrent-series-controls"]}
   {:section :utility
    :tag :div
    :style {:color "#666", :font-size 12, :margin-top 6}
    :sources ["meru_catalog/core.cljs / formula-comments"]}
   {:section :utility
    :tag :div
    :style {:margin-top 8}
    :sources ["editor/core.cljs" "editor/generators.cljs / cross-set-generator-content" "editor/visualizer_panel.cljs / visualizer-panel" "scale_archive.cljs"]}
   {:section :utility
    :tag :div
    :style {:font-size 12, :margin "0 0 4px"}
    :sources ["meru_catalog/core.cljs / formula-synth-links"]}
   {:section :utility
    :tag :div
    :style {:font-size 13, :margin "0 0 8px"}
    :sources ["meru_catalog/core.cljs / horogram-detail"]}
   {:section :utility
    :tag :div
    :style {:margin "10px 0"}
    :sources ["synth.cljs / preset-transfer-controls"]}
   {:section :utility
    :tag :div
    :style {:color "#555", :font-size 12, :margin "6px 0"}
    :sources ["editor/core.cljs"]}
   {:section :utility
    :tag :div
    :style {:margin "8px 0"}
    :sources ["meru_catalog/core.cljs / scl-download-control"]}
   {:section :utility
    :tag :div
    :style {:padding-top 16}
    :sources ["meru_catalog/core.cljs / paged-data-view"]}
   {:section :utility
    :tag :div
    :style {:border-bottom "1px solid #ddd", :margin-bottom 12, :padding-bottom 12}
    :sources ["editor/core.cljs"]}
   {:section :utility
    :tag :div
    :style {:border-bottom "1px solid #ddd", :margin "0 0 12px", :padding-bottom 12}
    :sources ["meru_catalog/core.cljs / formula-synth-links" "meru_catalog/core.cljs / recurrent-series-controls"]}
   {:section :utility
    :tag :div
    :style {:border-bottom "1px solid #ddd", :padding 8}
    :sources ["editor/visualizer_panel.cljs / visualizer-panel"]}
   {:section :utility
    :tag :div
    :style {:border-bottom "1px solid #ddd", :padding "8px 0"}
    :sources ["editor/core.cljs"]}
   {:section :utility
    :tag :div
    :style {:border-top "1px solid #ddd", :margin-top 16, :padding-top 12}
    :sources ["meru_catalog/core.cljs / formula-comments"]}
   {:section :utility
    :tag :div
    :style {:border-top "1px solid #ddd", :margin-top 32, :padding-top 16}
    :sources ["meru_catalog/core.cljs / favorites-download"]}
   {:section :utility
    :tag :div
    :style {:border-top "1px solid #ddd", :margin-top 8, :padding-top 8}
    :sources ["scale_archive.cljs"]}
   {:section :utility
    :tag :div
    :style {:border-top "1px solid #eee", :margin-top 8, :padding-top 8}
    :sources ["meru_catalog/core.cljs / recurrent-series-controls"]}
   {:section :utility
    :tag :div
    :style {:height 16}
    :sources ["utils.cljs / y-space"]}
   {:section :utility
    :tag :div
    :style {:min-width 0}
    :sources ["editor/core.cljs"]}
   {:section :utility
    :tag :div
    :style {:align-self "flex-end", :margin-top "auto", :padding-top 16}
    :sources ["editor/core.cljs"]}
   {:section :utility
    :tag :div
    :style {:box-sizing "border-box", :padding "16px 80px 0 16px"}
    :sources ["editor/core.cljs"]}
   {:section :utility
    :tag :div
    :style {:height 600, :transform "scale(0.4)", :transform-origin "top left", :width 600}
    :sources ["visualizers/pitch_wheel.cljs / pitch-wheel-view"]}
   {:section :utility
    :tag :section
    :style {:margin-bottom 14}
    :sources ["synth.cljs / preset-browser"]}
   {:section :tables
    :tag :table
    :style {:border-collapse "collapse", :font-size 12, :width "100%"}
    :sources ["scale_archive.cljs"]}
   {:section :tables
    :tag :th
    :style {:text-align "left"}
    :sources ["scale_archive.cljs"]}
   {:section :tables
    :tag :th
    :style {:padding 10}
    :sources ["cps/analysis.cljs / cps-table"]}
   {:section :tables
    :tag :td
    :style {:white-space "nowrap"}
    :sources ["beating_analyzer/core.cljs / make-beat-cell" "beating_analyzer/core.cljs / make-cell"]}
   {:section :tables
    :tag :td
    :style {:text-align "center"}
    :sources ["voice_leading/core.cljs / voice-leading-table"]}
   {:section :tables
    :tag :td
    :style {:padding 10}
    :sources ["cps/analysis.cljs"]}
   {:section :tables
    :tag :td
    :style {:padding "6px 0", :vertical-align "top"}
    :sources ["scale_archive.cljs"]}
   {:section :tables
    :tag :td
    :style {:padding "6px 8px", :vertical-align "top"}
    :sources ["scale_archive.cljs"]}
   {:section :tables
    :tag :td
    :style {:padding "6px 8px 6px 0", :vertical-align "top"}
    :sources ["scale_archive.cljs"]}
   {:section :tables
    :tag :tr
    :style {:cursor "pointer"}
    :sources ["scale_archive.cljs"]}
   {:section :tables
    :tag :tr
    :style {:font-weight "bold"}
    :sources ["marwa.cljs / generator-sequences"]}
   {:section :tables
    :tag :tr
    :style {:font-weight "normal"}
    :sources ["marwa.cljs / generator-sequences"]}
   {:section :tables
    :tag :tr
    :style {:border-bottom "1px solid black"}
    :sources ["voice_leading/core.cljs / voice-leading-table"]}
   ])

(def raw-inventory
  (concat default-entries generated-inventory class-entries))

(def inventory
  (assigned-sections raw-inventory))

(def entries
  (mapcat :entries inventory))

;;; ---------------------------------------------------------------------------
;;; Page
;;; ---------------------------------------------------------------------------

(defn screen
  []
  [:div {:class "ds-page"}
   [:style base-css]
   [:header {:class "ds-header"}
    [:h1 {:class "ds-title"} "Erv Web UI style inventory"]
    [:p {:class "ds-lead"}
     "A static catalogue of the app's rendered styles. Each specimen is a
     literal piece of Reagent hiccup extracted from the views, de-duplicated by
     tag and resolved inline-style map, then sorted by element and style
     similarity."]
    [:p {:class "ds-lead"}
     "Foundations are shown first. The final section covers styles that live in
     CSS classes instead of inline maps. Editor views are under active
     refactoring; this file reads them but does not modify them."]
    [:nav {:class "ds-nav"}
     [:a {:href "#section-foundations"} "Foundations"]
     (for [{:keys [id title]} inventory]
       ^{:key id}
       [:a {:href (str "#section-" (name id))} title])]
    [:p {:class "ds-meta"}
     (str (count entries) " specimens across "
          (count inventory) " sections. "
          "Source references collapse exact duplicates; hover a source footer "
          "to see every reference.")]]
   [foundations]
   (for [section inventory]
     ^{:key (:id section)} [inventory-section section])
   [:footer {:class "ds-footer"}
    "Generated from src/wilson_tunings. Preserve this as an inventory, not a
    mandate: several variants are leftovers and should be deprecated once a
    replacement style exists. Canvas-drawn visualizers (pitch wheel, lattice,
    horogram) and SVG/image artwork are represented by their DOM hosts, CSS and
    surrounding controls; their drawing internals come from libraries and are
    not duplicated here."]])

(defn main
  []
  [screen])
