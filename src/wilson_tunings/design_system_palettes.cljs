(ns wilson-tunings.design-system-palettes
  "CPS hexany color explorations seeded from the horogram palette.

  Each palette uses four seed colors and the six pairwise blends (2 of 4)
  produced by CPS. The pair sets were generated with `erv.cps.core/->cps`;
  the blends use the same `color-blend` modes as the CPS Color experiment."
  (:require
   [clojure.string :as str]
   [wilson-tunings.utils :refer [href]]))

(def seed-colors
  [{:id :plum
    :name "Plum"
    :hex "#1e001e"
    :source "Piano-icon case; horogram ink."}
   {:id :blue
    :name "Blue"
    :hex "#008cff"
    :source "Piano-icon white key; horogram small interval."}
   {:id :cyan
    :name "Cyan"
    :hex "#00bebe"
    :source "Horogram cool highlight: next cool color after blue."}
   {:id :orange
    :name "Orange"
    :hex "#ff873c"
    :source "Piano-icon black key; horogram large interval."}
   {:id :pink
    :name "Favorite pink"
    :hex "#ff5096"
    :source "Favorite heart; horogram warm highlight: next warm color after orange."}
   {:id :yellow
    :name "Yellow"
    :hex "#ffdc00"
    :source "Selected-ring border."}])

(def seed-by-id
  (into {} (map (juxt :id identity) seed-colors)))

(def proposals
  [{:id "proposal-1"
    :title "Proposal 1"
    :name "Spectrum"
    :seeds [:plum :blue :cyan :orange]
    :mode "difference"
    :mode-label "Difference"
    :hexes ["#1e8ce1" "#1ebea0" "#e1871e" "#003241" "#ff05c3" "#ff3782"]
    :min-de 40.8
    :min-white 2.35
    :note "Bold four-start mix with strong separation between all six colors."}
   {:id "proposal-2"
    :title "Proposal 2"
    :name "Nocturne"
    :seeds [:plum :blue :pink :yellow]
    :mode "softLight"
    :mode-label "Soft light"
    :hexes ["#040054" "#540028" "#540004" "#0074ff" "#00b0ff" "#ff7e58"]
    :min-de 21.5
    :min-white 2.43
    :note "Deep navy and wine with bright blue and orange lights."}
   {:id "proposal-3"
    :title "Proposal 3"
    :name "Terrain"
    :seeds [:blue :orange :pink :yellow]
    :mode "darken"
    :mode-label "Darken"
    :hexes ["#00873c" "#005096" "#008c00" "#ff503c" "#ff8700" "#ff5000"]
    :min-de 20.7
    :min-white 2.41
    :note "Green and blue joins with warm orange and red. Same seeds as Proposal 5, different filter."}
   {:id "proposal-4"
    :title "Proposal 4"
    :name "Tidepool"
    :seeds [:blue :cyan :orange :pink]
    :mode "multiply"
    :mode-label "Multiply"
    :hexes ["#0068be" "#004a3c" "#002c96" "#00652d" "#003c70" "#ff2a23"]
    :min-de 25.7
    :min-white 3.75
    :note "Dark blue-green set with one strong red accent; the strongest white-background contrast of the proposals."}
   {:id "proposal-5"
    :title "Proposal 5"
    :name "Sorbet"
    :seeds [:blue :orange :pink :yellow]
    :mode "exclusion"
    :mode-label "Exclusion"
    :hexes ["#ff7fc3" "#ff8469" "#ff76ff" "#00828b" "#007a3c" "#00a296"]
    :min-de 18.5
    :min-white 2.26
    :note "Softer pinks and teals. Same seeds as Proposal 3, different filter."}])

(def requested
  {:id "requested-seeds"
   :title "Requested seeds"
   :name "Piano + favorite"
   :seeds [:plum :blue :orange :pink]
   :mode "difference"
   :mode-label "Difference"
   :hexes ["#1e8ce1" "#e1871e" "#e15078" "#ff05c3" "#ff3c69" "#00375a"]
   :min-de 19.6
   :min-white 2.73
   :note "Uses the exact four seeds: the piano-icon case, white-key and black-key colors, plus the favorite-heart pink."})

(defn- pairs
  [seeds]
  (vec (for [i (range (count seeds))
             j (range (inc i) (count seeds))]
         [(nth seeds i) (nth seeds j)])))

(defn- seed-for
  [id]
  (get seed-by-id id))

(defn- hex->rgb
  [hex]
  (let [h (subs hex 1)]
    [(js/parseInt (subs h 0 2) 16)
     (js/parseInt (subs h 2 4) 16)
     (js/parseInt (subs h 4 6) 16)]))

(defn- srgb-channel
  [value]
  (let [value (/ value 255)]
    (if (<= value 0.04045)
      (/ value 12.92)
      (js/Math.pow (/ (+ value 0.055) 1.055) 2.4))))

(defn- relative-luminance
  [hex]
  (let [[r g b] (map srgb-channel (hex->rgb hex))]
    (+ (* 0.2126 r) (* 0.7152 g) (* 0.0722 b))))

(defn- contrast-ratio
  [a b]
  (let [la (relative-luminance a)
        lb (relative-luminance b)]
    (/ (+ (max la lb) 0.05)
       (+ (min la lb) 0.05))))

(defn- text-on
  [hex]
  (if (> (contrast-ratio hex "#ffffff")
         (contrast-ratio hex "#000000"))
    "#ffffff"
    "#000000"))

(defn- section
  [id title lead & body]
  (into [:section {:id id :class "space-y-4"}
         [:div {:class "space-y-1"}
          [:h2 {:class "ui-heading"} title]
          [:p {:class "ui-lead"} lead]]]
        body))

(defn- bullet-list
  [items]
  [:ul {:class "m-0 list-inside list-disc space-y-1 ps-4"}
   (for [[index item] (map-indexed vector items)]
     ^{:key index} [:li item])])

(defn- seed-card
  [{:keys [id name hex source]}]
  [:div {:key (str id)
         :class "flex items-center gap-3 rounded-ui border border-line-soft bg-surface p-2"}
   [:span {:class "block h-10 w-10 shrink-0 rounded-ui border border-line-soft"
           :style {:background-color hex}
           :title hex
           :aria-hidden "true"}]
   [:span {:class "min-w-0"}
    [:span {:class "block text-xs font-semibold text-ink"} name]
    [:span {:class "block font-mono text-2xs text-ink-muted"} hex]
    [:span {:class "block text-xs text-ink-muted"} source]]])

(defn- palette-card
  [{:keys [id title name seeds mode-label hexes min-de min-white note]}]
  (let [pair-list (pairs seeds)]
    [:article {:id id :class "ui-panel space-y-4"}
     [:div {:class "flex flex-wrap items-start justify-between gap-3"}
      [:div {:class "space-y-1"}
       [:h3 {:class "ui-subheading"} (str title " · " name)]
       [:p {:class "ui-meta"}
        (str "Seeds: "
             (str/join " / " (map (comp :name seed-for) seeds))
             " · blend: " mode-label)]]
      [:span {:class "ui-badge"} "CPS 2 of 4"]]
     [:div {:class "grid gap-2 sm:grid-cols-2 lg:grid-cols-3 xl:grid-cols-6"}
      (for [[[a b] hex] (map vector pair-list hexes)]
        ^{:key (str a "-" b)}
        [:div {:class "overflow-hidden rounded-ui border border-line-soft bg-surface"}
         [:div {:class "flex h-20 items-center justify-center"
                :style {:background-color hex}
                :title hex}
          [:span {:class "font-sans text-xs font-semibold"
                  :style {:color (text-on hex)}} "Aa"]]
         [:div {:class "space-y-0.5 p-2"}
          [:div {:class "font-mono text-2xs text-ink"} hex]
          [:div {:class "ui-meta"}
           (str (:name (seed-for a)) " + " (:name (seed-for b)))]]])]
     [:p {:class "ui-meta"}
      (str "min ΔE " min-de " · min contrast against white " min-white)]
     [:p {:class "ui-copy"} note]
     [:div {:class "flex flex-wrap items-center gap-3"}
      (for [seed seeds]
        ^{:key (str seed)}
        [:span {:class "inline-flex items-center gap-1"}
         [:span {:class "inline-block h-3 w-3 rounded-full border border-line-soft"
                 :style {:background-color (:hex (seed-for seed))}
                 :aria-hidden "true"}]
         [:span {:class "ui-meta"} (:name (seed-for seed))]])]]))

(defn- seeds-section
  []
  (section "seeds"
           "Seed palette"
           "The six seeds come from the existing horogram and note-highlight colors. The favorite-heart pink is also the horogram warm highlight after orange; the piano icon contributes plum, blue, and orange. White and black remain the base UI."
           [:div {:class "grid gap-2 sm:grid-cols-2 lg:grid-cols-3"}
            (for [seed seed-colors]
              ^{:key (:id seed)} [seed-card seed])]))

(defn- proposals-section
  []
  (section "proposals"
           "Five hexany proposals"
           "Every palette uses four seeds and their six 2-of-4 CPS pair blends. Different seed sets and blend modes give each palette a different character."
           (for [palette proposals]
             ^{:key (:id palette)} [palette-card palette])))

(defn- requested-section
  []
  (section "requested"
           "Requested seed set"
           "The exact piano-icon and favorite-heart colors: plum, blue, orange, and pink."
           [palette-card requested]))

(defn- method-section
  []
  (section "method"
           "How these were selected"
           "The palettes use the same CPS subset and blend primitives as the CPS Color experiment, filtered for colors that can work on the white/black base."
           [:div {:class "ui-panel space-y-3"}
            [bullet-list
             ["Pair sets were generated with erv.cps.core/->cps (2 of 4) in the REPL."
              "Each pair was blended with the app's color-blend modes; the blend mode is the filter for this pass."
              "Candidates were checked for six unique colors, minimum pairwise CIE76 ΔE ≥ 18, and minimum contrast against white ≥ 2.2."
              "The five proposals vary seed sets and filters; the sixth uses the requested four seeds."]]
            [:p {:class "ui-meta"}
             "Scores shown on the cards are the minimum pairwise ΔE and minimum white-background contrast for the six colors."]]
           [:div {:class "ui-alert"}
            "Recommendation: start with a six-color hexany for UI accents. A ten-color dekany is useful when you want a larger family of degree or visualizer highlights, but it gives the core UI too many competing accent colors."]))

(defn screen
  []
  [:div {:class "ui-page"}
   [:div {:class "mx-auto max-w-7xl space-y-10"}
    [:header {:class "space-y-3"}
     [:div {:class "flex flex-wrap items-center justify-between gap-2"}
      [:span {:class "ui-badge"} "CPS 2 of 4 · hexany"]
      [:div {:class "flex flex-wrap items-center gap-4"}
       [:a {:class "ui-link text-xs" :href (href :routes/home)} "Home"]
       [:a {:class "ui-link text-xs"
            :href (href :routes/design-system-tailwind)}
        "Normalized design system"]
       [:a {:class "ui-link text-xs"
            :href (href :routes/design-system-tailwind-spectrum)}
        "Spectrum UI"]
       [:a {:class "ui-link text-xs"
            :href (href :routes/design-system-tailwind-nocturne)}
        "Nocturne UI"]
       [:a {:class "ui-link text-xs"
            :href (href :routes/design-system-tailwind-terrain)}
        "Terrain UI"]
       [:a {:class "ui-link text-xs" :href (href :routes/design-system)}
        "Legacy inventory"]]]
     [:h1 {:class "ui-title"} "Hexany color explorations"]
     [:p {:class "ui-lead"}
      "Five hexany proposals from the horogram seed palette, plus one using the exact piano-icon and favorite-heart seeds."]
     [:p {:class "ui-meta"}
      "White/black remains the base theme; these palettes are candidates for button and highlighted-note accents."]]
    [seeds-section]
    [proposals-section]
    [requested-section]
    [method-section]
    [:footer {:class "ui-meta border-t border-line-soft pt-4"}
     "These palettes are exploratory and have not been applied to the views yet."]]])

(defn main
  []
  [screen])
