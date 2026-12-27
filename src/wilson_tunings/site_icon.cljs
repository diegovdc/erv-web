(ns wilson-tunings.site-icon
  (:require
   [reagent.core :as r]
   [wilson-tunings.i18n :refer [tr]]))

(def icon-palettes
  [:spectrum :nocturne :terrain :piano])

(defonce selected-palette
  (r/atom nil))

(def favicon-files
  [["site-favicon-ico" "favicon.ico"]
   ["site-favicon-svg" "favicon.svg"]
   ["site-favicon-16" "favicon-16x16.png"]
   ["site-favicon-32" "favicon-32x32.png"]
   ["site-favicon-48" "favicon-48x48.png"]
   ["site-favicon-apple" "apple-touch-icon.png"]])

(defn random-palette-id
  []
  (rand-nth icon-palettes))

(defn palette-id
  []
  (or @selected-palette :spectrum))

(defn icon-path
  [palette]
  (str "/site-icons/home/home-w-" (name palette) ".svg"))

(defn favicon-path
  [palette filename]
  (str "/site-icons/favicons/" (name palette) "/" filename))

(defn- update-favicon!
  [palette]
  (when (exists? js/document)
    (doseq [[link-id filename] favicon-files]
      (when-let [link (.getElementById js/document link-id)]
        (.setAttribute link "href" (favicon-path palette filename))))))

(defn init!
  []
  (let [palette (random-palette-id)]
    (reset! selected-palette palette)
    (update-favicon! palette)
    palette))

(defn home-link
  []
  (let [palette (palette-id)
        label (tr :site.home-link)]
    [:a {:href "/"
         :rel "home"
         :class "site-home-link"
         :aria-label label
         :title label
         :data-testid "site-home-link"
         :data-icon-palette (name palette)}
     [:img {:src (icon-path palette)
            :alt ""
            :width 28
            :height 28}]]))

(defn page-heading
  ([title]
   (page-heading title {}))
  ([title {:keys [wrapper-class title-class]}]
   [:div {:class (str "site-page-heading"
                      (when wrapper-class
                        (str " " wrapper-class)))
          :data-testid "site-page-heading"}
    [home-link]
    [:h1 {:class title-class} title]]))
