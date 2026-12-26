(ns wilson-tunings.scale-preview
  (:require
   [erv.utils.conversions :as conv]
   [erv.utils.core :refer [round2]]
   [erv.utils.exact :as exact]
   [wilson-tunings.i18n :refer [tr]]
   [wilson-tunings.utils :refer [format]]))

(defn- ratio->number
  [ratio]
  (if (exact/exact? ratio)
    (exact/->native ratio)
    ratio))

(defn scale-table
  "A generator-agnostic scale preview: degree, cents, and ratio."
  [{:keys [scale]}]
  [:table {:border 1}
   [:thead
    [:tr
     [:th (tr :scale-preview.degree)]
     [:th (tr :scale-preview.cents)]
     [:th (tr :scale-preview.ratio)]]]
   [:tbody
    (map-indexed
     (fn [index note]
       [:tr {:key index}
        [:td (or (:edo/degree note)
                 (:degree note)
                 index)]
        [:td (round2 4 (conv/ratio->cents (:bounded-ratio note)))]
        [:td (let [ratio (:bounded-ratio note)]
               (if (exact/exact? ratio)
                 (exact/exact->string ratio)
                 (format "%s" (.toFixed (ratio->number ratio) 6))))]])
     (or scale []))]])
