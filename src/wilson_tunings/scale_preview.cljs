(ns wilson-tunings.scale-preview
  (:require
   [erv.utils.conversions :as conv]
   [erv.utils.core :refer [round2]]
   [erv.utils.exact :as exact]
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
     [:th "Degree"]
     [:th "Cents"]
     [:th "Ratio"]]]
   [:tbody
    (map-indexed
     (fn [index note]
       [:tr {:key index}
        [:td (or (:edo/degree note)
                 (:degree note)
                 index)]
        [:td (round2 4 (conv/ratio->cents (:bounded-ratio note)))]
        [:td (format "%s" (.toFixed (ratio->number
                                     (:bounded-ratio note))
                                    6))]])
     (or scale []))]])
