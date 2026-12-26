(ns wilson-tunings.meru-catalog.icon
  (:require [shadow.resource :as rc]))

(defn horogram-icon []
  [:img {:src (str "data:image/svg+xml;charset=utf-8,"
                   (js/encodeURIComponent (rc/inline "./horogram-icon.svg")))
         :width 24
         :height 24
         :alt ""}])

(def ^:private heart-path
  "M12 21.35l-1.45-1.32C5.4 15.36 2 12.28 2 8.5 2 5.42 4.42 3 7.5 3c1.74 0 3.41.81 4.5 2.09C13.09 3.81 14.76 3 16.5 3 19.58 3 22 5.42 22 8.5c0 3.78-3.4 6.86-8.55 11.54L12 21.35z")

(defn heart-icon
  [{:keys [size filled? color]
    :or {size 20 filled? false color "var(--color-selection)"}}]
  [:svg {:viewBox "0 0 24 24"
         :width size
         :height size
         :aria-hidden "true"}
   [:path {:d heart-path
           :fill (if filled? color "none")
           :stroke color
           :stroke-width (if filled? 0 2)
           :stroke-linejoin "round"}]])
