(ns wilson-tunings.meru-catalog.icon
  (:require [shadow.resource :as rc]))

(defn horogram-icon []
  [:img {:src (str "data:image/svg+xml;charset=utf-8,"
                   (js/encodeURIComponent (rc/inline "./horogram-icon.svg")))
         :width 24
         :height 24
         :alt ""}])
