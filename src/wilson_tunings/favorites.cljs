(ns wilson-tunings.favorites
  (:require
   [reagent.core :as r]
   [wilson-tunings.i18n :refer [tr]]))

(def archive-storage-key "erv-web/scale-archive/favorites")
(def library-storage-key "erv-web/editor/scale-library/favorites")
(def preset-storage-key "erv-web/synth/presets/favorites")

(defn- local-storage
  []
  (try
    (.-localStorage js/window)
    (catch :default _ nil)))

(defn read-favorites
  [storage-key]
  (try
    (let [storage (local-storage)
          raw (when storage (.getItem storage storage-key))]
      (if raw
        (set (filter string? (js->clj (js/JSON.parse raw))))
        #{}))
    (catch :default _ #{})))

(defn write-favorites!
  [storage-key favorites]
  (try
    (when-let [storage (local-storage)]
      (.setItem storage storage-key
                (js/JSON.stringify (clj->js (vec favorites)))))
    (catch :default _ nil)))

(defonce archive-favorites
  (r/atom (read-favorites archive-storage-key)))

(defonce library-favorites
  (r/atom (read-favorites library-storage-key)))

(defonce preset-favorites
  (r/atom (read-favorites preset-storage-key)))

(defn archive-favorite?
  [id]
  (contains? @archive-favorites id))

(defn toggle-archive-favorite!
  [id]
  (swap! archive-favorites
         (if (contains? @archive-favorites id) disj conj)
         id)
  (write-favorites! archive-storage-key @archive-favorites))

(defn library-favorite?
  [name]
  (contains? @library-favorites name))

(defn toggle-library-favorite!
  [name]
  (swap! library-favorites
         (if (contains? @library-favorites name) disj conj)
         name)
  (write-favorites! library-storage-key @library-favorites))

(defn preset-favorite?
  [preset-id]
  (contains? @preset-favorites preset-id))

(defn toggle-preset-favorite!
  [preset-id]
  (swap! preset-favorites
         (if (contains? @preset-favorites preset-id) disj conj)
         preset-id)
  (write-favorites! preset-storage-key @preset-favorites))

(def ^:private heart-path
  "M12 21.35l-1.45-1.32C5.4 15.36 2 12.28 2 8.5 2 5.42 4.42 3 7.5 3c1.74 0 3.41.81 4.5 2.09C13.09 3.81 14.76 3 16.5 3 19.58 3 22 5.42 22 8.5c0 3.78-3.4 6.86-8.55 11.54L12 21.35z")

(defn heart-icon
  [{:keys [size filled? color]
    :or {size 18 filled? false color "var(--color-selection)"}}]
  [:svg {:viewBox "0 0 24 24"
         :width size
         :height size
         :aria-hidden "true"}
   [:path {:d heart-path
           :fill (if filled? color "none")
           :stroke color
           :stroke-width (if filled? 0 2)
           :stroke-linejoin "round"}]])

(defn favorite-toggle-button
  [{:keys [favorite? on-toggle testid]}]
  (let [label (tr (if favorite?
                    :favorites.remove
                    :favorites.add))]
    [:button {:type "button"
              :class "ui-icon-button"
              :aria-label label
              :title label
              :aria-pressed (str (boolean favorite?))
              :data-testid testid
              :on-click (fn [event]
                          (.stopPropagation event)
                          (on-toggle))}
     [heart-icon {:filled? favorite?
                  :size 16}]]))
