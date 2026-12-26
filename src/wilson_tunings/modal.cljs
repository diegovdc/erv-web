(ns wilson-tunings.modal
  (:require
   [reagent.core :as r]
   [wilson-tunings.i18n :refer [tr]]
   [wilson-tunings.utils :refer [set-body-scrolling!]]))

(defn- restore-body-scrolling!
  []
  ;; Wait for the modal DOM to disappear; another modal may still be open.
  (js/setTimeout
   (fn []
     (when (zero? (.-length (js/document.querySelectorAll "[data-wilson-modal]")))
       (set-body-scrolling! true)))
   0))

(defn- modal-content [{:keys [close-fn children max-width z-index
                              stop-propagation?]
                       :or {max-width "100%" z-index 999 stop-propagation? false}}]
  (let [close (fn []
                (close-fn)
                (restore-body-scrolling!))]
    [:div {:data-wilson-modal true
           :class "ui-modal-backdrop items-start"
           :style {:z-index z-index}
           :on-click (fn [ev]
                       (when stop-propagation? (.stopPropagation ev))
                       (when (identical? (.-target ev) (.-currentTarget ev))
                         (close)))}
     [:div {:class "ui-modal"
            :style {:max-width max-width
                    :max-height "100%"}
            :on-click (when stop-propagation?
                        (fn [ev] (.stopPropagation ev)))}
      [:button {:type "button"
                :class "ui-icon-button absolute right-2 top-2"
                :aria-label (tr :modal.close)
                :on-click close}
       "×"]
      children]]))

(def modal-content-class
  (r/create-class
   {:component-did-mount
    (fn []
      (set-body-scrolling! false))
    :component-will-unmount
    (fn []
      (restore-body-scrolling!))
    :reagent-render
    (fn [props]
      (modal-content props))}))

(defn modal [{:keys [open?] :as props}]
  (when open?
    [modal-content-class props]))
