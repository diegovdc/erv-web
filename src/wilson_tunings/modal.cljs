(ns wilson-tunings.modal
  (:require
   [wilson-tunings.utils :refer [set-body-scrolling!]]))

(defn modal [{:keys [open? close-fn children max-width z-index
                     stop-propagation?]
              :or {max-width "100%" z-index 999 stop-propagation? false}}]
  (let [close (fn []
                (close-fn)
                ;; Wait for the close to render; another modal may still be open.
                (js/setTimeout
                 (fn []
                   (when (zero? (.-length (js/document.querySelectorAll "[data-wilson-modal]")))
                     (set-body-scrolling! true)))
                 0))]
    (when open?
      (set-body-scrolling! false)
      [:div {:data-wilson-modal true
             :style {:position "fixed"
                     :top 0
                     :left 0
                     :z-index z-index
                     :background-color "#000a"
                     :height "100vh"
                     :width  "100vw"
                     :padding 16}
             :on-click (fn [ev]
                         (when stop-propagation? (.stopPropagation ev))
                         (when (identical? (.-target ev) (.-currentTarget ev))
                           (close)))}
       [:div {:style {:width "100%"
                      :max-width max-width
                      :margin "0 auto"
                      :background-color "white"
                      :padding 16
                      :max-height "100%"
                      :position "relative"
                      :overflow-y "auto"}
              :on-click (when stop-propagation?
                          (fn [ev] (.stopPropagation ev)))}
        [:div {:style {:position "absolute"
                       :top 4
                       :right 8
                       :font-size 16
                       :cursor "pointer"}
               :on-click close}
         "X"]
        children]])))
