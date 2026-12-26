(ns wilson-tunings.quick-select
  (:require
   [clojure.string :as str]))

(defn quick-select
  "A keyboard-friendly select with an optional description for the selected
  option. Up/Down change the value immediately; optional :on-left and
  :on-right callbacks consume Left/Right."
  [{:keys [id label value options on-change on-left on-right disabled?
           placeholder data-testid]}]
  (let [options (or options [])
        option-by-value (fn [raw]
                          (some (fn [option]
                                  (when (= raw (str (:value option)))
                                    option))
                                options))
        selected (option-by-value (str (or value "")))
        selected-value (if selected (str (:value selected)) "")
        selected-description (:description selected)
        on-key-down
        (fn [event]
          (let [key (.-key event)
                down? (or (= key "ArrowDown") (= key "Down"))
                up? (or (= key "ArrowUp") (= key "Up"))
                left? (or (= key "ArrowLeft") (= key "Left"))
                right? (or (= key "ArrowRight") (= key "Right"))]
            (when (or down? up?)
              (.preventDefault event)
              (let [target (.-target event)
                    current (.-selectedIndex target)
                    option-count (count options)
                    first-index (if placeholder 1 0)
                    last-index (dec (+ option-count
                                      (if placeholder 1 0)))
                    next-index (cond
                                 (or (neg? last-index)
                                     (< last-index first-index))
                                 current
                                 (and up? (< current first-index))
                                 current
                                 down? (min last-index
                                            (max first-index
                                                 (inc current)))
                                 :else (max first-index
                                            (dec current)))]
                (when (not= next-index current)
                  (set! (.-selectedIndex target) next-index)
                  (when-let [option (get options
                                         (if placeholder
                                           (dec next-index)
                                           next-index))]
                    (on-change (:value option))))))
            (when (and left? on-left)
              (.preventDefault event)
              (on-left event))
            (when (and right? on-right)
              (.preventDefault event)
              (on-right event))))]
    [:div {:style {:display "flex"
                   :flex-direction "column"
                   :gap 2
                   :width "100%"}}
     [:label {:for id
              :style {:display "flex"
                      :flex-direction "column"
                      :gap 2
                      :font-size "var(--text-xs)"
                      :width "100%"}}
      [:span label]
      [:select {:id id
                :value selected-value
                :disabled disabled?
                :data-testid data-testid
                :style {:width "100%"}
                :on-key-down on-key-down
                :on-change (fn [event]
                             (let [raw (.. event -target -value)
                                   option (option-by-value raw)]
                               (on-change (when option (:value option))))) :class "ui-select w-auto"}
       (when placeholder
         [:option {:value ""} placeholder])
       (for [option options]
         ^{:key (str (:value option))}
         [:option {:value (str (:value option))}
          (or (:label option) (str (:value option)))])]]
     (when (and selected-description
                (not (str/blank? selected-description)))
       [:p {:style {:margin "4px 0 0"
                    :font-size "var(--text-xs)"
                    :color "var(--color-ink-muted)"}}
        selected-description])]))
