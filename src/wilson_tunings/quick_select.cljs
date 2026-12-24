(ns wilson-tunings.quick-select
  (:require
   [clojure.string :as str]))

(defn quick-select
  "A keyboard-friendly select with an optional description for the selected
  option. Native select arrow-key navigation changes the value immediately."
  [{:keys [id label value options on-change disabled? placeholder data-testid]}]
  (let [options (or options [])
        option-by-value (fn [raw]
                          (some (fn [option]
                                  (when (= raw (str (:value option)))
                                    option))
                                options))
        selected (option-by-value (str (or value "")))
        selected-value (if selected (str (:value selected)) "")
        selected-description (:description selected)]
    [:div {:style {:display "flex"
                   :flex-direction "column"
                   :gap 2
                   :width "100%"}}
     [:label {:for id
              :style {:display "flex"
                      :flex-direction "column"
                      :gap 2
                      :font-size 12
                      :width "100%"}}
      [:span label]
      [:select {:id id
                :value selected-value
                :disabled disabled?
                :data-testid data-testid
                :style {:width "100%"}
                :on-change (fn [event]
                             (let [raw (.. event -target -value)
                                   option (option-by-value raw)]
                               (on-change (when option (:value option)))))}
       (when placeholder
         [:option {:value ""} placeholder])
       (for [option options]
         ^{:key (str (:value option))}
         [:option {:value (str (:value option))}
          (or (:label option) (str (:value option)))])]]
     (when (and selected-description
                (not (str/blank? selected-description)))
       [:p {:style {:margin "4px 0 0"
                    :font-size 12
                    :color "#555"}}
        selected-description])]))
