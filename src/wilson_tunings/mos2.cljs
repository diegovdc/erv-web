(ns wilson-tunings.mos2
  (:require
   [clojure.string :as str]
   [erv.mos.degrees :as degrees]
   [erv.mos.v2.submos :as submos]
   [wilson-tunings.mos-inputs :as mos-inputs]
   [wilson-tunings.state :refer [state]]
   [wilson-tunings.utils :refer [format]]))

(defn calculate-mos [state]
  (let [state-map @state
        data (mos-inputs/generate (state-map :mos/period)
                                  (state-map :mos/generator))]
    (swap! state assoc :mos/mos data)
    data))

(defn calculate-sub-mos [i state]
  (let [state-map @state
        selected-mos (nth (state-map :mos/mos) i)]
    (swap! state assoc
           :mos/selected-mos selected-mos
           :mos/submos-data (submos/make-all-submos (int (state-map :mos/generator))
                                                    selected-mos))))

(defn render-mos-table [state mos]
  (let [unit (->> mos first (apply +) (/ 500) Math/round)]
    (map-indexed
     (fn [i intervals]
       [:table {:key i}
        [:thead [:tr [:td] [:td]]]
        [:tbody
         [:tr
          [:td {:class "bg-surface-muted"}
           (map-indexed
            (fn [i interval]
              [:span {:key i
                      :style {:display "inline-block"
                              :width (* unit interval)
                      :border-bottom "1px solid var(--color-ink)"}}
               [:span {:style {:border-left "1px solid var(--color-ink)"
                               :padding-left 3}}
                interval]])
            intervals)]
          [:td [:span {:style {:display "inline-block"
                               :text-align "center"
                               :width 20}}
                (count intervals)]
           [:button {:class "ui-button ml-0.5"
                     :on-click #(calculate-sub-mos i state)}
            "Generate Secondary MOS"]]]]])
     mos)))

(defn order-submos-using-generator-strategy
  "Attemps to order the submos modes with the generator
   by using the `degrees/get-mos-points` function"
  [generator submos]
  (let [submos-size (count submos)
        indexes (drop-last 1 (degrees/get-mos-points submos-size generator))
        res (map #(nth submos %) indexes)]
    (if (= (count res) submos-size) res submos)))

(defn render-submos-data*
  [state-map i {:keys [pattern generator submos submos-by-mos period]}]
  [:div {:key i :class "mb-2.5"}
   [:div
    [:div [:b {:class "wt__mos-secondary-data-detail-description"}
           (str (count pattern) ")" generator "/" period)]]
    [:small {:class "my-0"}
     "Generator: " generator ", "]
    [:small {:class "my-0"}
     "MOS: [" (str/join ", " pattern) "]"]]
   (->> submos
        (map-indexed
         (fn [i {:keys [mos degree mos-degrees]}]
           [:div {:key i :class "wt__mos-secondary-data-main-data"}
            [:code
             (format "mode %s: [%s], degrees: [%s]"
                     degree
                     (str/join ", " mos)
                     (str/join ", " mos-degrees))]])))])

(defn get-submos-data [state-map]
  #_(state-map :mos/submos-data)
  (if (state-map :mos/remove-generator-1)
    (filter #(not= 1 (:generator %))
            (state-map :mos/submos-data))
    (state-map :mos/submos-data)))

(defn render-submos-data [state state-map]
  (let [pattern (@state :mos/selected-mos)
        submos-data (get-submos-data state-map)
        submos (filter :true-submos? submos-data)
        neighboring-submos (remove :true-submos? submos-data)
        nothing-to-see (fn [] [:small "nil"])]
    [:div
     [:h4 {:class "mb-0"} (str "Viewing data for: ") (count pattern) ")" (apply + pattern)]
     [:small {:class "mt-0"}
      "Row: " (count pattern) ", MOS: " (str/join ", " pattern)]
     [:div
      [:div [:label "Hide MOS with generator 1"
             [:input
              {:type "checkbox"
               :class "ui-check"
               :checked (@state :mos/remove-generator-1)
               :on-click #(swap! state update :mos/remove-generator-1 not)}]]]]
     [:div {:class "mb-5"}
      [:h3 {:class "mb-0"} "Secondary MOS"]
      (if (seq submos)
        (reverse (map-indexed (partial render-submos-data* @state) submos))
        (nothing-to-see))]]))

(defn main []
  [:div
   [:h1 {:class "mb-2.5"} "Moments of symmetry calculator (V2)"]
   [:div {:class "mb-5 text-2xs"}
    "This is an version of the MOS calculator that has been optimized for calculating secondary MOS for large MOS. Therefore it does not show traverse MOS because at present they are only found in a sort of brute force way. At the moment this version does not have buttons for switching between different kinds of representation of the secondary MOS, and because of this, it only shows all modes for any given MOS."]
   [:div {:class "mb-5 text-2xs"}
    "Developed by: " [:a {:class "ui-link" :href "https://echoic.space"} "Diego Villaseñor"] " with guidance by Kraig Grady and Billy Stiltner. "
    [:a {:class "ui-link" :href "https://github.com/diegovdc/erv-web"} "Source code"]]
   [:div {:class "wt__mos-form mb-2.5"}
    [mos-inputs/inputs
     {:period (@state :mos/period)
      :generator (@state :mos/generator)
      :on-period-change #(swap! state assoc :mos/period %)
      :on-generator-change #(swap! state assoc :mos/generator %)}]
    [:button {:class "wt__mos-form-button ui-button"
              :style {:margin-top 5}
              :on-click #(calculate-mos state)} "Calculate"]]
   (when (@state :mos/mos)
     (render-mos-table state (@state :mos/mos)))
   (when (@state :mos/selected-mos)
     (render-submos-data state @state))])
