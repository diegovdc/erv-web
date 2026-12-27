(ns wilson-tunings.mos
  (:require
   [clojure.string :as str]
   [erv.mos.core :as mos]
   [erv.mos.degrees :as degrees]
   [reitit.frontend.easy :as rtfe]
   [reagent.core :as r]
   [wilson-tunings.marwa :as marwa]
   [wilson-tunings.mos-horogram :as mos-horogram]
   [wilson-tunings.mos-inputs :as mos-inputs]
   [wilson-tunings.i18n :refer [tr]]
   [wilson-tunings.site-icon :as site-icon]
   [wilson-tunings.state :refer [state]]
   [wilson-tunings.utils :refer [format]]))

(defonce result-view (r/atom :horogram))
(defonce selected-ring (r/atom nil))

(defn calculate-mos [state]
  (let [state-map @state
        data (mos-inputs/generate (state-map :mos/period)
                                  (state-map :mos/generator))]
    (swap! state assoc :mos/mos data)
    (reset! selected-ring nil)
    data))

(defn calculate-sub-mos [i state]
  (let [state-map @state
        selected-mos (nth (state-map :mos/mos) i)]
    (swap! state assoc
           :mos/selected-mos selected-mos
           :mos/submos-data (mos/make-all (int (state-map :mos/generator))
                                          selected-mos
                                          (state-map :mos/mos)))))

(defn marwa-permutations!
  [intervals]
  (marwa/set-marwa-mos-pattern-str! (str/join "," intervals))
  (marwa/set-marwa! intervals)
  (rtfe/push-state :routes/marwa))

(defn render-mos-table [state mos]
  (let [unit (->> mos first (apply +) (/ 500) Math/round)]
    (map-indexed
     (fn [i intervals]
       (let [selected? (= i @selected-ring)
             selected-style (when selected?
                              {:background-color
                               "color-mix(in srgb, var(--color-theme-control) 8%, white)"})]
         [:table {:key i :class "ui-table ui-table--compact w-auto"}
          [:tbody
           [:tr {:class "cursor-pointer"
                 :on-click (fn [_]
                             (reset! selected-ring i)
                             (mos-horogram/load-pattern-to-synth! intervals))}
            [:td {:class (when-not selected? "bg-surface-muted")
                  :style selected-style}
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
            [:td {:style selected-style}
             [:span {:style {:display "inline-block"
                             :text-align "center"
                             :width 20}}
              (count intervals)]
             [:button {:class "ui-button ml-0.5"
                       :on-click (fn [event]
                                   (.stopPropagation event)
                                   (calculate-sub-mos i state))}
              (tr :mos.generate-secondary)]
             [:button {:class "ui-button ml-0.5"
                       :on-click (fn [event]
                                   (.stopPropagation event)
                                   (marwa-permutations! intervals))}
              (tr :mos.marwa-permutations)]]]]]))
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
     (tr :mos.submos.generator {:generator generator})]
    [:small {:class "my-0"}
     (tr :mos.submos.mos {:pattern (str/join ", " pattern)})]]
   (case (state-map :mos/submos-representation-mode)
     :all-modes (->> submos
                     (order-submos-using-generator-strategy generator)
                     (map-indexed
                      (fn [i {:keys [mos degree mos-degrees]}]
                        [:div {:key i :class "wt__mos-secondary-data-main-data"}
                         [:code
                          (tr :mos.mode-label
                              {:mode degree
                               :mos (str/join ", " mos)
                               :degrees (str/join ", " mos-degrees)})]])))
     :unique-mos (map (fn [[mos group]]
                        (let [zero-rotation
                              (->> group
                                   (filter #(-> % :rotation :at-zero?))
                                   first
                                   :rotation
                                   :mos)]
                          [:div {:key mos
                                 :class "wt__mos-secondary-data-main-data wt__mos-secondary-data-main-data--unique"}
                           [:code (when-not zero-rotation {:style {:color "var(--color-danger)"}})
                            (format "[%s]"
                                    (str/join "," (or zero-rotation mos)))
                            (when-not zero-rotation
                              [:small (str " " (tr :mos.unique-no-rotation))])]]))
                      submos-by-mos)
     nil)])

(defn maybe-remove-generator-1
  [remove-generator-1? submos-data]
  (if remove-generator-1?
    (filter #(not= 1 (:generator %))
            submos-data)
    submos-data))

(defn render-submos-data [state state-map]
  (let [pattern (@state :mos/selected-mos)
        submos-data (state-map :mos/submos-data)
        submos*  (filter :true-submos? submos-data)
        submos (maybe-remove-generator-1
                (state-map :mos/remove-generator-1)
                submos*)
        neighboring-submos (maybe-remove-generator-1
                            (state-map :mos/remove-generator-1)
                            (remove :true-submos? submos-data))
        nothing-to-see (fn [] [:small (tr :mos.no-submos)])]
    [:div
     [:h4 {:class "mb-0"} (tr :mos.viewing-data
                                {:count (count pattern)
                                 :sum (apply + pattern)})]
     [:small {:class "mt-0"}
      (tr :mos.row-label
          {:count (count pattern)
           :pattern (str/join ", " pattern)})]
     [:div
      [:button {:class (str "ui-button "
                            (when (= :all-modes (state-map :mos/submos-representation-mode))
                              "bg-selection"))
                :on-click #(swap! state assoc
                                  :mos/submos-representation-mode :all-modes)}
       (tr :mos.show-modes)]
      [:button {:class (str "ui-button "
                            (when (= :unique-mos (state-map :mos/submos-representation-mode))
                              "bg-selection"))
                :on-click #(swap! state assoc
                                  :mos/submos-representation-mode :unique-mos)}
       (tr :mos.show-unique) [:small (str " " (tr :mos.show-unique-help))]]
      [:div [:label (tr :mos.hide-generator-1)
             [:input
              {:type "checkbox"
               :checked (@state :mos/remove-generator-1)
               :on-click #(swap! state update :mos/remove-generator-1 not) :class "ui-check"}]
             [:small (str " " (tr :mos.hide-generator-1-help))]]]]
     [:div {:class "mb-5"}
      [:h3 {:class "mb-0"} (tr :mos.secondary-mos)]
      (when (> (count submos*) (count submos))
        [:div [:small {:style {:color "var(--color-danger)"}}
               (tr :mos.hidden-secondary)]])
      (if (seq submos)
        (reverse (map-indexed (partial render-submos-data* @state) submos))
        (nothing-to-see))
      [:h3 {:class "mb-0"} (tr :mos.traverse-mos)]
      [:div [:small (tr :mos.traverse-description)]]
      (if (seq neighboring-submos)
        (reverse (map-indexed (partial render-submos-data* @state) neighboring-submos))
        (nothing-to-see))]]))

(defn attribution
  []
  (let [[before rest] (str/split (tr :mos.attribution) #"\{developer\}" 2)
        [middle after] (str/split (or rest "") #"\{source\}" 2)]
    [:div {:class "mb-5 text-2xs"}
     before
     [:a {:class "ui-link" :href "https://echoic.space"} "Diego Villaseñor"]
     middle
     [:a {:class "ui-link" :href "https://github.com/diegovdc/erv-web"}
      (tr :mos.source-code)]
     (or after "")]))

(defn main []
  [:div
   [site-icon/page-heading (tr :mos.title) {:wrapper-class "mb-2.5"}]
   [attribution]
   [:div {:class "wt__mos-form mb-2.5"}
    [mos-inputs/inputs
     {:period (@state :mos/period)
      :generator (@state :mos/generator)
      :on-period-change #(swap! state assoc :mos/period %)
      :on-generator-change #(swap! state assoc :mos/generator %)}]
    [:button {:class "wt__mos-form-button ui-button"
              :style {:margin-top 5}
              :on-click #(calculate-mos state)} (tr :mos.calculate)]]
   (when (@state :mos/mos)
     (let [mos (@state :mos/mos)]
       [:div
        [mos-horogram/view-selector "mos-result-view"
         @result-view
         #(reset! result-view %)]
        (if (= :table @result-view)
          (render-mos-table state mos)
          [:div
           (when (nil? @selected-ring)
             [:p {:class "ui-meta mb-2.5 text-center"}
              (tr :mos.click-ring)])
           [mos-horogram/selected-ring-actions
            {:mos mos
             :selected-index @selected-ring
             :on-secondary (fn [i] (calculate-sub-mos i state))
             :on-marwa marwa-permutations!}]
           [:div {:class "flex justify-center"}
            [mos-horogram/horogram-view
             {:mos mos
              :selected-index @selected-ring
              :on-ring-click #(reset! selected-ring %)}]]])]))
   (when (@state :mos/selected-mos)
     (render-submos-data state @state))])
