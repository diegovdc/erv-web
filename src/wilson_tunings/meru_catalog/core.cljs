(ns wilson-tunings.meru-catalog.core
  (:require
   [clojure.edn :as edn]
   [erv.horogram.v1.core :as horogram]
   [erv.utils.conversions :as conv]
   [erv.utils.core :refer [round2]]
   [reagent.core :as r]
   [wilson-tunings.modal :as modal]))

(defonce ready? (r/atom false))
(defonce meru-data (r/atom nil))
(defonce filter-data (r/atom {}))
(defonce display-data (r/atom nil))
(defonce display-data-page (r/atom 0))
(def display-data-page-size 8)
(defonce selected-horogram (r/atom nil))
(def horogram-size 600)
(def horogram-id ::meru-horogram)
(def horogram-host-id "meru-horogram-canvas")

;; The horogram only needs numeric scale degrees. Generating them directly
;; avoids the exact-ratio conversion limits of gen->mos-ratios in ClojureScript.
(defn period-reduce-number
  [period ratio]
  (loop [ratio ratio]
    (cond
      (>= ratio period) (recur (/ ratio period))
      (< ratio 1) (recur (* ratio period))
      :else ratio)))

(defn generator->scale
  [period generator size]
  (let [generator* (period-reduce-number period generator)]
    (loop [ratios [1]
           ratio generator*
           n 1]
      (if (>= n size)
        (->> ratios
             sort
             (mapv (fn [ratio] {:bounded-ratio ratio})))
        (recur (conj ratios (period-reduce-number period ratio))
               (period-reduce-number period (* ratio generator*))
               (inc n))))))

;; Each :size in the catalog's :mos/analysis is one ring in the horogram.
(defn series->horogram-scales
  [{:keys [g mos/analysis]}]
  (let [sizes (mapv :size analysis)]
    (when (seq sizes)
      (mapv #(generator->scale 2 g %) sizes))))

(defn open-horogram! [series]
  (reset! selected-horogram
          (assoc series :scales (series->horogram-scales series))))

(defn load-data! []
  (-> (js/fetch "/meru-convergences-1_mos-analysis.edn")
      (.then #(.text %))
      (.then (fn [%]
               (reset! meru-data (:data (edn/read-string %)))
               (reset! display-data @meru-data)
               (reset! ready? true)))))
(comment

  (->> @meru-data
       (map :coefs)
       frequencies
       vals
       frequencies))
(defn data-view [data]
  (let [fd @filter-data]
    (map
     (fn [{:keys [coefs g mos/analysis] :as series}]
       [:div {:key (str coefs)}
        (let [[[b a] [d c]] (-> coefs (sort) reverse)
              as-blank (fn [x] (if (= 1 x) "" x))]
          [:div {:style {:color "green"}} (str "Hn = " (as-blank a) "Hn-" b " + " (as-blank c) "Hn-" d)])
        [:div {:style {:display "flex"
                       :gap 16
                       :border-top "1px solid grey"}}
         [:span {:style {:color "blue"
                         :cursor "pointer"}
                 :title "Click to show horogram"
                 :on-click (fn [_] (open-horogram! series))}
          (str (round2 4 g) "...") [:br]
          (str (round2 2 (conv/ratio->cents g)) "c")]
         (->> analysis
              (remove #(and (:size fd) (:only-this-size? fd)
                            (not= (:size %) (:size fd))))
              (map
               (fn [{:keys [Ls Ls-diff size]}]
                 [:span
                  {:key Ls
                   :style {:flex-shrink 0
                           :color (when (= size (fd :size)) "red")
                           :text-decoration (when (= size (fd :size)) "underline")
                           :background-color (when (< Ls-diff 15) "lightgreen")}}
                  [:span {:style {:text-wrap "nowrap"}}
                   [:span {:style {:background-color "#43A3"}} size]
                   " " Ls]
                  [:br]
                  [:small "L:s "] Ls-diff "c  "])))]])
     data)))

(def ratio->cents* (memoize conv/ratio->cents))

(defn get-filtered-data []
  (filter (fn [{:keys [g mos/analysis]}]
            (let [Ls-set (->> analysis (map :Ls) set)
                  size-set (->> analysis (map :size) set)
                  g-cents (ratio->cents* g)
                  {:keys [g-min g-max Ls-pattern size]
                   :or {g-min 0 g-max 10000}} @filter-data]
              (and (>= g-cents g-min)
                   (<= g-cents g-max)
                   (if Ls-pattern (Ls-set Ls-pattern) true)
                   (if size (size-set size) true))))
          @meru-data))

(defn filters []
  (let [input-style {:width 100}]
    [:div
     [:input {:style input-style
              :type "number"
              :placeholder "g min (cents)"
              :value (@filter-data :g-min)
              :on-change (fn [e]
                           (let [val (some-> e .-target .-value)]
                             (swap! filter-data assoc :g-min (if-not (empty? val)
                                                               (js/Number val)
                                                               0))))}]
     [:input {:style input-style
              :type "number"
              :placeholder "g max (cents)"
              :value (@filter-data :g-max)
              :on-change (fn [e]
                           (let [val (some-> e .-target .-value)]
                             (swap! filter-data assoc :g-max (if-not (empty? val)
                                                               (js/Number val)
                                                               10000))))}]
     [:input {:style input-style
              :type "text"
              :placeholder "Ls pattern"
              :value (@filter-data :Ls)
              :on-change (fn [e]
                           (let [val (some-> e .-target .-value)]
                             (swap! filter-data assoc :Ls (if-not (empty? val) val nil))))}]

     [:span {:style {:display "inline-flex"
                     :flex-direction "column"}}
      [:input {:style input-style
               :type "text"
               :placeholder "Size"
               :value (@filter-data :size)
               :on-change (fn [e]
                            (let [val (some-> e .-target .-value)]
                              (swap! filter-data assoc :size (if-not (empty? val) (js/Number val) nil))))}]
      [:label {:style {:width 100
                       :text-wrap "nowrap"}}
       [:input {:type "checkbox"
                :checked (@filter-data :only-this-size?)
                :on-change (fn [e]
                             (let [val (some-> e .-target .-checked)]
                               (println val)
                               (swap! filter-data assoc :only-this-size? val)))}]
       "Only show selected size"]]

     [:button {:on-click (fn [_]
                           (reset! display-data (reverse (sort-by :g (get-filtered-data))))
                           (reset! display-data-page 0))}
      "Search"]]))

(defn main-loaded []
  (let [max-pages (Math/ceil
                   (/ (count @display-data)
                      display-data-page-size))]
    [:div
     (filters)
     [:div {:style {:padding-top 16}}]
     [:div [:button
            {:on-click (fn [_]
                         (swap! display-data-page
                                (comp #(max % 0) dec)))}
            "<"]
      [:span (min (inc @display-data-page) max-pages) "/" max-pages]
      [:button
       {:on-click (fn [_]
                    (swap! display-data-page
                           (comp #(min % max-pages)
                                 inc)))}
       ">"]]
     [:div {:style {:padding-top 16}}]
     (data-view (->> @display-data
                     (drop (* @display-data-page
                              display-data-page-size))
                     (take display-data-page-size)))]))

(defn horogram-canvas [{:keys [scales]}]
  (r/create-class
   {:component-did-mount
    (fn [this]
      (when (seq (:scales (r/props this)))
        (horogram/draw-horogram
         {:id horogram-id
          :host horogram-host-id
          :scales (:scales (r/props this))
          :period 2
          :title "Meru horogram"
          :width horogram-size
          :height horogram-size})))
    :component-will-unmount
    (fn [_]
      (horogram/close-horogram! horogram-id))
    :reagent-render
    (fn [_]
      [:div {:id horogram-host-id
             :style {:width horogram-size
                     :height horogram-size}}])}))

(defn horogram-modal []
  (let [{:keys [coefs g mos/analysis scales]} @selected-horogram]
    (modal/modal
     {:open? (boolean series)
      :close-fn (fn [] (reset! selected-horogram nil))
      :max-width "640px"
      :children
      (when series
        [:div
         [:div {:style {:display "flex"
                        :justify-content "space-between"
                        :align-items "baseline"
                        :margin-bottom 8
                        :padding-right 24}}
          [:h3 {:style {:margin 0}} "Horogram"]
          [:span {:style {:font-size 14}}
           (str "g = " (round2 4 g) "...  "
                (round2 2 (conv/ratio->cents g)) "c  "
                (count analysis) " MOS")]]
         (if (seq scales)
           [horogram-canvas {:key (str coefs)
                             :scales scales}]
           [:p "No MOS analysis available for this series."])])})))

(defn main []
  (r/create-class
   {:component-did-mount (fn [] (load-data!))
    :reagent-render
    (fn []
      [:div
       [:h1 "Mount Meru Catalog"]
       [:p "Recurrent series data explorer"]
       (if-not @ready?
         [:p "Loading data..."]
         (main-loaded))
       [horogram-modal]])}))
