(ns wilson-tunings.meru-library.core
  (:require
   [clojure.edn :as edn]
   [clojure.string :as str]
   [erv.utils.conversions :as conv]
   [erv.utils.core :refer [round2]]
   [reagent.core :as r]))

(defonce ready? (r/atom false))
(defonce meru-data (r/atom nil))
(defonce filter-data (r/atom {}))
(defonce display-data (r/atom nil))
(defonce display-data-page (r/atom 0))
(def display-data-page-size 8)

(defn load-data! []
  (-> (js/fetch "/meru-convergences-1_mos-analysis.edn")
      (.then #(.text %))
      (.then (fn [%]
               (reset! meru-data (reverse (sort-by :g (:data (edn/read-string %)))))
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
     (fn [{:keys [coefs g mos/analysis]}]
       [:div {:key (str coefs)}
        (let [[[b a] [d c]] (-> coefs (sort) reverse)
              as-blank (fn [x] (if (= 1 x) "" x))]
          [:div {:style {:color "green"}} (str "Hn = " (as-blank a) "Hn-" b " + " (as-blank c) "Hn-" d)])
        [:div {:style {:display "flex"
                       :gap 16
                       :border-top "1px solid grey"}}
         [:span {:style {:color "blue"}}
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
                           (reset! display-data (get-filtered-data))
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

(defn main []
  (r/create-class
   {:component-did-mount (fn [] (load-data!))
    :reagent-render
    (fn []
      [:div
       [:h1 "Encyclopedia of Mount Meru"]
       [:p "Recurrent series data explorer"]
       (if-not @ready?
         [:p "Loading data..."]
         (main-loaded))])}))
