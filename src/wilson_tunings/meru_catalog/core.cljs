(ns wilson-tunings.meru-catalog.core
  (:require
   [clojure.edn :as edn]
   [erv.horogram.v1.core :as horogram]
   [erv.mos.zig-zag :as zig-zag]
   [erv.utils.conversions :as conv]
   [erv.utils.core :refer [period-reduce round2]]
   [erv.utils.exact :as exact]
   [erv.utils.ratios :refer [ratios->scale]]
   [com.gfredericks.exact :as e]
   [quil.core :as q :include-macros true]
   [reagent.core :as r]
   [wilson-tunings.meru-catalog.icon :refer [horogram-icon]]
   [wilson-tunings.midi :as midi]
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
(def max-horogram-rings 50)
(def horogram-notice-threshold 30)
(def generator-decimal-places 3)

;; The table filters some small sizes; horograms should still start from the
;; beginning, so generate the full ring sequence from the generator.
(defn gen->scales
  [gen* period sizes]
  (let [sizes (vec (sort sizes))
        max-size (apply max 0 sizes)
        one (exact/->exact 1)
        reduced (->> (reductions e/* (repeat gen*))
                     (take (dec max-size))
                     (mapv #(period-reduce period %)))]
    (->> sizes
         (map (fn [size]
                (sort (conj (take (dec size) reduced) one))))
         (mapv #(ratios->scale period %)))))

(defn series->horogram-data
  [{:keys [g]}]
  (let [g* (round2 generator-decimal-places g)
        gen* (period-reduce 2 (exact/rationalize g*))]
    (if (= 1 gen*)
      {:scales [] :total-rings 0}
      (let [period (exact/->exact 2)
            sizes (->> (zig-zag/mos-sizes gen*
                                          :max-zig-zags 100
                                          :max-len 100
                                          :period 2)
                       dedupe
                       sort
                       vec)
            total-rings (count sizes)]
        {:scales (gen->scales gen* period (take max-horogram-rings sizes))
         :total-rings total-rings}))))

(defn open-horogram! [series]
  (reset! selected-horogram
          (-> series
              (assoc :generating? true)
              (dissoc :scales :total-rings)))
  (js/requestAnimationFrame
   (fn []
     (js/setTimeout
      (fn []
        (let [data (series->horogram-data series)]
          (swap! selected-horogram
                 (fn [current]
                   (if (and current (= (:coefs current) (:coefs series)))
                     (merge current data {:generating? false})
                     current)))))
      0))))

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
         [:div {:style {:display "flex"
                        :align-items "center"
                        :gap 8
                        :flex-shrink 0}}
          [:button {:type "button"
                    :title "Show horogram"
                    :aria-label "Show horogram"
                    :style {:background "none"
                            :border "none"
                            :padding 0
                            :cursor "pointer"
                            :display "inline-flex"
                            :align-items "center"}
                    :on-click (fn [_] (open-horogram! series))}
           [horogram-icon]]
          [:span {:style {:color "blue"
                          :cursor "pointer"}
                  :title "Click to show horogram"
                  :on-click (fn [_] (open-horogram! series))}
           (str (round2 4 g) "...") [:br]
           (str (round2 2 (conv/ratio->cents g)) "c")]]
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
          :height horogram-size
          :on-click (fn [{:keys [scale-data]}]
                      ;; With :scales, the horogram gives the scale itself as
                      ;; :scale-data. With a scale-data map, unwrap :scale.
                      (when-let [scale* (or (:scale scale-data) scale-data)]
                        (midi/set-scale! scale*)))})
        ;; The horogram is static; stop p5's 1fps redraw loop after it draws.
        (when-let [applet (q/get-sketch-by-id horogram-host-id)]
          (.noLoop applet))))
    :component-will-unmount
    (fn [_]
      (horogram/close-horogram! horogram-id))
    :reagent-render
    (fn [_]
      [:div {:id horogram-host-id
             :style {:position "relative"
                     :z-index 1
                     :width horogram-size
                     :height horogram-size}}])}))

(defn horogram-loader []
  [:div {:style {:position "absolute"
                 :top 0
                 :left 0
                 :width "100%"
                 :height "100%"
                 :display "flex"
                 :flex-direction "column"
                 :align-items "center"
                 :justify-content "center"
                 :pointer-events "none"
                 :z-index 0}}
   [:style "@keyframes meru-horogram-spin { to { transform: rotate(360deg); } }"]
   [:div {:style {:width 32
                  :height 32
                  :border "4px solid #ddd"
                  :border-top-color "#008cff"
                  :border-radius "50%"
                  :animation "meru-horogram-spin 1s linear infinite"}}]
   [:p {:style {:margin-top 12
                :color "#666"}}
    "Generating horogram..."]])

(defn horogram-area [{:keys [scales coefs]}]
  [:div {:style {:position "relative"
                 :width horogram-size
                 :height horogram-size}}
   [horogram-loader]
   (when (seq scales)
     [horogram-canvas {:key (str coefs)
                       :scales scales}])])

(defn horogram-modal []
  (let [{:keys [coefs g scales total-rings generating?] :as series} @selected-horogram]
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
                (round2 2 (conv/ratio->cents g)) "c"
                (when total-rings
                  (str "  " total-rings " MOS")))]]
         [midi/midi-connection-control]
         [midi/velocity-range-control]
         [:p {:style {:margin "0 0 8px"
                      :font-size 13
                      :color "#666"}}
          "Click a ring to load its scale into MIDI."]
         (when (and total-rings (> total-rings horogram-notice-threshold))
           [:p {:style {:margin "0 0 8px"
                        :font-size 13
                        :color "#666"}}
            (if (> total-rings max-horogram-rings)
              (str "Showing the first " max-horogram-rings " of " total-rings " MOS rings.")
              (str "This series has " total-rings " MOS rings."))])
         (if (or generating? (seq scales))
           [horogram-area {:scales scales
                           :coefs coefs}]
           [:p "No MOS scales available for this series."])])})))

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
