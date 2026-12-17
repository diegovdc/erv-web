(ns wilson-tunings.meru-catalog.core
  (:require
   [clojure.edn :as edn]
   [clojure.string :as str]
   [erv.horogram.v1.core :as horogram]
   [erv.mos.zig-zag :as zig-zag]
   [erv.utils.conversions :as conv]
   [erv.utils.core :refer [period-reduce round2]]
   [erv.utils.exact :as exact]
   [erv.utils.ratios :refer [ratios->scale]]
   [com.gfredericks.exact :as e]
   [quil.core :as q :include-macros true]
   [reagent.core :as r]
   [wilson-tunings.meru-catalog.icon :refer [heart-icon horogram-icon]]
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

(def favorites-storage-key "wilson-tunings.meru-catalog/favorites")
(def comments-storage-key "wilson-tunings.meru-catalog/comments")
(def heart-color "#ff5096")
(defonce favorites-download-format (r/atom "edn"))

(defn- local-storage
  []
  (try
    (.-localStorage js/window)
    (catch :default _ nil)))

(defn- read-local-json
  [k fallback]
  (try
    (let [storage (local-storage)
          raw (when storage (.getItem storage k))]
      (if raw
        (js->clj (js/JSON.parse raw))
        fallback))
    (catch :default _ fallback)))

(defn- write-local-json!
  [k value]
  (try
    (when-let [storage (local-storage)]
      (.setItem storage k (js/JSON.stringify (clj->js value))))
    (catch :default _ nil)))

(defonce favorites
  (r/atom (let [stored (read-local-json favorites-storage-key [])]
            (if (sequential? stored)
              (set (filter string? stored))
              #{}))))

(defonce comments
  (r/atom (let [stored (read-local-json comments-storage-key {})]
            (if (map? stored)
              (into {} (filter (fn [[_ value]] (string? value))) stored)
              {}))))

(defn favorite?
  [formula]
  (contains? @favorites formula))

(defn toggle-favorite!
  [formula]
  (swap! favorites
         (if (contains? @favorites formula) disj conj)
         formula)
  (write-local-json! favorites-storage-key (vec @favorites)))

(defn set-comment!
  [formula text]
  (swap! comments
         (fn [comment-map]
           (if (empty? text)
             (dissoc comment-map formula)
             (assoc comment-map formula text))))
  (write-local-json! comments-storage-key @comments))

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
(defn coefs->formula
  [coefs]
  (let [[[b a] [d c]] (-> coefs (sort) reverse)
        as-blank (fn [x] (if (= 1 x) "" x))]
    (str "Hn = " (as-blank a) "Hn-" b " + " (as-blank c) "Hn-" d)))

(defn favorite-toggle-button
  [formula]
  (let [is-favorite? (favorite? formula)]
    [:button {:type "button"
              :aria-label (if is-favorite?
                            "Remove from favorites"
                            "Add to favorites")
              :title (if is-favorite?
                       "Remove from favorites"
                       "Add to favorites")
              :on-click (fn [event]
                          (.stopPropagation event)
                          (toggle-favorite! formula))
              :style {:background "none"
                      :border "none"
                      :padding 0
                      :cursor "pointer"
                      :display "inline-flex"
                      :align-items "center"
                      :line-height 0}}
     [heart-icon {:size 20
                  :filled? is-favorite?
                  :color heart-color}]]))

(defn formula-favorite-heart
  [formula]
  (when (favorite? formula)
    [:span {:aria-hidden "true"
            :style {:display "inline-flex"
                    :align-items "center"}}
     [heart-icon {:size 14
                  :filled? true
                  :color heart-color}]]))

(defn formula-comments
  [formula]
  (let [text (get @comments formula "")]
    [:div {:style {:margin-top 16
                   :border-top "1px solid #ddd"
                   :padding-top 12}}
     [:h4 {:style {:margin "0 0 6px"}} "Comments"]
     [:textarea {:value text
                 :rows 3
                 :placeholder "Add comments about this formula..."
                 :aria-label "Comments for this formula"
                 :style {:width "100%"
                         :box-sizing "border-box"
                         :font-family "inherit"
                         :font-size 13}
                 :on-change (fn [event]
                              (set-comment!
                               formula
                               (.. event -target -value)))}]
     [:div {:style {:margin-top 6
                    :font-size 12
                    :color "#666"}}
      "Favorites and comments are stored in this browser's local storage only. No data leaves the app."]]))

(defn formula-synth-links
  [formula]
  (let [saving? (r/atom false)]
    (fn [formula]
      (let [is-favorite? (favorite? formula)
            linked (midi/presets-for-formula formula)
            matches (midi/matching-presets)
            unlinked-matches (remove (fn [preset]
                                       (some #{formula} (:formulas preset)))
                                     matches)]
        (when (or is-favorite? (seq linked))
          [:div {:style {:margin "0 0 12px"
                         :padding-bottom 12
                         :border-bottom "1px solid #ddd"}}
           [:h4 {:style {:margin "0 0 4px" :font-size 14}}
            "Synth presets for this formula"]
           (if (seq linked)
             [:div
              (for [preset linked]
                ^{:key (:id preset)}
                [midi/preset-row {:preset preset
                                  :formula formula
                                  :allow-delete? true
                                  :allow-unlink? true}])]
             [:p {:style {:margin "0 0 6px"
                          :font-size 12
                          :color "#666"}}
              "No synths linked yet."])
           (if is-favorite?
             (cond
               (seq unlinked-matches)
               [:div
                [:div {:style {:margin "0 0 4px" :font-size 12}}
                 "Link current synth:"]
                (for [preset unlinked-matches]
                  ^{:key (:id preset)}
                  [:button {:type "button"
                            :style {:margin-right 4}
                            :on-click (fn [event]
                                        (.stopPropagation event)
                                        (midi/link-preset-to-formula!
                                         (:id preset) formula))}
                   (str "Link " (:name preset))])]

               (seq matches)
               [:p {:style {:margin "0 0 6px"
                            :font-size 12
                            :color "#666"}}
                "Current synth is linked to this formula."]

               :else
               [:div
                (when-not @saving?
                  [:button {:type "button"
                            :on-click (fn [event]
                                        (.stopPropagation event)
                                        (reset! saving? true))}
                   "Save current synth & link"])
                (when @saving?
                  [midi/preset-details-form
                   {:default-name (midi/default-preset-name)
                    :submit-label "Save & link"
                    :on-submit (fn [{:keys [name tags]}]
                                 (let [preset (midi/save-preset! name tags)]
                                   (midi/link-preset-to-formula!
                                    (:id preset) formula)
                                   (reset! saving? false)
                                   preset))
                    :on-cancel (fn []
                                 (reset! saving? false))}])])
             [:p {:style {:margin "0 0 6px"
                          :font-size 12
                          :color "#666"}}
              "Favorite this formula to link synth presets."])])))))

(defn data-view [data]
  (let [fd @filter-data
        loaded-source-id (some-> @midi/loaded-scale-info :source-id)]
    (map
     (fn [{:keys [coefs g mos/analysis] :as series}]
       [:div {:key (str coefs)
              :style {:background-color (when (= loaded-source-id [coefs g])
                                          "#fff7d1")}}
        [:div {:style {:display "flex"
                       :align-items "center"
                       :gap 6
                       :color "green"}}
         (coefs->formula coefs)
         [formula-favorite-heart (coefs->formula coefs)]]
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
  (filter (fn [{:keys [coefs g mos/analysis]}]
            (let [Ls-set (->> analysis (map :Ls) set)
                  size-set (->> analysis (map :size) set)
                  g-cents (ratio->cents* g)
                  {:keys [g-min g-max Ls-pattern size favorites-only?]
                   :or {g-min 0 g-max 10000}} @filter-data]
              (and (>= g-cents g-min)
                   (<= g-cents g-max)
                   (if Ls-pattern (Ls-set Ls-pattern) true)
                   (if size (size-set size) true)
                   (if favorites-only?
                     (favorite? (coefs->formula coefs))
                     true))))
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

     [:label {:style {:margin-left 8
                      :text-wrap "nowrap"}}
      [:input {:type "checkbox"
               :checked (@filter-data :favorites-only?)
               :on-change (fn [e]
                            (swap! filter-data assoc :favorites-only?
                                   (some-> e .-target .-checked)))}]
      "Favorites only"]

     [:button {:on-click (fn [_]
                           (reset! display-data (reverse (sort-by :g (get-filtered-data))))
                           (reset! display-data-page 0))}
      "Search"]]))

(defn favorite-entries
  []
  (let [series-by-formula (into {}
                                (map (fn [series]
                                       [(coefs->formula (:coefs series)) series]))
                                @meru-data)
        entries (map (fn [formula]
                       (let [series (get series-by-formula formula)
                             generator (:g series)]
                         {:formula formula
                          :generator generator
                          :generator_cents (when (some? generator)
                                             (round2 3 (ratio->cents* generator)))
                          :comments (get @comments formula "")}))
                     @favorites)
        groups (group-by #(some? (:generator %)) entries)]
    (vec (concat (sort-by :generator (get groups true []))
                 (sort-by :formula (get groups false []))))))

(defn csv-field
  [value]
  (let [text (if (nil? value) "" (str value))]
    (if (or (str/includes? text ",")
            (str/includes? text "\"")
            (str/includes? text "\n")
            (str/includes? text "\r"))
      (str "\"" (str/replace text "\"" "\"\"") "\"")
      text)))

(defn favorites->csv
  [entries]
  (let [rows (map (fn [{:keys [formula generator generator_cents comments]}]
                    (str/join "," [(csv-field formula)
                                   (csv-field generator)
                                   (csv-field generator_cents)
                                   (csv-field comments)]))
                  entries)]
    (str (str/join "\n" (cons "formula,generator,generator_cents,comments" rows)) "\n")))

(defn download-text!
  [filename text mime-type]
  (let [blob (js/Blob. #js [text] #js {:type mime-type})
        url (js/URL.createObjectURL blob)
        link (js/document.createElement "a")]
    (set! (.-href link) url)
    (set! (.-download link) filename)
    (.appendChild js/document.body link)
    (.click link)
    (.removeChild js/document.body link)
    (js/setTimeout (fn [] (js/URL.revokeObjectURL url)) 100)))

(defn favorite-edn-export
  []
  (let [favorites (mapv
                   (fn [entry]
                     (let [linked (->> (midi/presets-for-formula (:formula entry))
                                       (sort-by :name))]
                       (assoc entry :presets (mapv :id linked))))
                   (favorite-entries))
        linked (->> favorites
                    (mapcat (fn [favorite]
                              (midi/presets-for-formula (:formula favorite))))
                    (reduce (fn [acc preset]
                              (assoc acc (:id preset) preset))
                            {})
                    vals
                    (sort-by :name)
                    vec)]
    {:preset/version 1
     :presets (midi/presets-by-id linked)
     :favorites favorites}))

(defn download-favorites!
  [format]
  (let [entries (favorite-entries)]
    (cond
      (= format "json")
      (download-text! "meru-favorites.json"
                      (js/JSON.stringify (clj->js entries) nil 2)
                      "application/json")

      (= format "csv")
      (download-text! "meru-favorites.csv"
                      (favorites->csv entries)
                      "text/csv")

      :else
      (download-text! "meru-favorites.edn"
                      (str (pr-str (favorite-edn-export)) "\n")
                      "application/edn"))))

(defn favorites-download
  []
  (let [format @favorites-download-format
        favorite-count (count @favorites)]
    [:div {:style {:margin-top 32
                   :padding-top 16
                   :border-top "1px solid #ddd"}}
     [:h3 {:style {:margin "0 0 8px"}} "Favorites"]
     [:p {:style {:margin "0 0 8px"
                  :font-size 13
                  :color "#666"}}
      (str favorite-count " favorite"
           (when (not= 1 favorite-count) "s")
           " saved locally.")]
     [:div {:style {:display "flex"
                    :align-items "center"
                    :gap 8}}
      [:label {:style {:font-size 13}}
       "Format "
       [:select {:value format
                 :aria-label "Favorite download format"
                 :on-change (fn [event]
                              (reset! favorites-download-format
                                      (.. event -target -value)))}
        [:option {:value "edn"} "EDN"]
        [:option {:value "json"} "JSON"]
        [:option {:value "csv"} "CSV"]]]
      [:button {:type "button"
                :on-click (fn [_] (download-favorites! format))}
       "Download favorites"]]
     [:p {:style {:margin "8px 0 0"
                  :font-size 12
                  :color "#666"}}
      "Each export contains formula, generator, generator_cents, and comments for every favorite. EDN also includes linked synth presets."]]))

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
                     (take display-data-page-size)))
     [favorites-download]]))

(defn horogram-canvas [{:keys [scales source-id]}]
  (r/create-class
   {:component-did-mount
    (fn [this]
      (let [{:keys [scales source-id]} (r/props this)]
        (when (seq scales)
          (let [state (horogram/draw-horogram
                       {:id horogram-id
                        :host horogram-host-id
                        :scales scales
                        :period 2
                        :title "Meru horogram"
                        :width horogram-size
                        :height horogram-size
                        :frame-rate 24
                        :on-click (fn [{:keys [scale-data index]}]
                                    ;; The callback's :note data is now
                                    ;; {:color :index}; scale loading only needs
                                    ;; the ring index and scale data.
                                    ;; With :scales, the horogram gives the
                                    ;; scale itself as :scale-data. With a
                                    ;; scale-data map, unwrap :scale.
                                    (when-let [scale* (or (:scale scale-data)
                                                         scale-data)]
                                      (midi/set-scale! scale*
                                                       {:source-id source-id
                                                        :ring-index index
                                                        :ring-size (count scale*)})))})
                applet (q/get-sketch-by-id horogram-host-id)]
            (midi/register-horogram! source-id state)
            ;; Keep the loop enabled for updates, but draw promptly first.
            (when applet
              (q/with-sketch applet (q/redraw)))))))
    :component-will-unmount
    (fn [this]
      (midi/unregister-horogram! (:source-id (r/props this)))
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

(defn horogram-area [{:keys [scales source-id]}]
  [:div {:style {:position "relative"
                 :width horogram-size
                 :height horogram-size}}
   [horogram-loader]
   (when (seq scales)
     [horogram-canvas {:key (str source-id)
                       :scales scales
                       :source-id source-id}])])

(defn horogram-modal []
  (let [{:keys [coefs g scales total-rings generating?] :as series} @selected-horogram
        source-id [coefs g]
        formula (when coefs (coefs->formula coefs))]
    (modal/modal
     {:open? (boolean series)
      :close-fn (fn [] (reset! selected-horogram nil))
      :max-width "640px"
      :children
      (when series
        [:div
         [:div {:style {:display "flex"
                        :justify-content "space-between"
                        :align-items "center"
                        :gap 16
                        :margin-bottom 8
                        :padding-right 24}}
          [:div {:style {:display "flex"
                         :align-items "center"
                         :gap 8}}
           [:h3 {:style {:margin 0}} formula]
           [favorite-toggle-button formula]]
          [:span {:style {:font-size 14}}
           (str "g = " (round2 4 g) "...  "
                (round2 2 (conv/ratio->cents g)) "c"
                (when total-rings
                  (str "  " total-rings " MOS")))]]
         [:div {:style {:margin "0 0 8px"
                        :font-size 13}}
          [midi/loaded-scale-status source-id]]
         ^{:key formula} [formula-synth-links formula]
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
                           :source-id source-id}]
           [:p "No MOS scales available for this series."])
         [formula-comments formula]])})))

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
