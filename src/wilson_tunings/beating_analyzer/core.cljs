(ns wilson-tunings.beating-analyzer.core
  (:require
   ["tone" :as Tone]
   [clojure.string :as str]
   [erv.beating-analyzer.v1 :as ba]
   [erv.utils.exact :as eu]
   [re-frame.core :as rf]
   [wilson-tunings.beating-analyzer.synths :as bas]
   [wilson-tunings.intervals :as intervals]
   [wilson-tunings.modal :refer [modal]]
   [wilson-tunings.i18n :refer [tr]]
   [wilson-tunings.site-icon :as site-icon]
   [wilson-tunings.themes :as themes]
   [wilson-tunings.synthesis :as wt.s]
   [wilson-tunings.utils :refer [format parse-integers]]))

(def ^:private preset-scales
  (->> [{:name "Meta-meantone (Wilson)"
         :ratios "67/64 279/256 9/8 75/64 39/32 5/4 167/128 87/64 45/32 187/128 3/2 25/16 417/256 27/16 7/4 233/128 15/8 125/64 2/1"}
        {:name "Meta-Slendro (Grady-Wilson)"
         :ratios "49/48 25/24 7/6 19/16 4/3 65/48 3/2 37/24 151/96 7/4 43/24 2/1"}
        {:name "Centaura (Grady)"
         :ratios "33/32 9/8 7/6 5/4 4/3 11/8 3/2 14/9 5/3 7/4 15/8 2/1"}
        {:name "Evangelina (Wilson)"
         :ratios "19/18 13/12 10/9 9/8 7/6 11/9 5/4 23/18 4/3 11/8 45/32 17/12 3/2 19/12 13/8 5/3 27/16 7/4 11/6 15/8 23/12 2/1"}
        {:name "7-tone Near Equal"
         :ratios "23/21 69/56 4/3 3/2 23/14 16/9 2/1"}
        {:name "Meta-Slendro 2 (Wilson)"
         :ratios "61/60 83/80 7/6 71/60 4/3 27/20 11/8 23/15 47/30 26/15 107/60 2/1"}
        {:name "Meta-Slendro 3 (Wilson)"
         :ratios "163/160 23/20 93/80 13/10 53/40 27/20 3/2 123/80 17/10 7/4 2/1"}
        {:name "Meta-Slendro 4 (Wilson)"
         :ratios "179/176 25/22 51/44 14/11 29/22 237/176 3/2 135/88 19/11 7/4 2/1"}]
       (map #(update % :ratios (fn [s] (str/replace s #" " "\n"))))))

(def default-ratios (->> preset-scales (rand-nth) :ratios))

(def default-state
  {::ratios default-ratios
   ::root-freq 1
   ::period 2
   ::partials [1 2 3 4 5]
   ::partial-amps [1 0.9 0.8 0.7 0.6]})

(comment
  (.rampTo (-> @re-frame.db/app-db ::eq .-high) -5))

(rf/reg-event-fx
 ::init
 (fn [{:keys [db]}]
   (when-not (::eq db)
     (wt.s/init!)
     {:db (assoc db ::eq (bas/make-eq))})))

(rf/reg-sub
 ::beat-freqs
 (fn [db]
   (->> db
        ::beat-data
        (group-by #(select-keys % [:beat-freq.hz :beat-freq.factors]))
        (map (fn [[m vs]] (assoc m :instances (count vs))))
        (sort-by :beat-freq.hz))))

(rf/reg-sub
 ::filters
 (fn [db _]
   (::filters db)))

(rf/reg-sub
 ::parsed-ratios
 (fn [db _]
   (::parsed-ratios db)))

(rf/reg-sub
 ::synths
 (fn [db _]
   (::synths db)))

(rf/reg-sub
 ::ratios
 (fn [db _]    ;; :<---- trivial boilerplate we might want to skip over
   (::ratios db)))

(rf/reg-sub
 ::beat-data
 (fn [db _]    ;; :<---- trivial boilerplate we might want to skip over
   (::beat-data db)))

(rf/reg-sub
 ::periods
 :<- [::beat-data]
 (fn [beat-data]
   (sort (set (map :period beat-data)))))

(rf/reg-sub
 ::sorted-data-by-degree-pairs
 :<- [::beat-data]
 (fn [beat-data]
   (->> beat-data
        (group-by (comp (juxt :degree-1 :degree-2 :period)))
        (sort-by (comp (juxt #(nth % 2 nil) first second) first)))))

(rf/reg-sub
 ::beat-data-by-id
 :<- [::beat-data]
 (fn [beat-data]
   (reduce (fn [acc data]
             (assoc acc (::id data) data))
           {}
           beat-data)))

(rf/reg-sub
 ::partials
 (fn [db]
   (::partials db)))

(rf/reg-event-db
 ::set-partials
 (fn [db [_ data]]
   (println data)
   (assoc db ::partials data)))

(rf/reg-event-fx
 ::set-ratios
 (fn [{:keys [db]} [_ ratios]]
   {:db (assoc db ::ratios ratios)}))

(rf/reg-event-fx
 ::set-beat-data
 (fn [{:keys [db]}]
   (let [period (::period db 2)
         root-freq (::root-freq db 1)
         parsed-ratios (intervals/parse-ratio-list (::ratios db))
         beat-data (map-indexed
                    #(assoc %2 ::id %1)
                    (ba/get-beat-data (eu/->exact period)
                                      (eu/->exact root-freq)
                                      (map eu/->exact (::partials db))
                                      parsed-ratios))]
     {:db (assoc db
                 ::parsed-ratios parsed-ratios
                 ::beat-data beat-data)})))
(rf/reg-event-fx
 ::toggle-harmonic-pair-synth
 (fn
   [{:keys [db]} [_ {:as data-k
                     :keys [root-hz
                            ratio-1
                            ratio-1-partial
                            ratio-2
                            ratio-2-partial]}]]
   (let [data-k* (::id data-k)
         eq-node (::eq db)
         previous-params (get @(rf/subscribe [::synth-pairs-params])
                              (::id data-k))
         synths (get-in db [::synths data-k*])
         updated-db (if synths
                      (do
                        (doseq [synth synths] (bas/release synth))
                        (update db ::synths dissoc data-k*))

                      (let [env {:attack 102 :decay 5 :sustain 0.8 :release 102}
                            freq-1 (* root-hz
                                      (eu/->native ratio-1)
                                      (eu/->native ratio-1-partial))
                            freq-2 (* root-hz
                                      (eu/->native ratio-2)
                                      (eu/->native ratio-2-partial))
                            params {:env env, :db -32 :eq-node eq-node}
                            synths [(bas/play (bas/make-sine
                                               (merge params {:freq freq-1}
                                                      (nth previous-params 0 {}))))
                                    (bas/play (bas/make-sine
                                               (merge params {:freq freq-2}
                                                      (nth previous-params 1 {}))))]]
                        (println freq-1 freq-2)

                        (update db ::synths assoc data-k* synths)))]
     {:db updated-db})))
(rf/reg-sub
 ::partial-amps
 (fn [db]
   (::partial-amps db)))

(rf/reg-event-fx
 ::toggle-degree-pair-synth
 (fn [{:keys [db]}
      [_ id {:as _data
             :keys [root-hz
                    ratio-1
                    ratio-2]}]]
   (let [data-k* id
         eq-node (::eq db)
         synths (get-in db [::synths data-k*])
         updated-db (if synths
                      (do
                        (doseq [synth synths] (bas/release synth))
                        (update db ::synths dissoc data-k*))

                      (let [env {:attack 102 :decay 5 :sustain 0.8 :release 102}
                            freq-1 (* root-hz (eu/->native ratio-1))
                            freq-2 (* root-hz (eu/->native ratio-2))
                            params {:partial-amps @(rf/subscribe [::partial-amps])
                                    :env env
                                    :db -32
                                    :eq-node eq-node}
                            synths [(bas/play (bas/make-additive (assoc params :freq freq-1)))
                                    (bas/play (bas/make-additive (assoc params :freq freq-2)))]]
                        (println freq-1 freq-2)

                        (update db ::synths assoc data-k* synths)))]
     {:db updated-db})))

(rf/reg-event-fx
 ::update-filter
 (fn [{:keys [db]} [_ filter-key filter-data]]
   {:db (update-in db [::filters filter-key] merge filter-data)}))

(defn factors->hiccup
  "Outputs hiccup with factors in power notation"
  [factors]
  (if-not (seq factors)
    [:span 1]
    (->> (frequencies factors)
         (sort-by first)
         (map (fn [[factor power]] [:span
                                    {:key (str (eu/make-readable factors) (eu/make-readable factor) power)}
                                    (eu/make-readable factor)
                                    [:sup power]])))))

(defn beat-factors-hiccup
  [{:keys [numer denom]}]
  [:span  (factors->hiccup numer) "/" (factors->hiccup denom)])

(defn update-all-filters [source-data filter-key on?]
  (rf/dispatch [::update-filter filter-key
                (->> source-data
                     (map (fn [data] [data  on?]))
                     (into {}))]))
(let [x 1]
  (str/join (take 6 (str x))))
(defn pretty-float
  ([x]  (pretty-float 5 x))
  ([n x]
   (str/join (take n (str x)))))

(defn beat-freqs-filter
  []
  (let [beat-freqs @(rf/subscribe [::beat-freqs])
        beat-hz (map :beat-freq.hz beat-freqs)
        filters @(rf/subscribe [::filters])]
    [:div
     [:h3 (tr :beating-analyzer.beat-filter.title)]
     [:p [:b {:style {:color "var(--color-theme-control)"}}
           (tr :beating-analyzer.note-label)]
         ": "
         (tr :beating-analyzer.beat-filter.note
             {:select-all (tr :beating-analyzer.select-all)})]
     [:div {:style {:display "flex" :gap 8 :flex-wrap "wrap"}}
      [:button
       {:on-click (fn [] (update-all-filters beat-hz :beat-freqs false)) :class "ui-button"}
       (tr :beating-analyzer.deselect-all)]
      [:button
       {:on-click (fn [] (update-all-filters beat-hz :beat-freqs true)) :class "ui-button"}
       (tr :beating-analyzer.select-all)]]
     [:div {:style {:display "flex" :gap 8 :flex-wrap "wrap"}}
      (map (fn [bf]
             (let [id (:beat-freq.hz bf)]

               [:label {:key id
                        :style {:width 200
                                :flex-shrink 0}}
                [:input {:type :checkbox
                         :checked (get-in filters [:beat-freqs id] false)
                         :on-change (fn [ev]
                                      (rf/dispatch [::update-filter
                                                    :beat-freqs
                                                    {id (-> ev .-target .-checked)}])) :class "ui-check"}]
                (pretty-float (:beat-freq.hz bf)) "hz - "
                (beat-factors-hiccup  (:beat-freq.factors bf))
                " - (" (:instances bf) ")"]))
           beat-freqs)]]))

(defn degrees-filter
  []
  (let [ratios @(rf/subscribe [::parsed-ratios])
        degrees (range (count ratios))
        filters @(rf/subscribe [::filters])]
    [:div
     [:h3 (tr :beating-analyzer.degree-filter.title)]
     [:div {:style {:display "flex" :gap 8 :flex-wrap "wrap"}}
      [:button
       {:on-click (fn [] (update-all-filters degrees :degrees false)) :class "ui-button"}
       (tr :beating-analyzer.deselect-all)]
      [:button
       {:on-click (fn [] (update-all-filters degrees :degrees true)) :class "ui-button"}
       (tr :beating-analyzer.select-all)]]
     [:div {:style {:display "flex" :gap 8 :flex-wrap "wrap"}}
      (map (fn [degree]
             [:label {:key degree
                      :style {:width 40
                              :flex-shrink 0}}
              [:input {:type :checkbox
                       :checked (get-in filters [:degrees degree] true)
                       :on-change (fn [ev]
                                    (rf/dispatch [::update-filter
                                                  :degrees
                                                  {degree (-> ev .-target .-checked)}])) :class "ui-check"}]
              degree])
           degrees)]]))

(defn periods-filter
  []
  (let [periods @(rf/subscribe [::periods])
        filters @(rf/subscribe [::filters])]
    [:div
     [:h3 (tr :beating-analyzer.period-filter.title)]
     [:div {:style {:display "flex" :gap 8 :flex-wrap "wrap"}}
      [:button
       {:on-click (fn [] (update-all-filters periods :periods false)) :class "ui-button"}
       (tr :beating-analyzer.deselect-all)]
      [:button
       {:on-click (fn [] (update-all-filters periods :periods true)) :class "ui-button"}
       (tr :beating-analyzer.select-all)]]
     [:div {:style {:display "flex" :gap 8 :flex-wrap "wrap"}}
      (map (fn [period]
             [:label {:key period
                      :style {:width 40
                              :flex-shrink 0}}
              [:input {:type :checkbox
                       :checked (get-in filters [:periods period] true)
                       :on-change (fn [ev]
                                    (rf/dispatch [::update-filter
                                                  :periods
                                                  {period (-> ev .-target .-checked)}])) :class "ui-check"}]
              period])
           periods)]]))
(defn thead
  []
  (let [beat-freqs @(rf/subscribe [::beat-freqs])
        filters @(rf/subscribe [::filters])]
    (into [:tr
           [:th (tr :beating-analyzer.period)]
           [:th (tr :beating-analyzer.degrees)]]
          (keep (fn [bf]
                  (let [hz (:beat-freq.hz bf)]
                    (when-not (false? (get-in filters [:beat-freqs hz]))
                      [:th {:key hz} (str (pretty-float hz) "hz " "(" (:instances bf) ")")
                       [:br]
                       (beat-factors-hiccup  (:beat-freq.factors bf))])))
                beat-freqs))))
(rf/reg-sub
 ::beat-freqs-by-hz
 :<- [::beat-freqs]
 (fn [beat-freqs]
   (reduce
    (fn [acc {hz :beat-freq.hz
              :as data}]
      (assoc acc hz data))
    {}
    beat-freqs)))
(comment
  @(rf/subscribe [::beat-freqs-by-hz])
  @(rf/subscribe [::thead-data]))
(declare playing-synth-notifier)

(rf/reg-sub
 ::thead-data
 :<- [::beat-freqs-by-hz]
 :<- [::non-empty-columns]
 :<- [::beat-freqs-active]
 (fn [[beat-freqs-by-hz columns-hz beat-freqs-active]]
   {:period-label :beating-analyzer.period
    :degrees-label :beating-analyzer.degrees
    :hz-columns (->> columns-hz sort
                     (map (fn [hz]
                            (let [bf (beat-freqs-by-hz hz)]
                              [:th {:key hz :position "relative"}
                               (str (pretty-float hz) "hz " "(" (:instances bf) ")")
                               [:br]
                               (beat-factors-hiccup  (:beat-freq.factors bf))
                               (when (beat-freqs-active hz)
                                 (playing-synth-notifier))]))))})
 #_(let [beat-freqs @(rf/subscribe [::beat-freqs])
         filters @(rf/subscribe [::filters])]
     (into [:tr
            {} ;; do not remove this, even if unstyled, is necessary for the column filtering to take place in the `table` component. Otherwise the vector size will differ from that of the rows.
            [:th (tr :beating-analyzer.period)]
            [:th (tr :beating-analyzer.degrees)]]
           (keep (fn [bf]
                   (let [hz (:beat-freq.hz bf)]
                     (when-not (false? (get-in filters [:beat-freqs hz]))
                       [:th {:key hz} hz "hz " "(" (:instances bf) ")"
                        [:br]
                        (beat-factors-hiccup  (:beat-freq.factors bf))])))
                 beat-freqs))))

(defn non-empty-columns [rows]
  (let [col-indexes (->> rows
                         (drop-while nil?)
                         first
                         count
                         range)]
    (reduce
     (fn [acc i]
       (let [is-empty? (reduce
                        (fn [is-empty? row]
                          (let [td (nth row i)]
                            (and is-empty? (:empty? (meta td)))))
                        true
                        rows)]
         (if is-empty? acc (conj acc i))))
     []
     col-indexes)))

(comment
  (let [e (with-meta [] {:empty? true})
        f [1]]
    (non-empty-columns [[e f e e]
                        [f f e e]])))

(defn keep-row?
  [degrees-filter periods-filter  deg-pair-k]
  (and (not (false? (get degrees-filter (first deg-pair-k))))
       (not (false? (get degrees-filter (second deg-pair-k))))
       (not (false? (get periods-filter (nth deg-pair-k 2))))))

(defn make-beat-cell [data-by-hz hz]
  (let [data (data-by-hz hz)
        is-empty? (nil? (seq data))
        synths @(rf/subscribe [::synths])
        id (str (str/join (eu/make-readable data)) hz)]
    (with-meta
      [:td {:key id
            :style {:white-space "nowrap"}}
       (->> data
            (map (fn [{:as pair-data
                       :keys [ratio-1-partial ratio-2-partial]}]
                   (let [id (::id pair-data)]
                     [:span {:key id
                             :style {:border "1px solid var(--beating-pair-border)"
                                     :cursor "pointer"
                                     :background-color (if (get synths id) "var(--beating-active-pair)" "transparent")}
                             :on-click (fn [] (rf/dispatch [::toggle-harmonic-pair-synth pair-data]))}
                      (str (eu/make-readable ratio-1-partial)
                           ","
                           (eu/make-readable ratio-2-partial))]))))]
      {:empty? is-empty?})))

(comment
  @(rf/subscribe [::beat-freqs]))

(defn hidden-column?
  [beat-freqs-filter hz]
  (not (beat-freqs-filter hz)))

(defn row-not-empty?
  [beat-cells]
  (some #(not (:empty? (meta %))) beat-cells))

(defn maybe-make-row
  [beat-freqs-filter beat-freq-columns [deg-pair pair-beat-data]]
  (let [data-by-hz (group-by :beat-freq.hz pair-beat-data)
        ;; the beating harmonic pair at the given beating frequency
        beat-cells (into [] (comp (remove #(hidden-column? beat-freqs-filter (:beat-freq.hz %)))
                                  (map #(make-beat-cell data-by-hz (:beat-freq.hz %))))
                         beat-freq-columns)
        root-label (str (nth deg-pair 2) "@" (:root-hz (first pair-beat-data)) "hz")
        synths @(rf/subscribe [::synths])
        {:keys [degree-1 ratio-1 degree-2 ratio-2]} (first pair-beat-data)
        deg-pair-label (format "%s(%s),%s(%s)"
                               degree-1 (eu/make-readable ratio-1)
                               degree-2 (eu/make-readable ratio-2))
        synth-id [:degree-pair (::id (first pair-beat-data))]]
    (when (row-not-empty? beat-cells)
      (into [:tr {:key (str root-label "-" deg-pair-label)}
             [:td root-label]
             [:td
              [:span {:style {:border "1px solid var(--beating-pair-border)"
                              :cursor "pointer"
                              :background-color (if (get synths synth-id) "var(--beating-active-pair)" "transparent")}
                      :on-click (fn []
                                  (rf/dispatch
                                   [::toggle-degree-pair-synth
                                    synth-id
                                    (first pair-beat-data)]))}
               deg-pair-label]]]
            beat-cells))))

(defn make-beat-cell-data
  [synths data-by-hz hz]
  (let [data (data-by-hz hz)
        is-empty? (nil? (seq data))
        id (str (str/join (eu/make-readable data)) hz)]
    {:id id
     :beat-hz hz
     :is-empty? is-empty?
     :pairs (->> data
                 (map (fn [{:as pair-data
                            :keys [ratio-1-partial ratio-2-partial]}]
                        {:id (::id pair-data)
                         :pair-data pair-data
                         :playing? (get synths id)
                         :label (str (eu/make-readable ratio-1-partial)
                                     ","
                                     (eu/make-readable ratio-2-partial))})))}))
(defn row-not-empty?2
  [beat-cells]
  (some #(not (:is-empty? %)) beat-cells))

#_(row-not-empty?2 [{:id "1.875", :is-empty? true, :pairs ()}])

(defn maybe-make-row-data
  [beat-freqs-filter beat-freq-columns synths [deg-pair pair-beat-data]]
  (let [data-by-hz (group-by :beat-freq.hz pair-beat-data)
        ;; the beating harmonic pair at the given beating frequency
        beat-cells (into [] (comp (remove #(hidden-column? beat-freqs-filter (:beat-freq.hz %)))
                                  (map #(make-beat-cell-data synths data-by-hz (:beat-freq.hz %))))
                         beat-freq-columns)
        root-label (str (nth deg-pair 2) "@" (:root-hz (first pair-beat-data)) "hz")
        {:keys [degree-1 ratio-1 degree-2 ratio-2]} (first pair-beat-data)
        deg-pair-label (format "%s,%s (%s,%s)"
                               degree-1 degree-2
                               (eu/make-readable ratio-1)
                               (eu/make-readable ratio-2))
        synth-id [:degree-pair (::id (first pair-beat-data))]]
    (when (row-not-empty?2 beat-cells)
      {:row-key (str root-label "-" deg-pair-label)
       :root-label root-label
       :synth-id synth-id
       :beat-cells beat-cells
       :deg-pair-label deg-pair-label
       :pair-beat-data pair-beat-data})))
(rf/reg-sub
 ::rows-data
 :<- [::sorted-data-by-degree-pairs]
 :<- [::beat-freqs]
 :<- [::filters]
 :<- [::synths]
 (fn [[data-by-deg-pairs beat-freq-column-data filters synths] _]
   (let [beat-freqs-filter (:beat-freqs filters {})
         degrees-filter (:degrees filters {})
         periods-filter (:periods filters {})]
     (->> data-by-deg-pairs
          (filter #(keep-row? degrees-filter periods-filter (first %)))
           ;; NOTE `maybe-make-row` may return `nil` when all cells are empty (i.e. can occur when filtering columns)
          (keep (fn [kv-data] (maybe-make-row-data beat-freqs-filter beat-freq-column-data synths kv-data)))))))

#_(defn non-empty-columns [rows]
    (let [col-indexes (->> rows
                           (drop-while nil?)
                           first
                           count
                           range)]
      (reduce
       (fn [acc i]
         (let [is-empty? (reduce
                          (fn [is-empty? row]
                            (let [td (nth row i)]
                              (and is-empty? (:empty? (meta td)))))
                          true
                          rows)]
           (if is-empty? acc (conj acc i))))
       []
       col-indexes)))

(rf/reg-sub
 ::non-empty-columns
 :<- [::rows-data]
 (fn [rows-data]
   (->> rows-data
        (mapcat :beat-cells)
        (mapcat :pairs)
        (map (comp :beat-freq.hz :pair-data))
        set)))

(comment
  (->> @(rf/subscribe [::rows-data])
       (mapcat :beat-cells)
       (mapcat :pairs)
       first)
  @(rf/subscribe [::non-empty-columns]))

(defn table
  []
  (let [data-by-deg-pairs @(rf/subscribe [::sorted-data-by-degree-pairs]) #_(get-sorted-data-by-degree-pairs beat-data)
        beat-freq-column-data @(rf/subscribe [::beat-freqs]) #_(get-beat-freqs beat-data)
        filters @(rf/subscribe [::filters])
        beat-freqs-filter (:beat-freqs filters {})
        degrees-filter (:degrees filters {})
        periods-filter (:periods filters {})
        rows (->> data-by-deg-pairs
                  (filter #(keep-row? degrees-filter periods-filter (first %)))
                  ;; NOTE `maybe-make-row` may return `nil` when all cells are empty (i.e. can occur when filtering columns)
                  (keep (fn [kv-data] (maybe-make-row beat-freqs-filter beat-freq-column-data kv-data))))
        header (thead)
        non-empty-cols (non-empty-columns rows)
        header* (mapv #(nth header %) non-empty-cols)
        rows* (map (fn [row] (mapv #(nth row %) non-empty-cols)) rows)]
    (when (seq header*)
      [:table {:class "beating-analyzer__table"}
       [:thead header*]
       [:tbody rows*]])))

(declare get-degree-pair-id)

(defn playing-synth-notifier
  []
  [:span {:style {:display "block"
                  :height 8
                  :width 8
                  :background-color "var(--beating-playing)"
                  :position "absolute"
                  :top 0
                  :right 0}}])

(defn thead2
  [thead-data]
  (into [:tr
         {} ;; do not remove this, even if unstyled, is necessary for the column filtering to take place in the `table` component. Otherwise the vector size will differ from that of the rows.
         [:th (tr (:period-label thead-data))]
         [:th (tr (:degrees-label thead-data))]]
        (:hz-columns thead-data)))
(defn make-cell
  [synths
   non-empty-columns
   {:keys [id beat-hz pairs]}]
  (when (non-empty-columns beat-hz)
    [:td {:key id
          :style {:white-space "nowrap"}}
     (->> pairs
          (map (fn [{:keys [id label pair-data]}]
                 [:span {:key id
                         :style {:border "1px solid var(--beating-pair-border)"
                                 :cursor "pointer"
                                 :background-color (if (get synths id) "var(--beating-active-pair)" "transparent")}
                         :on-context-menu (fn [ev]
                                            (.preventDefault ev)
                                            (rf/dispatch [::toggle-beating-synth-controls id]))
                         :on-click (fn [] (rf/dispatch [::toggle-harmonic-pair-synth pair-data]))}
                  label])))]))

(comment
  (rf/dispatch [::toggle-beating-synth-controls 1]))

(defn make-rows
  [synths
   non-empty-columns
   degree-pairs-active
   {:keys [row-key
           root-label
           synth-id
           pair-beat-data
           deg-pair-label
           beat-cells]}]
  (let [pair-data (first pair-beat-data)]
    (into [:tr {:key row-key}
           [:td root-label]
           [:td
            {:position "relative"}
            [:span {:style {:border "1px solid var(--beating-pair-border)"
                            :cursor "pointer"
                            :background-color (if (get synths synth-id) "var(--beating-active-pair)" "transparent")}
                    :on-click (fn []
                                (rf/dispatch
                                 [::toggle-degree-pair-synth
                                  synth-id
                                  pair-data]))}
             deg-pair-label]
            (when (degree-pairs-active (get-degree-pair-id pair-data))
              (playing-synth-notifier))]]
          (keep #(make-cell synths non-empty-columns %) beat-cells))))

(defn table2
  []
  (let [thead-data @(rf/subscribe [::thead-data])
        synths @(rf/subscribe [::synths])
        rows-data @(rf/subscribe [::rows-data])
        non-empty-columns @(rf/subscribe [::non-empty-columns])
        degree-pairs-active @(rf/subscribe [::degree-pairs-active])]
    [:table {:class "beating-analyzer__table"}
     [:thead (thead2 thead-data)]
     [:tbody (map #(make-rows synths non-empty-columns degree-pairs-active %) rows-data)]]))

(rf/reg-event-db
 ::set-root-freq
 (fn [db [_ root-freq]]
   (when (pos? root-freq)
     (assoc db ::root-freq root-freq))))

(rf/reg-event-db
 ::set-period
 (fn [db [_ period]]
   (when (pos? period)
     (assoc db ::period (int period)))))

(rf/reg-sub
 ::root-freq
 (fn [db]
   (::root-freq db)))

(rf/reg-sub
 ::period
 (fn [db]
   (::period db)))

(defn ratios-input []
  (let [ratios @(rf/subscribe [::ratios])
        partials @(rf/subscribe [::partials])
        period @(rf/subscribe [::period])
        root-freq @(rf/subscribe [::root-freq])]
    [:div
     [:div (tr :beating-analyzer.scale)]
     [:div [:select
            {:value ratios
             :on-change (fn [ev]
                          (rf/dispatch [::set-ratios (.. ev -target -value)])) :class "ui-select w-auto"}
            [:option (tr :beating-analyzer.scale-presets)]
            (map (fn [{:keys [ratios name]}]
                   [:option {:key name :value ratios} name])
                 preset-scales)]]
     [:div [:textarea {:rows 19
                       :value ratios
                       :on-change (fn [ev]
                                    (rf/dispatch [::set-ratios (-> ev .-target .-value)])) :class "ui-textarea w-auto"}]]
     [:div [:label
            [:b (str (tr :beating-analyzer.partials-to-consider) ": ")]
            [:input {:type "text"
                     :defaultValue (str/join ", " partials)
                     :on-blur (fn [ev]
                                (rf/dispatch [::set-partials (-> ev .-target .-value parse-integers)])) :class "ui-input w-auto"}]]]
     [:div [:label (str (tr :beating-analyzer.root-frequency) ": ") [:input {:type "number"
                                               :value root-freq
                                               :on-change (fn [ev]
                                                            (rf/dispatch
                                                             [::set-root-freq
                                                              (-> ev .-target .-valueAsNumber int)])) :class "ui-input w-auto"}]]]
     [:div [:label (str (tr :beating-analyzer.period) ": ") [:input {:type "number"
                                       :value period
                                       :on-change (fn [ev]
                                                    (rf/dispatch
                                                     [::set-period
                                                      (-> ev .-target .-valueAsNumber)])) :class "ui-input w-auto"}]]]
     [:div
      [:button {:on-click (fn []
                            (rf/dispatch [::init])
                            (rf/dispatch [::set-beat-data])) :class "ui-button"}
       (tr :beating-analyzer.analyze)]]]))

(rf/reg-fx
 ::release-synths
 (fn [[synths]]
   (doseq [s synths]
     (bas/release s))))

(rf/reg-event-fx
 ::stop-all-synths
 (fn [{:keys [db]}]
   {::release-synths [(-> db ::synths vals flatten)]
    :db (dissoc db ::synths)}))

(rf/reg-fx
 ::update-synths-partial-amp
 (fn [[partial amp synths]]
   (doseq [s synths]
     (bas/set-partial-amp s (inc partial) amp))))

(rf/reg-event-fx
 ::set-default-partial-amp
 (fn [{:keys [db]} [_ partial amp synths]]
   {:db (assoc-in db [::partial-amps partial] amp)
    ::update-synths-partial-amp [partial amp synths]}))

(rf/reg-sub
 ::additive-synths
 (fn [db]
   (->> db ::synths vals flatten (filter bas/additive-synth?))))

(rf/reg-sub
 ::beat-data-pairs-by-id
 (fn [db]
   (->> db ::beat-data
        (reduce (fn [acc pair]
                  (assoc acc (::id pair) pair))
                {}))))
(comment
  @(rf/subscribe [::beat-data-pairs-by-id]))
(rf/reg-sub
 ::beat-freqs-active
 :<- [::beat-data-pairs-by-id]
 :<- [::synths]
 (fn [[beat-data-pairs-by-id synths]]
   (->> synths keys (map (comp :beat-freq.hz beat-data-pairs-by-id))
        set)))

(def get-degree-pair-id (juxt :degree-1 :degree-2 :period))
(rf/reg-sub
 ::degree-pairs-active
 :<- [::beat-data-pairs-by-id]
 :<- [::synths]
 (fn [[beat-data-pairs-by-id synths]]
   (->> synths keys
        (map #(-> (if (vector? %) (second %) %)
                  beat-data-pairs-by-id
                  get-degree-pair-id))
        set)))

(comment
  @(rf/subscribe [::degree-pairs-active])
  @(rf/subscribe [::beat-freqs-active])
  @(rf/subscribe [::synths])
  @(rf/subscribe [::additive-synths])

  @(rf/subscribe [::partial-amps]))

(rf/reg-event-fx
 ::update-total-partial-amps
 (fn [{:keys [db]} [_ new-total-partials]]
   (let [partial-amps (::partial-amps db)
         total-partials (count partial-amps)
         diff (int (- new-total-partials total-partials))
         new-partial-amps (cond
                            (zero? diff) partial-amps
                            (pos? diff) (into partial-amps (repeat diff 0))
                            :else (into [] (take (+ total-partials diff) partial-amps)))]

     {:db (assoc db ::partial-amps new-partial-amps)})))

(defn synth-controls []
  (let [partial-amps @(rf/subscribe [::partial-amps])
        synths @(rf/subscribe [::additive-synths])
        partials @(rf/subscribe [::partials])]
    [:div
     [:h3 (str (tr :beating-analyzer.synth-partials) " ")
      [:small (tr :beating-analyzer.synth-partials-help)]]
     [:label (str (tr :beating-analyzer.total-partials) ": ")
      [:input {:type "number"
               :step 1
               :min 1
               :default-value (count partial-amps)
               :on-change (fn [ev]
                            (rf/dispatch [::update-total-partial-amps
                                          (-> ev .-target .-valueAsNumber)])) :class "ui-input w-auto"}]
      [:small (str " " (tr :beating-analyzer.only-new-instances))]]
     [:div {:style {:display "flex"}}
      (map-indexed (fn [i amp]
                     (let [partial (inc i)]
                       [:label {:style {:display "flex" :flex-direction "column" :align-items "center"}
                                :key i}
                        [:input {:type "range"
                                 :min 0
                                 :max 1
                                 :default-value amp
                                 :step 0.01
                                 :style {:writing-mode "vertical-lr" :direction "rtl"}
                                 :on-change (fn [ev]
                                              (rf/dispatch [::set-default-partial-amp
                                                            i
                                                            (-> ev .-target .-valueAsNumber)
                                                            synths])) :class "ui-range"}]
                        partial]))
                   partial-amps)]
     [:p (tr :beating-analyzer.partials-note
             {:partials (str/join ", " partials)})]
     [:p [:b {:style {:color "var(--color-theme-control)"}}
           (tr :beating-analyzer.tip-label)]
         ": "
         (tr :beating-analyzer.tip-text)]]))

(rf/reg-event-fx
 ::toggle-beating-synth-controls
 (fn [{:keys [db]} [_ pair-id]]
   {:db (-> db
            (update ::beating-synth-controls-open? not)
            (assoc ::beating-synth-controls-pair-id pair-id))}))

(do
  (defn make-beating-synth-change
    [param-key synth-index value]
    (let [indexes (cond (nil? synth-index) #{0 1}
                        (#{0 1} synth-index) #{synth-index}
                        :else (throw (ex-info "Bad synth index" {:param-key param-key
                                                                 :synth-index synth-index
                                                                 :value value})))]

      (map (fn [i]
             (if-not (indexes i)
               {}
               {param-key value}))
           (range 2))))
  (make-beating-synth-change :pan nil 0.8))

(rf/reg-event-fx
 ::apply-beating-synth-change
 (fn [{:keys [db]} [_ pair-id param-key synth-index value]]
   (println value)
   (let [synth-pairs-params (::synth-pairs-params db {})
         pair-params (get synth-pairs-params pair-id [{} {}])
         param-update (make-beating-synth-change param-key synth-index value)
         updated-params (mapv merge pair-params param-update)
         synth-pair (-> db ::synths (get pair-id))]
     {:db (assoc-in db [::synth-pairs-params pair-id] updated-params)
      ::apply-beating-synth-param-change [synth-pair param-update]})))

(rf/reg-fx
 ::apply-beating-synth-param-change
 (fn [[synth-pair param-update]]
   (doseq [[synth param-update] (map vector synth-pair (map seq param-update))]
     (doseq [[param-key v] param-update]
       (case param-key
         :amp (bas/ramp-db synth (Tone/gainToDb v) 0.2)
         :pan (bas/set-pan synth v)
         :lfo-depth (bas/set-amp-lfo-depth synth v)
         (fn []))))))

(rf/reg-event-fx
  ;; We don't want immediately apply lfo changes, because they may be very abrupt
 ::apply-beating-synth-lfo
 (fn [{:keys [db]} [_ synth-index pair-id]]
   (let [synth (get-in db [::synths pair-id synth-index])
         {:keys [lfo-freq lfo-mult]} (get-in db [::synth-pairs-params pair-id synth-index])]
     (when (and synth lfo-freq)
       {::apply-beating-synth-lfo [synth (* lfo-freq (or lfo-mult 1))]}))))

(rf/reg-fx
 ::apply-beating-synth-lfo
 (fn [[synth lfo-freq]]
   (println synth lfo-freq)
   (bas/set-amp-lfo-freq synth lfo-freq)))

(rf/reg-sub
 ::synth-pairs-params
 (fn [db]
   (::synth-pairs-params db)))

(rf/reg-sub
 ::beating-synth-controls-open?
 (fn [db] (::beating-synth-controls-open? db)))

(rf/reg-sub
 ::beating-synth-controls-pair-id
 (fn [db] (::beating-synth-controls-pair-id db)))

(defn lfo-freq-select
  [synth-index pair-id update-fn]
  (let [beat-freqs @(rf/subscribe [::beat-freqs])
        {:keys [lfo-freq lfo-mult]
         :or {lfo-freq (-> beat-freqs first :beat-freq.hz)
              lfo-mult 1}} (get-in @(rf/subscribe [::synth-pairs-params])
                                   [pair-id synth-index])]
    [:div
     [:div [:label [:small {:style {:display "inline-block" :width 40}} "LFO"]
            [:select {:value lfo-freq
                      :on-change (fn [ev]
                                   (update-fn
                                    :lfo-freq
                                    synth-index
                                    (-> ev .-target .-value js/Number))) :class "ui-select w-auto"}
             (map (fn [bf]
                    (let [hz (:beat-freq.hz bf)]
                      [:option {:key hz :value hz}
                       (pretty-float hz) "hz"]))
                  beat-freqs)]
            [:span
             [:button
              {:on-click (fn [] (update-fn :lfo-mult synth-index 1)) :class "ui-button"}
              "1"]
             [:button
              {:on-click (fn [] (update-fn :lfo-mult synth-index (* lfo-mult 2))) :class "ui-button"}
              "*2"]
             [:button
              {:on-click (fn [] (update-fn :lfo-mult synth-index (* lfo-mult 0.5))) :class "ui-button"}
              "/2"]]
            [:div
             [:button
              {:on-click (fn [] (rf/dispatch [::apply-beating-synth-lfo
                                              synth-index
                                              pair-id])) :class "ui-button"}
              (tr :beating-analyzer.synth.apply-lfo
                  {:freq (pretty-float 8 (* lfo-mult lfo-freq))})]]]]]))

(defn beating-synth-controls-modal
  []

  (let [open? @(rf/subscribe [::beating-synth-controls-open?])
        pair-id @(rf/subscribe [::beating-synth-controls-pair-id])
        beat-data-by-id @(rf/subscribe [::beat-data-by-id])
        synths @(rf/subscribe [::synths])
        {:as pair-data
         hz :beat-freq.hz
         beat-factors :beat-freq.factors
         :keys [degree-1
                degree-2
                ratio-1
                ratio-1-partial
                ratio-2
                ratio-2-partial
                root-hz]} (beat-data-by-id pair-id)
        playing? (get synths pair-id)
        update-fn (fn [param-key synth-index value]
                    (rf/dispatch [::apply-beating-synth-change pair-id param-key synth-index value]))
        slider (fn [{:keys [label param-key value
                            synth-index min max step]
                     :or {min 0 max 1 step 0.01}}]
                 (let [list (str label synth-index)
                       list-intervals (/ (- max min) 10)]
                   [:label
                    [:small {:style {:display "inline-block" :width 80}} label]
                    [:input {:style {:width 260}
                             :type "range"
                             :list list
                             :min min
                             :max max
                             :value value
                             :step step
                             :on-change (fn [ev]
                                          (update-fn
                                           param-key
                                           synth-index
                                           (-> ev .-target .-valueAsNumber))) :class "ui-range"}]
                    [:datalist {:id list}
                     (map (fn [i] [:option {:key i :value i}])
                          (range 0 (* 10 list-intervals) list-intervals))]]))
        synth-pairs-params (get-in @(rf/subscribe [::synth-pairs-params])
                                   [pair-id])
        synth-config (fn [{:keys [root-hz degree-x ratio-x-partial ratio-x synth-index params]}]
                       (let [{:keys [amp pan lfo-depth]} params]
                         [:div {:style {:display "flex" :flex-direction "column"}}
                          [:div
                           [:div (tr :beating-analyzer.synth.degree-ratio
                                     {:degree degree-x
                                      :ratio (eu/make-readable ratio-x)})]
                           [:div
                            (tr :beating-analyzer.synth.partial-freq
                                {:partial (eu/make-readable ratio-x-partial)
                                 :freq (pretty-float (* root-hz
                                                        (eu/->native ratio-x)
                                                        (eu/->native ratio-x-partial)))})]]

                          (slider {:label (tr :beating-analyzer.synth.amp)
                                   :param-key :amp
                                   :min 0
                                   :max 0.125
                                   :step 0.001
                                   :value (or amp (Tone/dbToGain -24))
                                   :synth-index synth-index})
                          (slider {:label (tr :beating-analyzer.synth.pan)
                                   :param-key :pan
                                   :value (or pan 0.5)
                                   :synth-index synth-index})
                          (slider {:label (tr :beating-analyzer.synth.lfo-depth)
                                   :param-key :lfo-depth
                                   :value (or lfo-depth 0)
                                   :synth-index synth-index})
                          (lfo-freq-select synth-index pair-id update-fn)]))]
    (when pair-id
      (modal
       {:open? open?
        :close-fn (fn [] (rf/dispatch [::toggle-beating-synth-controls]))
        :max-width "600px"
        :children [:div
                   [:h3 {:style {:display "flex" :justify-content "center" :align-items "center"}}
                    (beat-factors-hiccup beat-factors) ": " (pretty-float hz) "hz"]
                   [:div {:style {:display "flex"
                                  :justify-content "space-between"
                                  :gap 16
                                  :margin-bottom 32}}

                    (synth-config {:root-hz root-hz
                                   :degree-x degree-1
                                   :ratio-x-partial ratio-1-partial
                                   :ratio-x ratio-1
                                   :synth-index 0
                                   :params (nth synth-pairs-params 0)})
                    (synth-config {:root-hz root-hz
                                   :degree-x degree-2
                                   :ratio-x-partial ratio-2-partial
                                   :ratio-x ratio-2
                                   :synth-index 1
                                   :params (nth synth-pairs-params 1)})]

                   [:div {:style {:display "flex" :justify-content "center" :gap 32}}
                    [:button {:on-click (fn [] (rf/dispatch [::toggle-harmonic-pair-synth pair-data])) :class "ui-button"}
                     (if playing? (tr :beating-analyzer.synth.stop) (tr :beating-analyzer.synth.start))]]]}))))

(defn- css-rgb
  [color]
  (str "rgb(" (str/join ", " color) ")"))

(defn main []
  (let [beat-data @(rf/subscribe [::beat-data])
        palette (themes/visualizer-colors
                 @(rf/subscribe [:theme/visualizer]))]
    [:div
     {:style {"--beating-pair-border" (css-rgb (:highlight-warm palette))
              "--beating-active-pair" (css-rgb (:highlight-cool palette))
              "--beating-playing" (css-rgb (:selected-ring palette))}}
     [site-icon/page-heading (tr :beating-analyzer.title)]
     (ratios-input)

     (when (seq beat-data)
       [:div {:style {:margin-bottom 16}}
        (beat-freqs-filter)
        (degrees-filter)
        (periods-filter)
        (synth-controls)
        [:div [:button {:on-click (fn [] (rf/dispatch [::stop-all-synths])) :class "ui-button"}  (tr :beating-analyzer.stop-all)]]
        #_(table)
        (table2)
        (beating-synth-controls-modal)])]))
