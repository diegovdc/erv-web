(ns wilson-tunings.cps.core
  (:require
   ["tone/build/esm/index" :as Tone]
   [clojure.math.combinatorics :as combo]
   [clojure.set :as set]
   [clojure.string :as str]
   [erv.cps.core :as cps]
   [erv.scale.core :as scale]
   [erv.scale.scl :as scl]
   [erv.utils.conversions :as conv]
   [erv.utils.core :as utils]
   [reagent.core :as r]
   [time-time.dynacan.players.gen-poly :as gp]
   [wilson-tunings.cps.analysis :as cps-analysis]
   [wilson-tunings.cps.common :refer [scale-table]]
   [wilson-tunings.cps-inputs :as cps-inputs]
   [wilson-tunings.i18n :refer [tr]]
   [wilson-tunings.site-icon :as site-icon]
   [wilson-tunings.state :refer [state]]
   [wilson-tunings.utils :refer [y-space]]))

(defn parse-degrees [degrees]
  (-> degrees (str/split #",")
      (->> (map (comp js/Number str/trim))
           (remove #(or (= % nil?)
                        (js/Number.isNaN %))))))
(defn parse-durs [durs]
  (let [durs (-> durs (str/split #",")
                 (->> (map (comp js/Number str/trim))
                      (remove #(or (= % nil?)
                                   (= % 0)
                                   (js/Number.isNaN %)))))]
    (or (seq durs) [1])))

(defn make-tidal-scale [scale-data]
  (let [scale (scale-data :scale)
        freqs (map (comp conv/ratio->cents :bounded-ratio) scale)]
    (str "[" (->> (map #(utils/round2 2 (- % (first freqs))) freqs)
                  (str/join ","))
         "]")))

(defn make-scala-file [scale-data] (scl/make-scl-file scale-data))

(defonce player (r/atom {:mode :seq :durs "1, 0.5" :degrees "0, 1, 2"}))

(defn set-degrees! [degrees] (swap! player assoc :degrees (str/join ", " (sort degrees))))
(do
  (defn factors-btns [{:keys [scale meta]}]
    (let [size (meta :cps/size)
          factors (meta :cps/factors)
          scale* (->> scale (map-indexed (fn [i deg] (assoc deg :degree i))))]
      (->> (range size)
           (mapcat #(combo/combinations factors %))
           (filter seq)
           (map (fn [factors*]
                  [factors*
                   (->> scale*
                        (filter (fn [deg]
                                  (empty? (set/difference (set factors*) (:set deg)))))
                        (map :degree))]))

           (map (fn [[factors degrees]]
                  [:button
                   {:key factors
                    :on-click #(set-degrees! degrees) :class "ui-button"}
                   (str "{" (str/join ", " factors) "}")]))
           ((fn [btns] (conj btns [:button {:key "all"
                                            :on-click #(set-degrees! (range 0 (count scale))) :class "ui-button"}
                                   (tr :cps.all-factors)]))))))
  (factors-btns (cps/make 3 [1 3 4 5 6 7])))

(defn get-rand-degree [scale selected-degrees current-deg shared-factors]
  (let [current (utils/wrap-at current-deg scale)
        options (->> selected-degrees
                     (remove #(= % current-deg))
                     (map #(assoc (utils/wrap-at % scale) :degree %))
                     (filter #(<= shared-factors
                                  (count (set/intersection (:set %)
                                                           (:set current))))))]
    (or (:degree (rand-nth options))
        current-deg)))

(comment
  (let [scale (->> @state :cps/cps-scale :scale)
        degrees (->> @player :degrees parse-degrees)
        current-deg (->> @player :current-degree)
        shared-factors 2]
    (get-rand-degree scale degrees current-deg shared-factors)))

(def synth (.toDestination (Tone/Synth.)))

(defn start-playing []
  (let [scale (-> @state :cps/cps-scale :scale)
        degrees (parse-degrees (@player :degrees))
        durs (parse-durs (@player :durs))
        fundamental (@player :fundamental 200)
        tempo (int (@player :tempo 90))
        min-shared-factors (@player :min-shared-factors 0)]
    (if (and scale (seq degrees))
      (do (Tone/start)
          (gp/ref-rain
           :id ::cps-demo
           :tempo tempo
           :durs durs
           :on-event (fn [ev]
                       (let [index (-> ev :data :index)
                             current-deg (@player :current-degree (rand-nth degrees))
                                        ; deg (utils/wrap-at index degrees)
                             deg (if (= (@player :mode) :rand)
                                   (get-rand-degree scale
                                                    degrees
                                                    current-deg
                                                    min-shared-factors)
                                   (utils/wrap-at index degrees))
                             durs (-> ev :data :durs)
                             dur (utils/wrap-at index durs)
                             freq (scale/deg->freq scale fundamental deg)]
                         (swap! player assoc
                                :current-degree deg
                                :current-note (utils/wrap-at deg
                                                             scale))
                         (.triggerAttackRelease synth
                                                freq
                                                dur
                                                js/undefined
                                                0.3))))
          (swap! player assoc :playing? true))
      (js/console.error "No scale")))

  (js/console.debug "start-playing"))

(comment
  (start-playing))
(defn demo [state]
  (let [scale-data (:cps/cps-scale @state)
        scale (:scale scale-data)
        size (-> scale-data :meta :cps/size)]
    [:div
     [:h2 (tr :cps.try-title)]
     [:div [:label (str (tr :cps.degrees) ": ")
            [:input
             {:on-change #(swap! player assoc :degrees (-> % .-target .-value))
              :value (@player :degrees) :class "ui-input w-auto"}]]]
     [:div [:div (tr :cps.set-factor-chord)
            [:small (str " " (tr :cps.set-factor-chord-help) " ")]
            ":"]
      (factors-btns scale-data)]
     [:div [:label (str (tr :cps.base-frequency) ":  ")
            [:input
             {:type "number"
              :min "20"
              :on-change #(swap! player assoc :fundamental
                                 (-> % .-target .-value js/Number))
              :value (@player :fundamental "200") :class "ui-input w-auto"}]
            [:small (str " " (tr :cps.frequency-help))]]]
     [:div [:label (str (tr :cps.tempo) ": ")
            [:input
             {:type "number"
              :min "33"
              :on-change #(swap! player assoc :tempo
                                 (-> % .-target .-value js/Number))
              :value (@player :tempo "90") :class "ui-input w-auto"}]]]
     [:div [:label (str (tr :cps.durs) ": ")
            [:input
             {:on-change #(swap! player assoc :durs (-> % .-target .-value))
              :value (@player :durs) :class "ui-input w-auto"}]
            [:small (str " " (tr :cps.durs-help))]]]
     [:div (str (tr :cps.arpeggiation-mode) ": ")
      [:label {:style {:margin-left 10 :margin-right 20}}
       (tr :cps.sequential)
       [:input {:type "radio" :name "mode" :value :seq
                :checked (= :seq (@player :mode))
                :on-change #(swap! player assoc :mode :seq) :class "ui-check"}]]
      [:label (tr :cps.random)
       [:input {:type "radio" :name "mode" :value :rand
                :checked (= :rand (@player :mode))
                :on-change #(swap! player assoc :mode :rand) :class "ui-check"}]]]
     (when (= :rand (@player :mode))
       [:div
        [:label (str (tr :cps.max-different-factors) ": ")
         [:select {:value (- size (@player :min-shared-factors))
                   :on-change
                   (fn [ev] (-> ev .-target .-value int
                                (->> (- size)
                                     (swap! player assoc :min-shared-factors)))) :class "ui-select w-auto"}
          (map (fn [val] [:option {:key val :value val} val])
               (range 1 (inc size)))]]])
     [:button {:style {:background-color "var(--color-theme-cta)" :color "var(--color-ink-inverse)"}
               :on-click start-playing :class "ui-button"}
      (if (@player :playing?) (tr :cps.update) (tr :cps.start-playing))]
     (when (@player :playing?)
       [:button
        {:style {:background-color "var(--color-danger)" :color "var(--color-ink-inverse)"}
         :on-click #(do (gp/stop) (swap! player assoc :playing? false)) :class "ui-button"}
        (tr :cps.stop)])
     (when (@player :playing?)
       [:div (tr :cps.current-note
                 {:notes (str "{" (str/join ", " (-> @player :current-note :set)) "}")
                  :degree (@player :current-degree)})])]))
(comment
  (-> @player))
(defn show-scale-data [state]
  [:div
   (let [scale-data (:cps/cps-scale @state)]
     (if scale-data
       (let [{:keys [content filename]} (make-scala-file scale-data)]
         [:div
          [:div {:style {:display "flex" :gap 20}}
           [:div [:h2 (tr :cps.scale-heading)] (scale-table scale-data)]
           (demo state)]
          [:div [:h3 (tr :cps.tuning-heading)]
           [:pre {:style {:background-color "var(--color-surface-muted)"}}
            (make-tidal-scale scale-data)]]
          [:div
           [:h3 (tr :cps.scala-file)]
           [:a {:class "ui-link"
                :href (str "data:text/plain;charset=utf-8," (js/encodeURIComponent content))
                :download filename} (tr :cps.download {:filename filename})]
           [:pre {:style {:background-color "var(--color-surface-muted)"}} content]]])
       [:small (tr :cps.incomplete)]))])

(defn main []
  [:div
   [site-icon/page-heading (tr :cps.title)]
   [:p (str (tr :cps.intro) " ")
    [:a {:class "ui-link" :href "http://anaphoria.com/wilsoncps.html"} "http://anaphoria.com/wilsoncps.html"]]
   [:small (tr :cps.wip)]
   [:form
    [:h2 (tr :cps.input-heading)]
    [cps-inputs/inputs
     {:factors (@state :factors)
      :set-size (@state :set-size)
      :period (@state :period)
      :on-factors-change #(swap! state assoc :factors %)
      :on-set-size-change #(swap! state assoc :set-size %)
      :on-period-change #(swap! state assoc :period %)}]
    [:button
     {:on-click #(let [{:keys [factors set-size period]} @state]
                   (js/console.log @state)
                   (.preventDefault %)
                   (when (cps-inputs/valid-inputs? set-size
                                                   factors
                                                   period)
                     (let [scale-data (cps-inputs/generate set-size
                                                           factors
                                                           period)]
                       (swap! state assoc :cps/cps-scale scale-data)
                       (swap! player assoc :min-shared-factors 0)))) :class "ui-button"}
     (tr :cps.generate)]]
   (show-scale-data state)
   (y-space)
   (cps-analysis/main state)])
