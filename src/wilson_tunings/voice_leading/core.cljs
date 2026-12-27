(ns wilson-tunings.voice-leading.core
  (:require
   [clojure.string :as str]
   [erv.edo.voice-leading :refer [find-closest-chord]]
   [reagent.core :as r]
   [taoensso.timbre :as timbre]
   [wilson-tunings.i18n :refer [tr]]
   [wilson-tunings.site-icon :as site-icon]
   [wilson-tunings.utils :refer [parse-integers]]))

(def ^:private local-state ;; just being quick and dirty
  (r/atom {:scale-size 12
           :chord [0 4 7]
           :target-chord [0 3 7]}))

(comment
  (->> @local-state))

(defn form
  []
  [:div
   [:div
    [:label (tr :voice-leading.scale-size)
     [:input {:type "number"
              :defaultValue 12
              :on-change #(swap! local-state assoc :scale-size (-> % .-target .-value js/Number)) :class "ui-input w-auto"}]]]
   [:div [:label (tr :voice-leading.initial-chord)
          [:input {:type "text"
                   :defaultValue "0 4 7"
                   :on-change #(swap! local-state assoc :chord (-> % .-target .-value parse-integers)) :class "ui-input w-auto"}]]]
   [:div
    {:style {:margin-bottom 16}}
    [:label (tr :voice-leading.target-chord)

     [:input {:type "text"
              :defaultValue "0 3 7"
              :on-change #(swap! local-state assoc :target-chord (-> % .-target .-value parse-integers)) :class "ui-input w-auto"}]]
    [:small {:style {:margin-left  8}} (tr :voice-leading.target-same-notes)]
    [:small {:style {:margin-left  8}} (tr :voice-leading.target-empty-help)]]
   [:button {:on-click (fn []
                         (let [{:keys [scale-size chord target-chord]} @local-state
                               voice-leading-data (->> (find-closest-chord scale-size
                                                                           chord
                                                                           (timbre/spy :info  (if (seq target-chord)
                                                                                                target-chord
                                                                                                chord)))
                                                       (take 15))]
                           (println "local-state" scale-size chord target-chord)
                           #_(println "voice-leading-data" voice-leading-data)
                           (swap! local-state assoc :voice-leading-data voice-leading-data))) :class "ui-button"}
    (tr :voice-leading.calculate)]])

(def ^:private tdhead-style {:style {:text-align "center"}})
(def ^:private td-style {:style {:text-align "center"}})

(defn format-chord [chord]
  (str "[" (str/join ", " chord) "]"))

(def voice-leading-table
  (memoize
   (fn [voice-leading-data]
     (when (seq voice-leading-data)
       [:table
        [:thead
         [:tr
          [:td (tr :voice-leading.initial-chord)]
          [:td (tr :voice-leading.target-chord)]
          [:td (tr :voice-leading.balance)]
          [:td (tr :voice-leading.voice-movement)]
          [:td (tr :voice-leading.initial-intervals)]
          [:td (tr :voice-leading.target-intervals)]]]
        (let [initial-chord* (:chord @local-state)]
          (->> voice-leading-data
               (remove (fn [{:keys [target-chord]}]
                         (= (seq target-chord) (seq initial-chord*))))
               (map (fn [{:keys [initial-chord
                                 target-chord
                                 total-movement
                                 voice-movement
                                 initial-intervals
                                 target-intervals]}]
                      [:tbody {:key (concat initial-chord target-chord)}
                       [:tr {:style {:border-bottom "1px solid var(--color-line)"}}
                        [:td td-style (format-chord initial-chord)]
                        [:td td-style (format-chord target-chord)]
                        [:td td-style (str total-movement)]
                        [:td td-style (format-chord voice-movement)]
                        [:td td-style (format-chord initial-intervals)]
                        [:td td-style (format-chord target-intervals)]]]))))]))))

(defn xenpaper-sentence
  []
  (let [[before after] (str/split (tr :voice-leading.xenpaper) #"\{xenpaper\}" 2)]
    [:p
     (or before "")
     [:a {:class "ui-link" :href "https://luphoria.com/xenpaper/"} "Xenpaper"]
     (or after "")]))

(defn main []
  [:div
   [site-icon/page-heading (tr :voice-leading.title)]
   [:p (tr :voice-leading.attribution)]
   [:p [:small (tr :voice-leading.subtitle)]]
   [:div {:style {:margin-bottom 40}}
    [:div {:style {:margin-bottom 20}} (form)]

    (voice-leading-table (:voice-leading-data @local-state))]
   [:div
    [:h2 (tr :voice-leading.instructions-heading)]
    [:p (tr :voice-leading.instructions.p1)]
    [:p (tr :voice-leading.instructions.p2)]
    [:p (tr :voice-leading.instructions.p3)]
    [xenpaper-sentence]]

   [:div
    [:h2 (tr :voice-leading.theory-heading)]
    [:p (tr :voice-leading.theory.p1)]
    [:p (tr :voice-leading.theory.p2)]
    [:p (tr :voice-leading.theory.p3)]]])
