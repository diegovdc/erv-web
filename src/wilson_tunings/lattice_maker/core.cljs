(ns wilson-tunings.lattice-maker.core
  (:require
   [erv.utils.exact :as exact.utils]
   [erv.visualizers.lattice.v1.lattice :as lattice]
   [reagent.core :as r]
   [wilson-tunings.modal :as modal]
   [wilson-tunings.utils :refer [set-body-scrolling!]]))

(defonce scale-string (r/atom "45/44
35/33
12/11
9/8
7/6
105/88
5/4
14/11
4/3
15/11
140/99
35/24
3/2
14/9
35/22
5/3
56/33
7/4
20/11
15/8
21/11
2/1"))

(defonce lattice-state (atom nil))

(defonce lattice-ratios
  (atom (vec (exact.utils/parse-ratios @scale-string))))

(defonce text-type (r/atom :ratios))

(defn set-text-type!
  [text-type*]
  (reset! text-type text-type*)
  (when-let [state @lattice-state]
    (swap! state assoc :text-type text-type*)
    (lattice/update-ratios! state
                            (mapv :ratio (:data @state)))))

(defn lattice-view []
  (r/create-class
   {:component-did-mount
    (fn []
      (let [width (- js/window.innerWidth 16)
            height js/window.innerHeight
            state (lattice/draw-lattice
                   {:id :lattice-maker
                    :host "lattice-canvas"
                    :ratios @lattice-ratios
                    :period 2
                    :width width
                    :height height
                    :text-type @text-type
                    :frame-rate 24})]
        (reset! lattice-state state)))
    :reagent-render
    (fn []
      [:div {:id "lattice-canvas"}])}))

(defonce scale-modal-open? (r/atom false))

(defn update-lattice!
  []
  (let [ratios (vec (exact.utils/parse-ratios @scale-string))]
    (when-let [state @lattice-state]
      (lattice/update-ratios! state ratios))
    (reset! lattice-ratios ratios)))

(defn main
  []
  [:div
   [:h1 "Lattice Maker"]
   [:button {:on-click (fn [] (reset! scale-modal-open? true))} "Edit Scale"]
   [:span {:style {:margin-left 16
                   :margin-right 16}}
    "Labels  "
    [:label [:input {:type "radio"
                     :name "text"
                     :checked (= :ratios @text-type)
                     :on-change (fn [_] (set-text-type! :ratios))}] "Ratios"]
    [:label [:input {:type "radio"
                     :name "text"
                     :checked (= :factors @text-type)
                     :on-change (fn [_] (set-text-type! :factors))}] "Factors"]]
   (modal/modal {:open? @scale-modal-open?
                 :close-fn (fn [] (reset! scale-modal-open? false))
                 :children [:div
                            [:div [:label "Scale"]]
                            [:textarea {:rows 30
                                        :value @scale-string
                                        :on-change (fn [ev]
                                                     (reset! scale-string
                                                             (-> ev .-target .-value)))}]
                            [:button {:on-click (fn []
                                                  (try
                                                    (update-lattice!)
                                                    (reset! scale-modal-open? false)
                                                    (set-body-scrolling! true)
                                                    (catch :default e
                                                      (js/alert "There was an error generating the lattice")
                                                      (js/console.error e))))}
                             "Create Lattice"]]})
   [:div {:display "flex"}]
   [lattice-view]])
