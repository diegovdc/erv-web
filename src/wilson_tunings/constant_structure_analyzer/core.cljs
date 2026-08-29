(ns wilson-tunings.constant-structure-analyzer.core
  (:require
   [clojure.edn :as edn]
   [clojure.string :as str]
   [erv.constant-structures.graphics :as csg]
   [erv.utils.conversions :as convo]
   [erv.utils.exact :as eu]
   [reagent.core :as r]
   [quil.core :as q :include-macros true]
   [wilson-tunings.modal :refer [modal]]))

(defn parse-cents
  [cents-string]
  (convo/cents->ratio cents-string))

(defn parse-ratio [ratio-string]
  (-> ratio-string
      str/trim
      (str/split #"/")
      (->> (map edn/read-string)
           (apply /))))

(defn parse-number
  [num-string]
  (if (str/includes? num-string "/")
    (parse-ratio num-string)
    (parse-cents num-string)))

(defn remove-comments [strings]
  (js/console.log "rm" strings)
  (remove
   #(str/starts-with? % ";")
   strings))

(defn parse-numbers
  [ratios-string]
  (->> (str/split ratios-string #"\n")
       (map str/trim)
       remove-comments
       (remove empty?)
       (map eu/parse-ratio)))
(def scale-ratios (r/atom ";; 1.3.7.9.11.15 Eikosany
45/44
35/33
12/11
7/6
105/88
5/4
14/11
4/3
15/11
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
(def added-notes (r/atom ";; Wilson made a CS by adding two tones

9/8

;; remove the \";;\" from line below to see the CS, then press \"Regenerate Graph\"

;; 140/99"))

(defn regenerate-sketch*
  [scale-ratios added-notes]
  (csg/make-state (map (fn [n] {:bounded-ratio n
                                :bounding-period 2})
                       (parse-numbers scale-ratios))
                  (parse-numbers added-notes)))

(comment
  (def res *1)
  (parse-numbers @scale-ratios)
  (-> res keys)
  (-> @sketch-state
      :analysis
      :non-cs-intervals
      :intervals)

  (do
    (defn ratio->radians [x] (eu/make-readable x))
    (defn make-arcs [analysis]
      (->> analysis
           :non-cs-intervals
           :intervals
           (mapcat (fn [[_ {:keys [intervals]}]]
                     (println "ARCS" _ (count intervals))
                     (map
                      (fn [{:keys [steps interval]}]

                        {:start (ratio->radians (first interval))
                         :end (ratio->radians (second interval))
                         :steps steps})
                      intervals)))))
    (make-arcs (-> @sketch-state
                   :analysis)))

  #_(regenerate-sketch)
  (map (fn [n] {:bounded-ratio (eu/->exact n)})
       (parse-numbers @scale-ratios)))

(def sketch-state (atom (regenerate-sketch* @scale-ratios @added-notes)))

(defn regenerate-sketch
  []
  (reset! sketch-state
          (regenerate-sketch* @scale-ratios @added-notes)))

(defn canvas []
  (r/create-class
   {:component-did-mount (fn []
                           (q/defsketch cs-tool
                             :title "CS Tool"
                             :host "cs-analyzer-canvas"
                             :settings #(q/smooth 80)
                             :setup csg/setup
                             :draw (csg/draw sketch-state)
                             :size [csg/width csg/height]))
    :reagent-render
    (fn []
      [:div {:id "cs-analyzer-canvas"}])}))

(defonce show-instructions? (r/atom false))
(def instructions
  [:div [:p "This tools allows you to visualize if a scale is a constant structure or not and figure out which notes to add to convert your scale into one. When a scale is not a constant structure red arcs will appear in the scale circle. Usually you will want to add notes to bissect some of these arcs. Added notes will appear as green radius lines. When all arcs disappear then you have a constant structure."]
   [:p "Notes should be specified as ratios (i.e. 3/2)."]
   [:p "All notes should be written in a new line. And you can remove a note or add a comment by prefacing a line with a \";\" symbol."]])

(defn main
  []
  [:div
   [:h1 "Constant Structure Analyzer"]
   [:button {:on-click
             (fn [] (reset! show-instructions? true))}
    "Instructions"]
   (modal {:open? @show-instructions?
           :close-fn (fn [] (reset! show-instructions? false))
           :children instructions})
   [:div {:style {:display "flex"
                  :gap 20}}
    [:div
     [:label "Scale Ratios"]
     [:div
      [:textarea {:style {:width 200}
                  :rows 24
                  :value @scale-ratios
                  :on-change (fn [ev]
                               (reset! scale-ratios (-> ev .-target .-value)))}]]
     [:button {:on-click regenerate-sketch} "Regenerate Graph"]]
    [:div
     [:label "Added Notes"]
     [:div
      [:textarea {:style {:width 400}
                  :rows 12
                  :value @added-notes
                  :on-change (fn [ev]
                               (println ev)
                               (reset! added-notes (-> ev .-target .-value)))}]]]
    [canvas]]])
