(ns wilson-tunings.constant-structure-analyzer.core
  (:require
   [clojure.edn :as edn]
   [clojure.string :as str]
   [erv.utils.conversions :as convo]
   [erv.utils.exact :as eu]
   [erv.visualizers.pitch-wheel.v1.pitch-wheel :as pitch-wheel]
   [reagent.core :as r]
   [wilson-tunings.modal :refer [modal]]
   [wilson-tunings.runtime :as runtime]))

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

(def added-note-color [0 255 0])
(def pitch-wheel-id :constant-structure-analyzer)
(def pitch-wheel-host-id "cs-analyzer-canvas")
(def pitch-wheel-visualizer-id ::pitch-wheel)
(defonce pitch-wheel-state (atom nil))
(defonce pitch-wheel-scale-matched? (atom false))
(defonce period-string (r/atom "2/1"))

(defn parse-period
  []
  (eu/parse-ratio (str/trim @period-string)))

(defn pitch-wheel-scale-data
  [period]
  {:meta {:period period}
   :scale (mapv (fn [ratio]
                  {:ratio ratio
                   :bounded-ratio ratio
                   :bounding-period period})
                (parse-numbers @scale-ratios))})

(defn pitch-wheel-added-notes
  [period]
  (mapv (fn [ratio]
          {:ratio ratio
           :bounded-ratio ratio
           :bounding-period period
           :color added-note-color})
        (parse-numbers @added-notes)))

(defn draw-pitch-wheel!
  []
  (let [period (parse-period)]
    (reset! pitch-wheel-state
            (pitch-wheel/draw!
             {:id pitch-wheel-id
              :host pitch-wheel-host-id
              :scale-data (pitch-wheel-scale-data period)
              :added-notes (pitch-wheel-added-notes period)
              :analyze-cs? true}))))

(defn active-scale-matches-pitch-wheel?
  []
  (when-let [scale-data (runtime/active-scale-data)]
    (when-let [state @pitch-wheel-state]
      (let [wheel-state @state
            note-ratios (set (map :bounded-ratio
                                  (:scale+added-notes wheel-state)))
            player-ratios (set (map :bounded-ratio
                                    (:scale scale-data)))]
        (and (seq note-ratios)
             (seq player-ratios)
             (= (:period wheel-state)
                (get-in scale-data [:meta :period]))
             (= note-ratios player-ratios))))))

(defn update-pitch-wheel-scale-match!
  []
  (reset! pitch-wheel-scale-matched?
          (boolean (active-scale-matches-pitch-wheel?))))

(defn pitch-wheel-notes-added!
  [notes]
  (when (and @pitch-wheel-scale-matched? @pitch-wheel-state)
    (let [state @pitch-wheel-state]
      (doseq [{:keys [note ratio]} notes]
        (pitch-wheel/add-played-ratio state
                                     {:ratio ratio
                                      :group-id note})))))

(defn pitch-wheel-notes-removed!
  [notes]
  (when (and @pitch-wheel-scale-matched? @pitch-wheel-state)
    (let [state @pitch-wheel-state]
      (doseq [{:keys [note ratio]} notes]
        (pitch-wheel/remove-played-ratio state
                                        {:ratio ratio
                                         :group-id note})))))

(defn pitch-wheel-notes-cleared!
  []
  (when-let [state @pitch-wheel-state]
    (pitch-wheel/remove-all-played-ratios state)))

(defn refresh-pitch-wheel-highlights!
  []
  (update-pitch-wheel-scale-match!)
  (when-let [state @pitch-wheel-state]
    (pitch-wheel/remove-all-played-ratios state)
    (when @pitch-wheel-scale-matched?
      (pitch-wheel-notes-added! (vals @runtime/active-notes)))))

(defn current-player-scale-data
  []
  (when-let [wheel-state @pitch-wheel-state]
    (let [state @wheel-state
          notes (:scale+added-notes state)]
      (when (seq notes)
        {:meta {:period (:period state)}
         :scale (mapv (fn [note]
                        (select-keys note [:ratio
                                           :bounded-ratio
                                           :bounding-period]))
                      notes)}))))

(defn load-scale-to-midi!
  []
  (when-let [scale-data (current-player-scale-data)]
    (runtime/set-scale!
     {:context [scale-data]
      :active-scale 0})))

(defn regenerate-sketch
  []
  (when @pitch-wheel-state
    (draw-pitch-wheel!)
    (refresh-pitch-wheel-highlights!)))

(def pitch-wheel-adapter
  {:id pitch-wheel-visualizer-id
   :on-scale-change (fn [_]
                      (update-pitch-wheel-scale-match!))
   :on-notes-added pitch-wheel-notes-added!
   :on-notes-removed pitch-wheel-notes-removed!
   :on-notes-cleared pitch-wheel-notes-cleared!})

(def canvas
  (r/create-class
   {:component-did-mount
    (fn []
      (draw-pitch-wheel!)
      (update-pitch-wheel-scale-match!)
      (runtime/register-visualizer! pitch-wheel-adapter))
    :component-will-unmount
    (fn []
      (runtime/unregister-visualizer! pitch-wheel-visualizer-id)
      (when-let [state @pitch-wheel-state]
        (pitch-wheel/remove-all-played-ratios state))
      (pitch-wheel/close-pitch-wheel! pitch-wheel-id)
      (reset! pitch-wheel-state nil)
      (reset! pitch-wheel-scale-matched? false))
    :reagent-render
    (fn []
      [:div {:id pitch-wheel-host-id}])}))

(defonce show-instructions? (r/atom false))
(def instructions
  [:div [:p "This tools allows you to visualize if a scale is a constant structure or not and figure out which notes to add to convert your scale into one. When a scale is not a constant structure red arcs will appear in the scale circle. Usually you will want to add notes to bissect some of these arcs. Added notes will appear as green radius lines. When all arcs disappear then you have a constant structure."]
   [:p "Notes should be specified as ratios (i.e. 3/2)."]
   [:p "The period defaults to 2/1 and can be changed to any ratio."]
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
     [:label "Period"]
     [:div
      [:input {:type "text"
               :value @period-string
               :on-change (fn [ev]
                            (reset! period-string (-> ev .-target .-value)))}]]
     [:label "Scale Ratios"]
     [:div
      [:textarea {:style {:width 200}
                  :rows 24
                  :value @scale-ratios
                  :on-change (fn [ev]
                               (reset! scale-ratios (-> ev .-target .-value)))}]]
     [:button {:on-click regenerate-sketch} "Regenerate Graph"]
     [:button {:type "button"
               :on-click load-scale-to-midi!}
      "Load scale to MIDI"]]
    [:div
     [:label "Added Notes"]
     [:div
      [:textarea {:style {:width 400}
                  :rows 12
                  :value @added-notes
                  :on-change (fn [ev]
                               (reset! added-notes (-> ev .-target .-value)))}]]]
    [canvas]]])
