(ns wilson-tunings.marwa
  (:require
   [clojure.string :as str]
   [erv.edo.core :as edo]
   [erv.marwa.v1 :as marwa]
   [erv.scale.core :as scale]
   [wilson-tunings.state :refer [state]]))

(defn parse-scale [input-value]
  (-> input-value
      (str/split ",")
      (->> (map (comp js/Number str/trim)))))

(defn set-marwa!
  [mos-pattern]
  (let [gen-seqs  (marwa/get-possible-generator-sequences mos-pattern)
        best-seq (->> gen-seqs
                      (filter :best-sequence?)
                      first)]
    (swap! state assoc
           :marwa/input-scale mos-pattern
           :marwa/possible-generator-sequences gen-seqs
           :marwa/selected-generator-sequence-data best-seq)))

(defn best-generator-sequences
  [input-scale]
  (->> (marwa/get-possible-generator-sequences input-scale)
       (filter :best-sequence?)))

(defn permutation-options
  "Options for the Marwa workflow, including the rotated original scale."
  [input-scale selected-data remove-unisons?]
  (when-let [sequence (:sequence selected-data)]
    (let [scale-size (apply + input-scale)
          [gen-interval closing-interval]
          (:sorted-generators-by-high-freq selected-data)
          base-perms (marwa/base-permutations (count sequence)
                                              gen-interval
                                              closing-interval)
          scale-rotation (marwa/intervals->scale scale-size sequence)
          rotated? (not= input-scale scale-rotation)
          perms* (marwa/all-permutations scale-size base-perms)
          perms (if remove-unisons?
                  (remove #(some zero? (:scale %)) perms*)
                  perms*)]
      {:scale-rotation scale-rotation
       :rotated? rotated?
       :permutations (vec perms)
       :options
       (into [{:scale scale-rotation
               :generator-seq sequence
               :original? true}]
             (map #(assoc % :original? false) perms))})))

(defn set-marwa-mos-pattern-str!
  [pattern-str]
  (swap! state assoc :marwa/mos-str pattern-str))

(def scale-input-id "marwa-input-scale")
(defn scale-input [state]
  [:div
   [:h2 "Input a MOS scale"]
   [:small "Note: if the scale is not a MOS, you may get unisons in your permutations (intervals of size 0)"]
   [:div
    [:label "Scale: "
     [:input {:id scale-input-id
              :value (:marwa/mos-str @state)
              :on-change (fn [ev] (set-marwa-mos-pattern-str! (-> ev .-target .-value)))
              :placeholder "scale i.e. 2,2,1,2,2,2,1" :class "ui-input w-auto"}]]
    [:button
     {:on-click
      (fn [_]
        (let [scale (->
                     (js/document.getElementById scale-input-id)
                     .-value
                     parse-scale)]
          (set-marwa! scale))) :class "ui-button"}
     "Calculate generators"]]])

(defn generator-sequences [state]
  (when-let [seqs (filter :best-sequence? (@state :marwa/possible-generator-sequences))]
    [:div
     [:h2 "Choose a generator sequence for the permutations"]
     [:table
      [:thead
       [:tr
        [:th
         [:div "Scale Generator"]
         [:small (count (@state :marwa/input-scale)) "-tone generator"]]
        [:th
         [:div "Generator List"]
         [:small "Counting all " (apply + (@state :marwa/input-scale))
          " tones of the scale"]]
        [:th]]]
      [:tbody
       (map
        (fn [{:keys [generator sequence best-sequence?] :as data}]
          [:tr
           {:key sequence
            :style {:font-weight
                    (if best-sequence? "bold" "normal")}}
           [:td generator]
           [:td (str sequence)]
           [:td [:button {:on-click
                          #(swap! state assoc
                                  :marwa/selected-generator-sequence-data
                                  data) :class "ui-button"}
                 "Permutate"]]])
        seqs)]]]))

(do
  (defn original-generator-sequence [generator-freqs]
    (->> generator-freqs (sort-by second >)
         (mapcat (fn [[gen freq]] (repeat freq gen)))))
  (original-generator-sequence {7 1, 6 5}))

(defn demo-button [scale]
  [:button
   {:on-click
    (fn [_]
      #_(scale/demo-scale*
         (:scale (edo/from-pattern scale)))) :class "ui-button"}
   "Demo"])

(defn permutations [state]
  (let [input-scale (@state :marwa/input-scale)
        remove-unisons? (@state :marwa/remove-unisons?)
        selected-data (@state :marwa/selected-generator-sequence-data {})
        sequence (:sequence selected-data)
        {:keys [permutations scale-rotation rotated?]}
        (permutation-options input-scale selected-data remove-unisons?)]
    (when sequence
      [:div
       [:h2 "Permutations" [:small " (" (count permutations) ")"]]
       [:div [:label "Remove unisons: "
              [:input {:type "checkbox"
                       :checked (@state :marwa/remove-unisons?)
                       :on-change #(swap! state assoc
                                          :marwa/remove-unisons?
                                          (-> % .-target .-checked)) :class "ui-check"}]]]
       (when rotated?
         [:div "Warning: The scale has been rotated to "
          (str scale-rotation)])
       [:table
        [:thead
         [:tr [:th "Scale"] [:th "Generator List"] [:th] [:th]]]
        [:tbody
         (concat
          [[:tr {:key "original"}
            [:td (str scale-rotation)]
            [:td (str sequence)]
            [:td #_(demo-button scale-rotation)]
            [:td (when rotated? "Original scale (rotated)")]]]
          (map (fn [{:keys [scale generator-seq]}]
                 [:tr {:key generator-seq}
                  [:td (str scale)]
                  [:td (str generator-seq)]
                  [:td #_(demo-button scale)]
                  [:td]])
               permutations))]]])))

(defn main []
  [:div
   [:h1 "Marwa permutations"]
   (scale-input state)
   (generator-sequences state)
   (permutations state)])

(comment
  (require '[wilson-tunings.state :refer [state]])
  (-> @wilson-tunings.state/state
      :marwa/input-scale
      marwa/get-possible-generator-sequences))
