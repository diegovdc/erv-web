(ns wilson-tunings.cps-inputs
  (:require
   [clojure.string :as str]
   [erv.cps.core :as cps]
   [wilson-tunings.i18n :refer [tr]]))

(defn parse-factors
  [factors]
  (->> (str/split (or factors "") #",")
       (map (comp js/Number str/trim))
       (remove #(or (js/Number.isNaN %) (zero? %)))
       sort))

(defn- dedupe-scale*
  [scale]
  (->> scale
       (group-by :bounded-ratio)
       (map (fn [[_ notes]]
              (let [sets (map :set notes)
                    archi-sets (map :archi-set notes)]
                (-> notes first
                    (assoc :sets (set sets)
                           :archi-sets (set archi-sets))))))
       (sort-by :bounded-ratio)
       (into [])))

(defn- dedupe-scale
  [cps]
  (let [scale (:scale cps)
        updated-scale (dedupe-scale* scale)
        deduped? (< (count updated-scale) (count scale))]
    (cond-> (-> cps
                (assoc :scale updated-scale)
                (update :meta dissoc :cps/deduped?))
      deduped? (assoc-in [:meta :cps/deduped?] true))))

(defn valid-inputs?
  [set-size factors period]
  (let [size (js/parseInt (str set-size) 10)]
    (and (seq (parse-factors factors))
         (not (js/Number.isNaN size))
         (pos? size)
         (number? period)
         (js/Number.isFinite period)
         (> period 1))))

(defn generate
  [set-size factors period]
  (let [set-size* (js/parseInt (str set-size) 10)
        gens (parse-factors factors)]
    (dedupe-scale
     (cps/make set-size* gens
               :period period
               :norm-fac (->> gens
                              sort
                              reverse
                              (take set-size*)
                              (apply *))))))

(defn inputs
  [{:keys [factors set-size period
           on-factors-change on-set-size-change on-period-change]}]
  [:div
   [:label [:span (tr :cps-inputs.factors)
            [:small " " (tr :cps-inputs.factors-help)]]
    [:input {:style {:display "block"}
             :placeholder "1,3,5,7"
             :value factors
             :on-change (fn [event]
                          (on-factors-change
                           (-> event .-target .-value))) :class "ui-input w-auto"}]]
   [:label [:span (tr :cps-inputs.set-size)
            [:small " " (tr :cps-inputs.set-size-help)]]
    [:input {:style {:display "block"}
             :placeholder "2"
             :type "number"
             :value set-size
             :on-change (fn [event]
                          (on-set-size-change
                           (-> event .-target .-value))) :class "ui-input w-auto"}]]
   [:label [:span (tr :cps-inputs.period)
            [:small " " (tr :cps-inputs.period-help)]]
    [:input {:style {:display "block"}
             :placeholder "2"
             :type "number"
             :value period
             :min "1"
             :on-change (fn [event]
                          (on-period-change
                           (-> event .-target .-value js/Number))) :class "ui-input w-auto"}]]])
