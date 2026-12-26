(ns wilson-tunings.mos-inputs
  (:require [erv.mos.core :as mos]
            [wilson-tunings.i18n :refer [tr]]))

(defn inputs
  [{:keys [period generator on-period-change on-generator-change
           period-read-only? period-help nil-on-empty-generator?]
    :or {period-read-only? false
         period-help (tr :mos-inputs.period-help)
         nil-on-empty-generator? false}}]
  [:div
   [:label [:span (tr :mos-inputs.period) [:small " " period-help]]
    [:input (cond-> {:class "wt__mos-form-input ui-input w-auto"
                     :placeholder "12"
                     :read-only period-read-only?
                     :value period}
              period-read-only?
              (assoc :style {:background "var(--color-surface-muted)" :cursor "default"})
              (not period-read-only?)
              (assoc :on-change (fn [event]
                                  (on-period-change
                                   (-> event .-target .-value js/Number)))))]]
   [:label [:span (tr :mos-inputs.generator)]
    [:input {:class "wt__mos-form-input ui-input w-auto"
             :placeholder "4"
             :value (or generator "")
             :on-change (fn [event]
                          (let [value (-> event .-target .-value)]
                            (on-generator-change
                             (if (and nil-on-empty-generator?
                                      (empty? value))
                               nil
                               (js/Number value)))))}]]])

(defn generate
  [period generator]
  (mos/make-mos (int period) (int generator)))
