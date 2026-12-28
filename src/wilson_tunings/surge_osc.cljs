(ns wilson-tunings.surge-osc
  "Hidden setup page for the local Surge XT OSC bridge."
  (:require
   [wilson-tunings.i18n :refer [tr]]
   [wilson-tunings.surge-bridge :as surge-bridge]
   [wilson-tunings.site-icon :as site-icon]))

(defn- field
  [label testid value on-change type]
  [:label {:class "ui-field"}
   [:span {:class "ui-label"} label]
   [:input {:class "ui-input"
            :type type
            :value value
            :data-testid testid
            :autocomplete "off"
            :spellcheck false
            :on-change (fn [event]
                         (on-change (.. event -target -value)))}]])

(defn main
  []
  (let [{:keys [bridge-url surge-host surge-port]} @surge-bridge/settings]
    [:div {:class "ui-page"
           :data-testid "surge-osc-page"}
     [:div {:class "mx-auto max-w-2xl"}
      [site-icon/page-heading (tr :surge-osc.title)
       {:title-class "ui-title"}]
      [:p {:class "ui-lead"} (tr :surge-osc.description)]
      [:div {:class "ui-panel mt-4"}
       [field (tr :surge-osc.bridge-url)
        "surge-osc-bridge-url" bridge-url
        #(surge-bridge/set-setting! :bridge-url %) "text"]
       [field (tr :surge-osc.surge-host)
        "surge-osc-surge-host" surge-host
        #(surge-bridge/set-setting! :surge-host %) "text"]
       [field (tr :surge-osc.surge-port)
        "surge-osc-surge-port" surge-port
        #(surge-bridge/set-setting! :surge-port %) "number"]
       [:button {:type "button"
                 :on-click surge-bridge/reset-settings!
                 :class "ui-button mt-2"}
        (tr :surge-osc.reset)]]
      [:p {:class "ui-meta mt-3"} (tr :surge-osc.help)]]]))
