(ns wilson-tunings.osc-bridge
  "Hidden setup page for the local OSC bridge."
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

(defn- recipient-row
  [index {:keys [host port]}]
  [:div {:key index
         :style {:display "flex"
                 :gap 8
                 :align-items "flex-end"
                 :flex-wrap "wrap"
                 :margin-bottom 8}}
   [:label {:class "ui-field"
            :style {:flex "1 1 150px"}}
    [:span {:class "ui-label"} (tr :osc-bridge.recipient-host)]
    [:input {:class "ui-input"
             :type "text"
             :value host
             :data-testid (str "osc-bridge-recipient-host-" index)
             :autocomplete "off"
             :spellcheck false
             :on-change (fn [event]
                          (surge-bridge/set-scale-recipient!
                           index :host (.. event -target -value)))}]]
   [:label {:class "ui-field"
            :style {:flex "0 1 100px"}}
    [:span {:class "ui-label"} (tr :osc-bridge.recipient-port)]
    [:input {:class "ui-input"
             :type "number"
             :value port
             :data-testid (str "osc-bridge-recipient-port-" index)
             :on-change (fn [event]
                          (surge-bridge/set-scale-recipient!
                           index :port (.. event -target -value)))}]]
   [:button {:type "button"
             :data-testid (str "osc-bridge-remove-recipient-" index)
             :on-click (fn [_] (surge-bridge/remove-scale-recipient! index))
             :class "ui-button"}
    (tr :osc-bridge.remove-recipient)]])

(defn main
  []
  (let [{:keys [bridge-url surge-host surge-port scale-recipients
                sending-enabled?]}
        @surge-bridge/settings
        {:keys [state message]} @surge-bridge/status]
    [:div {:class "ui-page"
           :data-testid "osc-bridge-page"}
     [:div {:class "mx-auto max-w-2xl"}
      [site-icon/page-heading (tr :osc-bridge.title)
       {:title-class "ui-title"}]
      [:p {:class "ui-lead"} (tr :osc-bridge.description)]
      [:div {:class "ui-panel mt-4"}
       [field (tr :osc-bridge.bridge-url)
        "osc-bridge-bridge-url" bridge-url
        #(surge-bridge/set-setting! :bridge-url %) "text"]
       [field (tr :osc-bridge.surge-host)
        "osc-bridge-surge-host" surge-host
        #(surge-bridge/set-setting! :surge-host %) "text"]
       [field (tr :osc-bridge.surge-port)
        "osc-bridge-surge-port" surge-port
        #(surge-bridge/set-setting! :surge-port %) "number"]]
      [:div {:class "ui-panel mt-4"}
       [:h2 {:class "ui-heading"}
        (tr :osc-bridge.sending-title)]
       [:p {:class "ui-meta mb-2"}
        (tr (if sending-enabled?
              :osc-bridge.sending-enabled
              :osc-bridge.sending-disabled))]
       [:button {:type "button"
                 :data-testid "osc-bridge-toggle-sending"
                 :on-click (fn [_]
                             (surge-bridge/set-sending-enabled!
                              (not sending-enabled?)))
                 :class "ui-button"}
        (tr (if sending-enabled?
              :osc-bridge.disable
              :osc-bridge.enable))]
       (when message
         [:p {:class "ui-meta mt-2"
              :style {:color (if (= state :error)
                               "var(--color-danger)"
                               nil)}}
          message])]
      [:div {:class "ui-panel mt-4"}
       [:h2 {:class "ui-heading"}
        (tr :osc-bridge.recipients-title)]
       [:p {:class "ui-meta mb-2"}
        (tr :osc-bridge.recipients-help)]
       (if (seq scale-recipients)
         (for [[index recipient] (map-indexed vector scale-recipients)]
           [recipient-row index recipient])
         [:p {:class "ui-meta"}
          (tr :osc-bridge.recipients-empty)])
       [:div {:class "mt-2"}
        [:button {:type "button"
                  :data-testid "osc-bridge-add-recipient"
                  :on-click surge-bridge/add-scale-recipient!
                  :class "ui-button"}
         (tr :osc-bridge.add-recipient)]]]
      [:div {:class "mt-3"}
       [:button {:type "button"
                 :on-click surge-bridge/reset-settings!
                 :class "ui-button"}
        (tr :osc-bridge.reset)]]
      [:p {:class "ui-meta mt-3"} (tr :osc-bridge.help)]]]))
