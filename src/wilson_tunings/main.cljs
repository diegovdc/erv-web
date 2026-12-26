(ns wilson-tunings.main
  (:require
   [re-frame.core :as rf]
   [reagent.dom :as dom]
   [taoensso.timbre :as timbre]
   [wilson-tunings.i18n :as i18n]
   [wilson-tunings.player :as player]
   [wilson-tunings.router.routes :as routes]
   [wilson-tunings.router.setup :as router.setup]
   [wilson-tunings.registrations]
   [wilson-tunings.themes :as themes]))

(timbre/set-level! :info)

(defn root-component []
  (let [current-route @(rf/subscribe [:current-route])
        ui-theme @(rf/subscribe [:theme/ui])
        visualizer-theme @(rf/subscribe [:theme/visualizer])
        design-system? (boolean
                        (when current-route
                          (-> current-route :data :design-system?)))]
    [:div {:class (cond-> [(themes/theme-scope ui-theme)]
                    (not design-system?) (conj "ui-theme"))
           :data-ui-theme (name (or ui-theme :spectrum))
           :data-visualizer-theme (name (or visualizer-theme :spectrum))}
     (when current-route
       [(-> current-route :data :view)])
     [player/settings-button]
     [player/settings-modal]]))

(defn ^:dev/after-load start
  ([] (start "wilson-tunings-calculator"))
  ([element-id]
   (rf/clear-subscription-cache!)
   (let [root-el (.getElementById js/document element-id)
     _router (router.setup/init! routes/routes)]
     (player/install-runtime-hooks!)
     #_(dom/unmount-component-at-node root-el)
     (dom/render [root-component] root-el))))

(defn stop []
  (println "Restarting"))

(defn ^:export init [opts]
  (i18n/init!)
  (rf/dispatch [:initialize])
  (let [element-id
        (-> opts js->clj
            (get "elementId" "wilson-tunings-calculator"))]
    (start element-id)))
