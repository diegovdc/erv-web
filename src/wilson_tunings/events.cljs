(ns wilson-tunings.events
  (:require
   [re-frame.core :as rf]
   [wilson-tunings.beating-analyzer.core :as ba]
   [wilson-tunings.editor.tabs :as tabs]
   [wilson-tunings.editor.ui :as ui]
   [wilson-tunings.themes :as themes]))

(rf/reg-event-fx
 :initialize
 (fn [{:keys [db]} _]
   (when-not (:initialized? db)
     {:db (-> (merge {:initialized? true}
                     ba/default-state
                     {:theme/ui (themes/random-theme-id)
                      :theme/visualizer (themes/random-theme-id)})
              (assoc-in [:editor :session] tabs/initial-session)
              (assoc-in [:editor :tabs] tabs/initial-tabs)
              (assoc-in [:editor :active-tab-id]
                        tabs/initial-active-tab-id)
              (assoc-in [:editor :ui :tabs]
                        (ui/initial-tabs-ui tabs/initial-tabs)))})))
