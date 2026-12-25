(ns wilson-tunings.events
  (:require
   [re-frame.core :as rf]
   [wilson-tunings.beating-analyzer.core :as ba]
   [wilson-tunings.editor.tabs :as tabs]))

(rf/reg-event-fx
 :initialize
 (fn [{:keys [db]} _]
   (when-not (:initialized? db)
     {:db (-> (merge {:initialized? true}
                     ba/default-state)
              (assoc-in [:editor :session] tabs/initial-session)
              (assoc-in [:editor :tabs] tabs/initial-tabs)
              (assoc-in [:editor :active-tab-id]
                        tabs/initial-active-tab-id))})))
