(ns wilson-tunings.events
  (:require
   [re-frame.core :as rf]
   [wilson-tunings.beating-analyzer.core :as ba]
   [wilson-tunings.editor.model :as model]))

(rf/reg-event-fx
 :initialize
 (fn [{:keys [db]} _]
   (when-not (:initialized? db)
     {:db (-> (merge {:initialized? true}
                     ba/default-state)
              (assoc-in [:editor :session] model/initial-session-state)
              (assoc-in [:editor :document] model/initial-tab-state))})))
