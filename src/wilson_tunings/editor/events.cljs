(ns wilson-tunings.editor.events
  (:require
   [re-frame.core :as rf]
   [wilson-tunings.editor.model :as model]))

(rf/reg-event-db
 :editor/open-share-dialog
 (fn [db _]
   (-> db
       (assoc-in [:editor :ui :share-dialog-open?] true)
       (assoc-in [:editor :ui :share-requests] {}))))

(rf/reg-event-db
 :editor/close-share-dialog
 (fn [db _]
   (-> db
       (assoc-in [:editor :ui :share-dialog-open?] false)
       (assoc-in [:editor :ui :share-requests] {}))))

(rf/reg-event-db
 :editor/share-request-started
 (fn [db [_ kind token]]
   (update-in db
              [:editor :ui :share-requests]
              model/share-request-started
              kind
              token)))

(rf/reg-event-db
 :editor/share-request-succeeded
 (fn [db [_ kind token url]]
   (update-in db
              [:editor :ui :share-requests]
              model/share-request-succeeded
              kind
              token
              url)))

(rf/reg-event-db
 :editor/share-request-failed
 (fn [db [_ kind token message]]
   (update-in db
              [:editor :ui :share-requests]
              model/share-request-failed
              kind
              token
              message)))

(def default-scale-explorer-filters
  {:size "" :text "" :rational :any})

(rf/reg-event-db
 :editor/open-scale-explorer
 (fn [db _]
   (-> db
       (assoc-in [:editor :ui :scale-library-open?] true)
       (assoc-in [:editor :ui :scale-explorer-filters]
                 default-scale-explorer-filters)
       (assoc-in [:editor :ui :scale-explorer-page] 0)
       (assoc-in [:editor :ui :collection-export-status] nil))))

(rf/reg-event-db
 :editor/close-scale-explorer
 (fn [db _]
   (assoc-in db [:editor :ui :scale-library-open?] false)))

(rf/reg-event-db
 :editor/set-scale-explorer-filter
 (fn [db [_ key value]]
   (let [filters (or (get-in db [:editor :ui :scale-explorer-filters])
                     default-scale-explorer-filters)]
     (-> db
         (assoc-in [:editor :ui :scale-explorer-filters]
                   (assoc filters key value))
         (assoc-in [:editor :ui :scale-explorer-page] 0)))))

(rf/reg-event-db
 :editor/set-scale-explorer-page
 (fn [db [_ page]]
   (assoc-in db [:editor :ui :scale-explorer-page] page)))

(rf/reg-event-db
 :editor/open-session-library
 (fn [db _]
   (assoc-in db [:editor :ui :session-library-open?] true)))

(rf/reg-event-db
 :editor/close-session-library
 (fn [db _]
   (assoc-in db [:editor :ui :session-library-open?] false)))

(rf/reg-event-db
 :editor/set-collection-export-status
 (fn [db [_ status]]
   (assoc-in db [:editor :ui :collection-export-status] status)))
